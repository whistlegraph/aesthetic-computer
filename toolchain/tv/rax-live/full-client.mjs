import { signChallenge } from "./live-sign.mjs";
import { createInterface } from "node:readline";
import { checkRenderer, gpuFlags } from "./gpu-browser.mjs";
import { broadcastAudioFilter, broadcastTiming, cameraFrames, videoRates } from "./live-timing.mjs";
import { patchHostVoice } from "./live-pickup.mjs";
import { stageRecovery, cameraRoute, hideCameraNotice } from "./live-recovery.mjs";
import { hasCameraPicture, tidePicture, tideSound } from "./live-tide.mjs";
import { chromium } from "playwright-core";
import QRCode from "qrcode";
import { installOverlay, patchView } from "./live-overlay.mjs";
import { installCall, callVoice } from "./live-call.mjs";
import { spawn, execFile, execFileSync } from "node:child_process";
import { promisify } from "node:util";
import { once } from "node:events";
import { readFile } from "node:fs/promises";
import { setTimeout as sleep } from "node:timers/promises";
import {
  installGameAudio,
  patchHostAudio,
  patchFootfalls,
} from "./live-audio.mjs";
import { mixer, playComment } from "./live-voice.mjs";
import { incomingQueue, roomBridge, openChat, listenPublic } from "./live-chat.mjs";
import {
  installDirector,
  stageReady,
  hostRequired,
  broadcastProfile,
  canUseFullHD,
  nativeCameraPixels,
} from "./live-director.mjs";
import { installArtTour } from "./live-tour.mjs";
import { fileURLToPath } from "node:url";
import { preferCloseCamera } from "./live-shot.mjs";
import { patchShopClient, patchShopView } from "./live-shop.mjs";

const live = process.argv[2] === "live";
// Keep operator configuration out of the existing disposable GPU bundle.
const studioTools = process.env.RAX_TV_STUDIO === undefined ? null : await import("./studio.mjs");
const gpuStudio = process.env.RAX_TV_GPU_STUDIO === "1";
const studio = gpuStudio || studioTools?.studioSession(process.env.RAX_TV_STUDIO);
let studioPublic = [];
const following = live && process.env.RAX_TV_FOLLOW === "1";
const remote = (following || !live) && process.env.RAX_TV_GPU === "1";
if (gpuStudio && (!remote || !following || studioTools)) throw Error("Invalid studio worker");
// Only the timed remote TikTok camera can waive its host.
const unattended = remote && following && !studio && process.env.RAX_TV_UNATTENDED === "1";
const needsHost = hostRequired({studio: !!studio, unattended});
if (remote && !live && process.argv[3] !== "pipe:1")
  throw Error("The private GPU camera writes only to its operator");
if (remote && !live) console.log = console.error;
let leaseAt = performance.now(), playing = false, publicRoom = false;
const leased = () => !following || (process.connected && performance.now() - leaseAt < 4000 && playing);
const canChat = () => !following || (leased() && publicRoom);
const report = data => { if (following && process.connected) process.send(data); };
// A GPU can request a one-shot spectator proof. It never has an SSH key,
// relay destination, signed-in browser profile or the controller's authority.
function signCamera(nonce) {
  if (!remote) return signChallenge(nonce);
  return new Promise((resolve,reject) => {
    const timeout = setTimeout(() => {
      process.off("message", receive);
      reject(Error("No camera proof"));
    }, 15000);
    function receive(message) {
      if (message?.type !== "proof" || message.nonce !== nonce) return;
      clearTimeout(timeout);
      process.off("message", receive);
      resolve(message.proof);
    }
    process.on("message",receive);
    report({type:"challenge",nonce});
  });
}
if (following) {
  if (!process.connected || process.argv[3] || process.env.RAX_TV_YOUTUBE !== "0")
    throw Error("The presence camera requires its supervisor and a single destination");
  process.on("message", msg => {
    if (msg?.type !== "lease") return;
    leaseAt = performance.now();
    playing = msg.present === true;
    publicRoom = msg.live === true;
    if (gpuStudio) {
      studioPublic = ["youtube","tiktok","twitch","instagram"].filter(name =>
        publicRoom && Array.isArray(msg.platforms) && msg.platforms.includes(name));
      publicRoom = studioPublic.length > 0;
    }
  });
  // If the supervisor goes away there must be no orphaned publisher.
  process.once("disconnect", () => process.exit(1));
  setInterval(() => { if (performance.now() - leaseAt >= 8000) process.exit(1); }, 1000).unref();
}
// A second, landscape view of the same game for the widescreen channels.
// The relay expects exactly 720×1280 beside 1280×720 at one frame rate.
const wide = process.env.RAX_TV_WIDE === "1";
const wideViewport = { width: 1280, height: 720 };
const automatic = !wide && process.env.RAX_TV_DENSITY === "auto";
let profile = broadcastProfile(wide ? "720" : process.env.RAX_TV_DENSITY);
const fps = !wide && process.env.RAX_TV_FPS === "60" ? 60 : 30;
const fast = fps === 60;
const nativeHD = profile.viewport.width >= 720;
const linuxHD = nativeHD && process.platform === "linux";
const hardware = fast || nativeHD;
const codec = hardware
  ? [
      "-c:v",
      "h264_nvenc",
      "-preset",
      "p4",
      "-tune",
      "ll",
      "-bf",
      "0",
      "-rc-lookahead",
      "0",
      "-zerolatency",
      "1",
      "-delay",
      "0",
      "-rc",
      "cbr",
    ]
  : [
      "-c:v",
      "libx264",
      "-preset",
      "veryfast",
      "-tune",
      "zerolatency",
      "-threads",
      "4",
      "-sc_threshold",
      "0",
    ];
if (!live && process.argv[2] !== "preview") throw Error("Use live or preview");
const browser = await chromium.launch({
  channel: remote ? "chromium" : "chrome",
  handleSIGTERM: !following,
  headless: true,
  args: [
    "--enable-gpu",
    "--audio-buffer-size=512",
    "--autoplay-policy=no-user-gesture-required",
    ...(remote ? gpuFlags : ["--ozone-platform=x11","--use-angle=gl"]),
    "--disable-background-timer-throttling",
    "--disable-renderer-backgrounding",
  ],
});
let encoder, relay, ripple;
// Keep a short, matched picture and sound reserve for Chrome scheduling gaps.
const timing = broadcastTiming(profile.viewport.width);
const mix = mixer(fps, timing.audioMs / 1000);
let chat;
const qr = QRCode.create("https://rax.ac", {
  errorCorrectionLevel: "M",
}).modules;
try {
  if (remote) await checkRenderer(browser);
  // Warm up transition workers alongside the game, before the encoder clock.
  ripple = tidePicture(fps, timing.blendMs / 1000);
  // Chrome moves into a scope of its own. Give only this disposable
  // camera priority under contention, never the operator's browser.
  if (linuxHD) {
    const session = await browser.newBrowserCDPSession();
    try {
      const { processInfo } = await session.send("SystemInfo.getProcessInfo");
      const pid = processInfo.find(p => p.type === "browser")?.id;
      if (Number.isInteger(pid) && pid > 1) {
        const unit = `app-com.google.Chrome-${pid}.scope`;
        const group = await readFile(`/proc/${pid}/cgroup`, "utf8");
        if (group.trimEnd().endsWith("/" + unit)) {
          await promisify(execFile)("systemctl", [
            "--user", "set-property", "--runtime", unit, "CPUWeight=500",
          ], { timeout: 1800 });
          console.log("Dedicated camera scheduling active");
        }
      }
    } catch {
      console.warn("Using default camera scheduling");
    } finally {
      await session.detach();
    }
  }
  // Both views load the same patched client. Only the portrait view
  // feeds the mixer, signs the camera eye and carries chat.
  async function openStage(viewport, sound) {
    const page = await browser.newPage({ viewport });
    await page.addInitScript(nativeCameraPixels);
    page.on("pageerror", (e) => console.error(e.message.slice(0, 120)));
    // Every show carries the bowl's radio: the tower on any of its three
    // stations, and the wrists that play RAX RADIO out loud.
    await installGameAudio(page, sound);
    // Load the same camera modules as the tests, only in the broadcast tab.
    // Keep them available when a stage recovery replaces the document.
    for (const [url, file] of [
      ["/toolchain/tv/rax-live/live-shot.mjs", "./live-shot.mjs"],
      ["/rax/film/camera.mjs", "../../../rax/film/camera.mjs"],
    ]) {
      await cameraRoute(page, "https://rax.ac" + url, route =>
        route.fulfill({
          path: fileURLToPath(new URL(file, import.meta.url)),
          contentType: "text/javascript",
        }));
    }
    await page.addInitScript(installArtTour);
    await page.addInitScript(installDirector);
    await page.addInitScript(installOverlay, {
      size: qr.size,
      modules: Array.from(qr.data),
      badge: process.env.RAX_TV_BADGE !== "off",
      // 📣 Every two minutes the sign comes up for a quarter of one and the camera sings the watchers in.
      ...(process.env.RAX_TV_CALL !== "off" && { call: { every: 120000, show: 15000, first: 40000 } }),
    });
    if (process.env.RAX_TV_CALL !== "off") await page.addInitScript(installCall, callVoice);
    // 🎥 RAX_TV_TRAIL=1: the camera leaves the bowl for the jungle's trail when bodies are on it (rax/trail-cam.mjs). Off until it has been run on the rig.
    if (process.env.RAX_TV_TRAIL === "1") await page.addInitScript(() => { window.liveTrail = true; });
    await cameraRoute(page, "**/view.mjs*", async (route) => {
      const response = await route.fetch();
      const source = await response.text();
      await route.fulfill({ response, body: patchShopView(patchFootfalls(patchView(source, profile.speechUnit))) });
    });
    await page.addInitScript(() => {
      const Native = window.WebSocket;
      window.WebSocket = class extends Native {
        constructor(url, ...args) {
          const u = new URL(url, location.href);
          const stage =
            u.pathname.endsWith("/play") &&
            u.searchParams.get("room") === "origin";
          if (stage) {
            u.searchParams.set("watch", "1");
            u.searchParams.set("camera", "tiktok");
          }
          super(u, ...args);
          if (!stage) return;
          window.station = {
            socket: this,
            host: -1,
            subject: -1,
            speakingUntil: 0,
            events: [],
          };
          // A camera is nobody's drone. Asking for an identity reserves a new
          // guest name for every launch and lists the camera among the watchers.
          const deliver = this.send.bind(this);
          this.send = (data) => {
            if (typeof data === "string" && data.startsWith('{"type":"identity"')) return;
            deliver(data);
          };
          this.addEventListener("message", ({ data }) => {
            if (typeof data !== "string" || window.station.socket !== this)
              return;
            if (data.startsWith('{"type":"snapshot"'))
              window.station.last = performance.now();
            if (
              data.startsWith('{"type":"said"') ||
              data.startsWith('{"type":"voiced"')
            ) {
              const msg = JSON.parse(data);
              if (window.station.host >= 0 && msg.seat === window.station.host) {
                if (msg.type === "said" && msg.handle === "jeffrey")
                  window.station.speakingUntil = performance.now() + 5500;
                window.station.events.push(msg);
              } else if (
                msg.type === "said" &&
                msg.seat === -1 &&
                msg.source === "tiktok" &&
                !msg.handle
              ) {
                window.station.events.push(msg);
              }
              return;
            }
            if (!/^\{"type":"(?:presence|welcome)"/.test(data)) return;
            const msg = JSON.parse(data);
            if (msg.cameraChallenge)
              window.station.challenge = msg.cameraChallenge;
            if (msg.members)
              window.station.host =
                msg.members.find((m) => m.handle === "jeffrey" && !m.idle && m.role === "player")?.seat ?? -1;
          });
        }
      };
    });
    // Use the game's guest camera in the invisible, seatless watch connection.
    await cameraRoute(page, "**/client.mjs*", async (route) => {
      const response = await route.fetch();
      let body = patchShopClient(hideCameraNotice(preferCloseCamera(patchHostAudio(await response.text()))));
      const guestCamera =
        "guestShot(guestMode, subject, worldClock / 1000, half(), ghostOf)";
      if (
        !body.includes(guestCamera) ||
        !body.includes("const mirrorSeat = bowlGuest ? -1") ||
        !/void voxPlay\(line(?:, (?:line\.)?saidAt)?\);/.test(body) ||
        !/async function voxPlay\(line(?:, saidAt = null)?\) \{/.test(body) ||
        !body.includes("bare: !!feedCamera") ||
        !body.includes("const bowlGuest = ghost") ||
        !body.includes("players: crew ?") ||
        !body.includes("items: (then || snapshot)?.items,") ||
        !/const ghost = (?:!keepView && )?ownMirror/.test(body)
      )
        throw Error("Rax guest camera changed");
      body = patchHostVoice(body)
        // The LIVE gets Rax's film layout. Leave the player's own UI alone.
        .replace(/bare: !!feedCamera[^\n]+/, "bare: true,")
        .replace(/corner: !feedCamera[^\n]+/, "corner: false,")
        .replace("plainTags: !!film", "plainTags: true")
        .replace("episodeCamera: !!feedCamera", "episodeCamera: true")
        // Let any player interrupt the announcer.
        .replace(
          "let voxLine = null;",
          "let voxLine = null; window.liveSpeaking = () => !!voxLine;",
        )
        .replace(
          /async function voxPlay\(line(?:, saidAt = null)?\) \{/,
          "$& window.liveNarration?.stop();",
        )
        .replace(
          "const mirrorSeat = bowlGuest ? -1",
          "const mirrorSeat = bowlGuest ? ((window.livePOV = ghostOf >= 0 && ghostOf === window.station.host && now >= window.station.speakingUntil && window.liveFirstPerson(worldClock / 1000)) ? ghostOf : -1)",
        )
        .replace(
          guestCamera,
          "(subject && !window.liveStandby ? window.liveShot(subject, worldClock / 1000, half(), bowlHeight, snapshot?.items?.find(it => it.holder === ghostOf && (it.sprayTip || it.chalkTip)), snapshot?.players, ghostOf === window.station.host && now < window.station.speakingUntil, now / 1000) : window.liveTour(now / 1000, half(), bowlHeight, bowlPaint, voyage(worldClock / 1000), waterSurface))",
        )
        .replace(
          /const ghost = (?:!keepView && )?ownMirror[^;]+;/,
          "const ghost = seat < 0 && connected && room === STAGE;",
        )
        .replace(
          "const bowlGuest = ghost",
          "if (ghost) ghostOf = window.station.subject = window.liveStandby ? -1 : window.liveSubjectSeat(members, snapshot, liveSubject, now); const bowlGuest = ghost",
        )
        .replace(
          /const shared = selfMember\??\.guestView/,
          "const shared = {mode:guestMode,subject:ghostOf,zoom:1}",
        )
        .replace("players: crew ?", "players: window.liveStandby ? [] : crew ?")
        .replace(
          "items: (then || snapshot)?.items,",
          "items: window.liveStandby ? [] : (then || snapshot)?.items,",
        )
        .replace("tvEye: sheetOpen && tvEye", "tvEye: false && tvEye");
      if (
        body.includes("update ready · waiting") ||
        !body.includes("episodeCamera: true")
      )
        throw Error("Rax broadcast UI changed");
      const setup = 'import {installLiveShot} from "/toolchain/tv/rax-live/live-shot.mjs"; installLiveShot();\n';
      await route.fulfill({ response, body: setup + body });
    });
    return page;
  }
  const page = await openStage(profile.viewport, mix);
  const widePage = wide ? await openStage(wideViewport, { game() {} }) : null;
  // Vulkan's headless WebGPU canvas can yield black screencast frames at
  // full speed. Use the game's WebGL 2 renderer on the same NVIDIA device.
  const stageUrl = remote ? "https://rax.ac/?debug&gl=1" : "https://rax.ac/?debug";
  async function loadStage(target = page) {
    await target.goto(stageUrl, { waitUntil: "domcontentloaded" });
    await target.waitForFunction(() => window.raxDebug?.().watchOnly && window.raxLens,
      null, { timeout: 12000 });
    await target.evaluate(() => window.AC.startAudio());
    await sleep(1600);
    const until = performance.now() + 8000;
    for (;;) {
      const s = await state(target);
      if (valid(s)) return s;
      if (s.seat >= 0 || performance.now() >= until) {
        const { room, seat, watchOnly, ghostOf, subject, age, open } = s;
        console.warn("Spectator not ready", { room, seat, watchOnly, ghostOf, subject, age, open });
        throw Error(live && s.host < 0 ? "Join Origin as @jeffrey first" : "Rax camera unavailable");
      }
      await sleep(200);
    }
  }
  const state = (target = page) =>
    target.evaluate(() => {
      const {
        room,
        seat,
        watchOnly,
        ghostOf,
        guestMode,
        canvas,
        eye,
        yaw,
        pitch,
      } = window.raxDebug?.() || {};
      const s = window.station;
      return {
        room,
        seat,
        watchOnly,
        ghostOf,
        guestMode,
        canvas,
        pov: !!window.livePOV,
        pose: eye && [eye.x, eye.y, eye.z, yaw, pitch],
        earDistance:
          !window.raxSfx?.ear || !eye
            ? null
            : Math.hypot(
                window.raxSfx.ear.x - eye.x,
                window.raxSfx.ear.y - eye.y,
                window.raxSfx.ear.z - eye.z,
              ),
        pickup: window.liveAudioZoom,
        host: s?.host,
        subject: s?.subject,
        age: performance.now() - s?.last,
        events: s?.events.splice(0),
        open: s?.socket?.readyState === WebSocket.OPEN,
        challenge: s?.challenge,
      };
    });
  // A studio show runs unattended. It films whoever is skating, or tours
  // the empty bowl. A TikTok-only LIVE waits for the host unless it was
  // started unattended.
  const valid = (s) => stageReady(s, live && !process.argv[3] && needsHost);
  let initial = await loadStage();
  const cdp = await page.context().newCDPSession(page);
  let frames = 0,
    frame,
    last = 0, longestGapMs = 0;
  // Match picture delay to the short Web Audio buffer, allowing capture jitter.
  let queue = cameraFrames(timing.pictureMs,fps);
  // Film an empty flyover on this stage before going on air. Only this
  // bounded, silent insert can be shown during a server restart.
  const flyover = [];
  const standbyFrames = Math.round(fps * 3.5);
  let filming = false;
  cdp.on("Page.screencastFrame", ({ data, sessionId, metadata }) => {
    cdp.send("Page.screencastFrameAck", { sessionId }).catch(() => {});
    frame = Buffer.from(data, "base64");
    if (filming && flyover.length < standbyFrames) flyover.push(frame);
    const now = performance.now();
    const captured = metadata?.timestamp * 1000 - performance.timeOrigin;
    queue.push(frame, captured >= now-1000 && captured <= now+5 ? captured : now);
    frames++;
    longestGapMs = Math.max(longestGapMs, now - last);
    last = now;
  });
  const capture = () => cdp.send("Page.startScreencast", {
    format: "jpeg",
    // Bound the JPEG traffic between Chrome and the encoder at full HD.
    quality: profile.viewport.width >= 1080 ? 85 : 90,
    everyNthFrame: 1,
  });
  await capture();
  // The landscape view keeps its own picture clock on the same delay.
  let wideFrame, wideLast = 0;
  const wideQueue = cameraFrames(timing.pictureMs, fps), wideFlyover = [];
  if (widePage) {
    await loadStage(widePage);
    const wideCdp = await widePage.context().newCDPSession(widePage);
    wideCdp.on("Page.screencastFrame", ({ data, sessionId, metadata }) => {
      wideCdp.send("Page.screencastFrameAck", { sessionId }).catch(() => {});
      wideFrame = Buffer.from(data, "base64");
      if (filming && wideFlyover.length < standbyFrames) wideFlyover.push(wideFrame);
      const now = performance.now();
      const captured = metadata?.timestamp * 1000 - performance.timeOrigin;
      wideQueue.push(wideFrame, captured >= now-1000 && captured <= now+5 ? captured : now);
      wideLast = now;
    });
    await wideCdp.send("Page.startScreencast", { format: "jpeg", quality: 90, everyNthFrame: 1 });
  }
  const standbyBoth = value => Promise.all([page, widePage].map(view =>
    view?.evaluate(on => { window.liveStandby = on; }, value)));
  if (automatic) {
    // Measure the real shot before the lighter empty flyover. A resize
    // reloads the camera's speech layout and obtains a new eye challenge.
    await sleep(500);
    const begin = performance.now(), startFrames = frames;
    longestGapMs = 0;
    await sleep(2500);
    const end = performance.now();
    const rate = 1000 * (frames - startFrames) / (end - begin);
    const gap = Math.max(longestGapMs, end - last);
    const picture = hasCameraPicture(frame, profile.viewport);
    const { canvas } = await state();
    console.log("1080p action capture fps", rate.toFixed(1), "longest gap ms", gap.toFixed(1), "picture", picture);
    if (!canUseFullHD({ rate, fps, canvas, picture, longestGapMs: gap })) {
      console.log("Selecting native 720p before handoff");
      await cdp.send("Page.stopScreencast");
      profile = broadcastProfile("720");
      await page.setViewportSize(profile.viewport);
      initial = await loadStage();
      frame = undefined;
      queue = cameraFrames(broadcastTiming(profile.viewport.width).pictureMs,fps);
      await capture();
    }
  }
  console.log("Lens", await page.evaluate(() => {
    const l = window.raxLens;
    return [l.backend, l.focalLength, l.focus, l.dof, l.bokeh, l.daylight];
  }));
  console.log(initial.subject < 0 ? "Drifting over the bowl" : "Following the action", initial.canvas);
  console.log(initial.host < 0 ? "@jeffrey is not on stage" : "@jeffrey is on stage");
  let challenge = initial.challenge;
  let proof = live ? await signCamera(challenge) : undefined;
  let signing;
  await standbyBoth(true);
  await sleep(500);
  const clean = async () => {
    const s = await state();
    return stageReady(s) && s.subject === -1 && !s.pov;
  };
  if (await clean()) {
    const start = performance.now();
    filming = true;
    const until = performance.now() + 4200;
    while (flyover.length < standbyFrames && performance.now() < until) {
      await sleep(150);
      if (!(await clean())) {
        flyover.length = 0;
        break;
      }
    }
    filming = false;
    // Keep the previous encoder on air if the larger canvas cannot keep up.
    if (profile.viewport.width >= 540) {
      const rate = (flyover.length * 1000) / (performance.now() - start);
      console.log("Standby capture fps", rate.toFixed(1));
      if ((live && process.argv[3] && rate < fps * 0.93) || initial.canvas?.w !== profile.viewport.width ||
          initial.canvas?.h !== profile.viewport.height)
        throw Error("Render size or speed below target, keeping previous camera");
    }
  }
  if (flyover.length < fps * 2.5) throw Error("Could not film the empty bowl");
  console.log("Standby flyover", flyover.length, "frames");
  await standbyBoth(false);
  queue.clear();
  wideQueue.clear();
  await sleep(750);
  if (!frame || !valid(await state())) throw Error("Camera not ready");
  if (widePage) {
    if (!wideFrame || !hasCameraPicture(wideFrame, wideViewport))
      throw Error("Blank or incorrectly sized widescreen capture");
    console.log("Widescreen view ready, standby", wideFlyover.length, "frames");
  }
  if (!hasCameraPicture(flyover[Math.floor(flyover.length / 2)], profile.viewport) ||
      !hasCameraPicture(frame, profile.viewport))
    throw Error("Blank or incorrectly sized capture, refusing camera handoff");
  const sound = mix.stats();
  console.log("Game audio", sound, "first person", initial.pov);
  let zoom = await page.evaluate(() => window.liveAudioZoom);
  console.log("Directional pickup", zoom);
  if (!zoom?.samples) throw Error("Missing broadcast audio zoom");
  if (sound.seconds < 0.2 || !sound.inputPeak)
    throw Error("Rax audio not connected");
  const onRoom = roomBridge({
    comment: (audio) => page.evaluate(playComment, audio.toString("base64")),
    hush: () => page.evaluate(playComment, null).catch(() => {}),
    post: (text) => {
      if (!chat?.post || !canChat()) throw Error();
      return chat.post(text);
    },
  });
  let eyeAt = 0, joinReceipts = 0;
  const fromTikTok = incomingQueue(async ({user, text, hostId, commentId, join}) => {
    const before = joinReceipts;
    const sent = await page.evaluate(
      ({ user, text, hostId, commentId }) => {
        const s = window.station;
        if (s?.socket?.readyState !== 1) return false;
        s.socket.send(JSON.stringify({ type: "tv-chat", user, text, hostId, commentId }));
        return true;
      },
      join ? {user, text:"+1 👋"} : {user, text, hostId, commentId},
    );
    if (sent) console.log(join ? "Relayed TikTok arrival to Rax" :
      hostId ? "Relayed verified TikTok host comment to Rax" : "Relayed TikTok comment to Rax");
    if (join) return () => joinReceipts>before;
  }, { enabled: canChat, ready: () => eyeAt && performance.now() - eyeAt <= 1000 });
  const relayChat = !studio && remote && following && process.env.RAX_TV_CHAT === "relay";
  if (relayChat) process.on("message", message => {
    if (message?.type==="comment" && canChat()) fromTikTok(message);
  });
  let openingChat = false, nextChat = 0;
  function startChat() {
    if (studio || relayChat) return;
    if (chat || openingChat || !canChat() || Date.now() < nextChat || process.env.RAX_TV_CHAT === "off") return;
    const status = state => report({ type: "chat", state });
    status("waiting");
    const profile = process.env.RAX_TV_CHAT_PROFILE;
    if (!remote && profile && (!following || process.env.RAX_TV_CHAT === "both")) {
      openingChat = true;
      openChat(profile, fromTikTok, status)
        .then(t => { chat = t; })
        .catch(() => {
          status("lost");
          nextChat = Date.now() + 15000;
          console.warn("TikTok chat unavailable");
        })
        .finally(() => { openingChat = false; });
    } else chat = listenPublic(fromTikTok, status);
  }
  if (live) {
    const previous = process.argv[3];
    if (previous) {
      if (!/^rax-full-live(-next)?$/.test(previous))
        throw Error("Unknown camera");
      execFileSync("systemctl", ["--user", "is-active", "--quiet", previous]);
      execFileSync("systemctl", ["--user", "stop", previous], {
        timeout: 10000,
      });
    }
    if (!leased()) throw Error("Host left during camera preparation");
    startChat();
    report({type:"encoding"});
  }
  if (live && !remote) {
    relay = spawn(
      "ssh",
      [
        "-T",
        "-oBatchMode=yes",
        "-oServerAliveInterval=5",
        "-oServerAliveCountMax=2",
        "jasellite",
        studio?.command ? studio.command + (wide ? " --dual" : "") : ("cd ~/rax-live/toolchain/tv/rax-live && .venv/bin/python relay.py live" +
          (process.env.RAX_TV_YOUTUBE === "whistlegraph" ? " whistlegraph" : "")),
      ],
      { stdio: ["pipe", studio ? "pipe" : "ignore", "inherit"] },
    );
    if (studio) createInterface({input:relay.stdout}).on("line", line => {
      if (line.startsWith("public ")) studioPublic = line.slice(7).split(" ")
        .filter(name => ["youtube","twitch","tiktok","instagram"].includes(name));
    });
    relay.stdin.on("error", () => {});
  }
  const [bitrate, maxrate, bufsize] = videoRates(profile.viewport.width, fps, !!studio || following || remote);
  encoder = spawn(
    "ffmpeg",
    [
      "-hide_banner",
      "-loglevel",
      "error",
      "-nostdin",
      "-filter_threads",
      "2",
      "-thread_queue_size",
      "16",
      "-probesize",
      "32768",
      "-analyzeduration",
      "0",
      "-f",
      "mjpeg",
      "-threads",
      "2",
      "-framerate",
      String(fps),
      "-i",
      "pipe:0",
      "-thread_queue_size",
      "64",
      "-probesize",
      "32",
      "-analyzeduration",
      "0",
      "-f",
      "s16le",
      "-ar",
      "48000",
      "-ac",
      "2",
      "-i",
      "pipe:3",
      ...(wide
        ? ["-thread_queue_size", "16", "-probesize", "32768", "-analyzeduration", "0",
           "-f", "mjpeg", "-threads", "2", "-framerate", String(fps), "-i", "pipe:4",
           "-map", "0:v", "-map", "2:v", "-map", "1:a",
           "-filter:v:0", profile.filter, "-filter:v:1", "setsar=1"]
        : ["-map", "0:v", "-map", "1:a", "-vf", profile.filter]),
      ...(studio || following || remote ? ["-af",broadcastAudioFilter] : []),
      ...codec,
      "-pix_fmt",
      "yuv420p",
      "-g",
      String(fps * 2),
      "-keyint_min",
      String(fps * 2),
      "-b:v",
      bitrate,
      "-maxrate",
      maxrate,
      "-bufsize",
      bufsize,
      "-c:a",
      "aac",
      "-b:a",
      studio ? "160k" : "192k",
      // Both input pipes end together. FFmpeg's -shortest sync queue can
      // deadlock on the second 1080p frame when the MJPEG probe misreads
      // the time base.
      // One Matroska pipe carries both pictures on a shared clock.
      ...(wide
        ? ["-f", "matroska", "-live", "1", "-cluster_time_limit", "120"]
        : ["-f", "flv", "-flvflags", "no_duration_filesize"]),
      "-flush_packets",
      "1",
      live ? "pipe:1" : process.argv[3],
    ],
    // fd 4 is the private binary stream from gpu-worker to the coordinator.
    // The encoder's own fd 4 is the widescreen picture input.
    { stdio: ["pipe", remote ? (live ? 4 : "inherit") : live ? "pipe" : "ignore", "inherit", "pipe",
      ...(wide ? ["pipe"] : [])] },
  );
  encoder.stdio[4]?.on("error", () => {});
  encoder.stdio[3].on("error", () => {});
  encoder.stdin.on("error", () => {});
  if (live && !remote) {
    encoder.stdout.once("data", () => report({ type: "feeding" }));
    encoder.stdout.pipe(relay.stdin);
  }
  frames = 0;
  let previousFrame,
    repeats = 0;
  let due = performance.now(), monitor = due, sent = 0;
  let healthAt = due, freshPictures = 0;
  const stage = stageRecovery(due);
  const chime = tideSound();
  const testGap = !live && process.env.RAX_TV_PREVIEW_GAP === "1";
  const reset = !live && process.env.RAX_TV_PREVIEW_RESET === "1";
  const distances = [];
  const orbitPreview = !live && process.env.RAX_TV_PREVIEW_ORBIT === "1";
  const manual = live && following && remote && gpuStudio && wide && process.env.RAX_TV_UNTIL_CUT==="1";
  const end = manual ? Infinity : due + (live ? 7200 : reset ? 26 : testGap ? 7 : orbitPreview ? 27 : 5) * 1000;
  let navigation = 0, checking = false, reloading = false, unsafe = false;
  let standby = null, insertFrame = 0, restored = false;
  page.on("framenavigated", f => {
    if (f !== page.mainFrame()) return;
    ++navigation;
    eyeAt = 0;
    stage.lose(performance.now());
    queue.clear();
  });
  async function inspectStage() {
    const generation = navigation;
    const s = await state().catch(() => ({}));
    if (generation !== navigation) return;
    if (s.pickup) zoom = s.pickup;
    const now = performance.now();
    if (!live && Number.isFinite(s.earDistance)) distances.push(s.earDistance);
    if (orbitPreview && distances.length % 10 === 1) {
      const lens = await page.evaluate(() => {
        const { focalLength, focus, dof, bokeh } = window.raxLens || {};
        return [focalLength, focus, dof, bokeh, window.liveAudioZoom?.strongest].map(n => n?.toFixed(3));
      });
      console.log("Orbit lens + peak pickup gain", lens);
    }
    if (s.seat >= 0) unsafe = true;
    const ready = leased() && stageReady(s, following && needsHost) && now - last < 650 &&
      !(testGap && sent >= fps && sent < fps * 3.5);
    stage.sample(now, ready, frames);
    // state() drains the socket. Count receipts even if this picture will
    // be replaced by a standby frame while a scene is loading.
    if (live && canChat()) {
      for (const event of s.events || []) {
        if (event.source === "tiktok") {
          if (event.text === "+1 👋") joinReceipts++;
          console.log("Confirmed TikTok comment in Origin");
          if (relayChat) report({type:"receipt",kind:event.text === "+1 👋" ? "join" : "comment"});
        }
        if (event.source === "tiktok-host") {
          console.log("Confirmed verified TikTok host comment in Origin");
          if (relayChat) report({type:"receipt",kind:"host"});
        }
        if (event.type === "voiced" && event.seat === s.host && event.audio) {
          console.log("Received timed Rax host voice");
          if (relayChat) report({type:"receipt",kind:"voice"});
        }
        if (ready && !stage.missing && chat?.post) onRoom(event, s.host);
      }
    }
    if (!ready || stage.missing) { eyeAt=0; return; }
    if (live && canChat()) startChat();
    if (live && (remote ? publicRoom : (!studio || studioPublic.length)) && s.pose && s.challenge) {
      if (s.challenge !== challenge && !signing) {
        signing = signCamera(s.challenge)
          .then((result) => {
            proof = result;
            challenge = s.challenge;
          })
          .catch(() => console.warn("Could not restore camera eye"))
          .finally(() => {
            signing = undefined;
          });
      }
      if (s.challenge === challenge) {
        const sentEye = await page
          .evaluate(
            ({ proof, pose, challenge, platforms }) => {
              const station = window.station;
              if (
                station?.challenge !== challenge ||
                station.socket.readyState !== WebSocket.OPEN
              )
                return false;
              station.socket.send(
                JSON.stringify({ type: "tv-eye", proof, pose, platforms }),
              );
              return true;
            },
            { proof, pose: s.pose, challenge,
              platforms: studio ? studioPublic : undefined },
          )
          .catch(() => false);
        if (sentEye && generation === navigation) {
          proof = undefined;
          eyeAt = performance.now();
        }
      }
    }
  }
  // The transition reserve delays picture and sound together. Hold each
  // widescreen frame for the same number of ticks.
  const wideDelay = [];
  let wideRetryAt = 0, wideChecks = 0;
  async function writePacket({ picture, pcm }, widePicture) {
    if (previousFrame === picture) repeats++;
    else freshPictures++;
    previousFrame = picture;
    // FFmpeg probes two pipes before encoding. One HD JPEG can exceed
    // Node's entire high water mark. Waiting on that single write prevents
    // the next PCM block from reaching the probe. Bound both pipes without
    // forcing the audio clock to stop for each image.
    const sound = encoder.stdio[3];
    sound.write(pcm);
    encoder.stdin.write(picture);
    if (wide) encoder.stdio[4].write(widePicture);
    const full = encoder.stdin.writableLength >= 4*1024*1024 ? encoder.stdin :
      wide && encoder.stdio[4].writableLength >= 4*1024*1024 ? encoder.stdio[4] :
      sound.writableLength >= 192000 ? sound : null;
    if (full) await once(full, "drain", {signal:AbortSignal.timeout(studio ? 15000 : 2400)});
  }
  while (performance.now() < end) {
    const now = performance.now();
    if (encoder.exitCode !== null || encoder.stdin.destroyed || encoder.stdio[3].destroyed ||
        encoder.stdio[4]?.destroyed ||
        (relay && relay.exitCode !== null)) throw Error("Stream disconnected");
    if (unsafe) throw Error("Watch-only camera acquired a seat");
    // A paused process can wake with a healthy FFmpeg and relay but no
    // matching audio or picture history. Do not quit or flood the viewer
    // with catch-up packets. Reacquire a fresh A/V pair via the flyover.
    if (now - due > 900) {
      console.warn("Camera clock resumed after", Math.round(now-due), "ms");
      due = now;
      queue.clear();
      stage.lose(now);
      eyeAt = 0;
    }
    if (reset && sent === fps) {
      stage.lose(now);
      void page.goto("about:blank").catch(() => {});
    }
    // No page operation can hold up FFmpeg during a navigation.
    if (!checking && now >= monitor) {
      monitor = now + 100;
      checking = true;
      inspectStage().catch(() => stage.lose(performance.now()))
        .finally(() => { checking = false; });
    }
    stage.tick(now, last);
    if (stage.missing) {
      if (standby === null) {
        standby = stage.since;
        insertFrame = 0;
        eyeAt = 0;
        console.log("Bowl flyover for stage reconnect");
      }
      if (!reloading && (!reset || sent >= fps * 15) && stage.retry(now)) {
        reloading = true;
        console.log("Reopening Rax spectator");
        page.goto(stageUrl, {waitUntil: "domcontentloaded", timeout: 12000})
          .catch(() => {}).finally(() => { reloading = false; });
        wideRetryAt = now + 15000;
        void widePage?.goto(stageUrl, {waitUntil: "domcontentloaded", timeout: 12000}).catch(() => {});
      }
    } else if (standby !== null) {
      console.log("Resumed stage after", Math.round(now - standby), "ms");
      standby = null;
      restored = true;
    }
    if (!stage.missing && (studio || following || remote)) {
      const pending = mix.waitForFrame(due + 120 - performance.now());
      if (pending) await pending;
    }
    const insert = stage.missing ? stage.index(insertFrame++, flyover.length) : -1;
    const target = stage.missing ? flyover[insert] : (queue.take(due) ?? frame);
    if (widePage) {
      // The widescreen view cuts to its own flyover with the portrait one.
      wideDelay.push(stage.missing
        ? wideFlyover[Math.min(insert, wideFlyover.length - 1)] ?? wideFrame
        : (wideQueue.take(due) ?? wideFrame));
      // It reloads on its own if only its picture stops, and may never sit.
      if (!stage.missing && now - wideLast > 8000 && now >= wideRetryAt) {
        wideRetryAt = now + 15000;
        console.log("Reopening widescreen spectator");
        void widePage.goto(stageUrl, {waitUntil: "domcontentloaded", timeout: 12000}).catch(() => {});
      }
      if (sent % fps === 0 && !wideChecks) {
        wideChecks = 1;
        state(widePage).then(s => { if (s.seat >= 0) unsafe = true; }, () => {})
          .finally(() => { wideChecks = 0; });
      }
    }
    const pcm = chime(mix.next(stage.missing, performance.now() - due, due), stage.missing);
    const packet = ripple.push(target, pcm, stage.missing);
    if (packet) await writePacket(packet, wideDelay.shift());
    sent++;
    due += 1000 / fps;
    if ((following || studio) && now - healthAt >= 3000) {
      // Count distinct input pictures, not constant-rate encoder packets.
      const rate = Math.min(fps, Math.round(1000 * freshPictures / (now - healthAt)));
      const quality = {type:"quality",fps:rate,audio:mix.audioHealth()};
      report(quality);
      if (studio && !following) console.log("Studio",JSON.stringify(quality));
      healthAt = now;
      freshPictures = 0;
    }
    await sleep(Math.max(0, due - performance.now()));
    if (sent % (fps * 30) === 0)
      console.log(
        sent,
        "frames encoded",
        frames,
        "received from Rax",
        repeats,
        "repeated",
        "game audio",
        mix.stats(),
        "Directional pickup", zoom,
      );
  }
  if (reset && (!restored || stage.missing)) throw Error("Did not recover the stage");
  if (!live && distances.length) {
    distances.sort((a, b) => a - b);
    console.log("Ear to camera in metres", {
      samples: distances.length,
      median: distances[Math.floor(distances.length / 2)],
      p95: distances[Math.floor(0.95 * distances.length)],
    });
  }
  for (let packet; (packet = ripple.flush());) await writePacket(packet, wideDelay.shift());
  encoder.stdio[4]?.end();
  encoder.stdio[3].end();
  encoder.stdin.end();
  await once(encoder, "exit");
  if (relay && relay.exitCode === null) await once(relay, "exit");
  console.log(
    sent,
    "frames sent",
    frames,
    "received from Rax",
    repeats,
    "repeated",
    "game audio",
    mix.stats(),
  );
} catch (error) {
  // The droplet hides this camera's log. Send its supervisor one fixed word
  // for the cause. Never the message, which can name private details.
  const text = String(error?.message);
  const reason = /Join Origin/.test(text) ? "host" : /audio/i.test(text) ? "audio" :
    /capture|film|picture|Render size/i.test(text) ? "picture" :
    /Spectator|Camera not ready|Rax camera|seat/i.test(text) ? "stage" :
    /disconnected/.test(text) ? "encoder" :
    // (A card that does not draw, a page that never became the camera, a game line the camera rewrites that moved.)
    /NVIDIA WebGL/.test(text) ? "renderer" : /Timeout/.test(text) ? "timeout" : /changed/.test(text) ? "changed" : "camera";
  if (following && process.connected)
    await new Promise(done => process.send({type:"fault",reason},done)).catch(() => {});
  throw error;
} finally {
  ripple?.close();
  encoder?.kill();
  relay?.kill();
  await browser.close();
  await chat?.close();
}
