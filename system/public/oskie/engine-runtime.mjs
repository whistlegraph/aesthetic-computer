import { createScreenFx } from "./screen-fx.mjs";
import { createOskieWebGPU } from "./webgpu-scene.mjs";
// Host the original Oskiewar engine in an opaque frame. Its implementation
// stays in the private product; this adapter only supplies the browser host.
// An own game runs on the engine alone (oskiewar-engine.js). An overlay runs on
// oskiewar's fight too (oskiewar-fight.js), unless it carries its own code for
// inside the engine (`inside`), as oskiewar.oskie carries the fight.
const engineFiles = ["oskiewar-engine.js", "scene3d.mjs", "scene3d-webgl.mjs", "oskiewar-sfx.mjs", "ComicRelief-Regular.woff2"];
export const FIGHT_FILE = "oskiewar-fight.js";
export const engineFilesFor = (manifest = {}) =>
  manifest.mode === "overlay" && !manifest.inside?.length ? [...engineFiles, FIGHT_FILE] : engineFiles;
const loaded = new Map();
export async function loadEngineSources(manifest, {panel = false} = {}) {
  const files = engineFilesFor(manifest).filter(name => !panel || name !== "oskiewar-sfx.mjs");
  return Object.fromEntries(await Promise.all(files.map(async name => {
    if (!loaded.has(name)) loaded.set(name, fetch(new URL("./engine/" + name, import.meta.url), {credentials: "omit"}).then(response => {
      if (!response.ok) throw Error("Could not load Oskiewar engine: " + name);
      return name.endsWith(".woff2") ? response.arrayBuffer() : response.text();
    }).catch(error => { loaded.delete(name); throw error; }));
    return [name, await loaded.get(name)];
  })));
}

export function engineBootstrap(makeWebGPU, makeScreenFx, makePanelScene) {
  const worker = typeof document === "undefined";
  let port, running = false, leaving = false;
  addEventListener("pagehide", () => { leaving = true; running = false; }, {once: true});
  const report = error => {
    running = false;
    port?.postMessage({type: "error", error: String(error?.message || error).slice(0, 2000)});
  };
  addEventListener("unhandledrejection", event => { event.preventDefault(); report(event.reason); });
  addEventListener("error", event => report(event.error || event.message));
  addEventListener("message", async event => {
    if ((!worker && event.source !== parent) || event.data?.type !== "start" || port || !event.ports[0]) return;
    port = event.ports[0];
    try {
      const {bundle: game, engineSources, panel} = event.data;
      // A world panel is clocked by its host. Only the active screen gets
      // controls, and its sound goes back through the world's own mixer.
      let panelPad;
      const sounds = [];
      const cue = (...args) => { if (sounds.length < 32) sounds.push(args); };
      // Standalone 3D games use device pixels. Halve each dimension on
      // iPhone by default, leaving 2D files and room panels on their grids.
      const autoPhone = !panel && event.data.autoPhone === true;
      const pixelScale = autoPhone || event.data.pixelScale === 2 ? 2 : 1;
      // 🔑 Who is playing: a handle and its colours, or nobody. The page holds
      // the sign-in; only the name comes in here, never a token.
      let account = event.data.account?.handle ? event.data.account : null;
      const publishAccount = () => { globalThis.__oskiewarAccount = {ready: true, signedIn: !!account,
        handle: account?.handle || "", colors: account?.colors || [], loginOffered: false}; };
      publishAccount();
      const blob = text => URL.createObjectURL(new Blob([text], {type: "text/javascript"}));
      const sceneURL = blob(engineSources["scene3d.mjs"]);
      const rendererURL = blob(engineSources["scene3d-webgl.mjs"].replace('"./scene3d.mjs"', JSON.stringify(sceneURL)));
      const {WebGLOskiewarScene3D} = await import(rendererURL);
      // Match the face whose advances api.textWidth uses. Load before boot so
      // even the first frame has the same metrics as the original browser host.
      const font = new FontFace("Comic Relief", engineSources["ComicRelief-Regular.woff2"]);
      const {createOskiewarSfx} = panel ? {} : await import(blob(engineSources["oskiewar-sfx.mjs"]));
      await font.load();
      if (leaving) return;
      (worker ? self : document).fonts.add(font);
      const canvas = panel ? new OffscreenCanvas(panel.width, panel.height) : document.createElement("canvas");
      if (!panel) {
        canvas.style.cssText = "display:block;width:100%;height:100%;touch-action:none;image-rendering:pixelated";
        document.body.style.cssText = "margin:0;overflow:hidden;background:#080c16";
        document.body.append(canvas);
      }
      const options = panel ? {willReadFrequently: true} : undefined;
      const output = canvas.getContext("2d", options);
      let surface, renderer, direct = false, hasText = false;
      const profile = event.data.profile === true;
      // A panel always composites the backdrop, 3D surface and text together.
      // Only the standalone player can present an effect directly to the display.
      const requestedFx=!panel && game.files["screen-effect.txt"]?.text?.trim();
      const effect=["sonar","refraction","phosphor","satin"].includes(requestedFx) ? requestedFx : null;
      if (panel && makePanelScene) {
        surface = new OffscreenCanvas(panel.width*2,panel.height*2);
        renderer = makePanelScene(surface);
      } else if (event.data.renderer === "webgpu" || (effect && event.data.renderer !== "webgl2")) {
        try {
          const {OskiewarScene3D} = await import(sceneURL);
          surface = effect ? document.createElement("canvas") : new OffscreenCanvas(1, 1);
          renderer = await makeWebGPU(surface, new OskiewarScene3D({maxTriangles: 2048}),
            WebGLOskiewarScene3D.prototype, profile, effect, makeScreenFx);
          if (renderer && effect) {
            // The post pass fills every pixel. Present it directly, with the
            // original input canvas above it for games that draw text.
            surface.style.cssText = canvas.style.cssText + ";position:absolute;inset:0;pointer-events:none";
            canvas.style.position = "relative";
            canvas.before(surface);
            direct = true;
          }
        } catch (error) { console.warn("Oskie WebGPU:", error.message); }
      }
      // On iPhone let WebKit composite WebGL over the backdrop, with text
      // above it. Copy all three layers only for a requested preview image.
      let layered = autoPhone && !renderer;
      const backdrop = new OffscreenCanvas(1, 1);
      let ctx = layered ? output : backdrop.getContext("2d", options);
      const textSurface = layered ? document.createElement("canvas") : new OffscreenCanvas(1, 1);
      let textContext = direct ? output : textSurface.getContext("2d", options);
      const neutralSound = {low:0,high:0,peak:0,sampleTime:.00001};
      let audioSample, audioRelayMs, outputOffsetMs, sampleToSubmitMs;
      const concert = event.data.cue === true;
      let glLayer, heavyFrames = 0;
      const fallback = () => {
        const target = layered ? document.createElement("canvas") : new OffscreenCanvas(canvas.width || 1, canvas.height || 1);
        const scene = new WebGLOskiewarScene3D(target, {maxTriangles: 65536});
        if (layered) {
          target.style.cssText = textSurface.style.cssText =
            canvas.style.cssText + ";position:absolute;inset:0;pointer-events:none";
          canvas.after(target, textSurface);
          // Some drivers lose a displayed GL surface on rotation. Resume
          // with the single-canvas compositor and the same running game.
          target.addEventListener("webglcontextlost", () => {
            if (leaving) return;
            target.remove();
            textSurface.remove();
            layered = false;
            ctx = backdrop.getContext("2d", options);
            try { renderer.destroy(); fallback(); resize(); }
            catch (error) { report(error); }
          }, {once: true});
        } else if (panel) {
          // Canvas-to-canvas copies can discard the entire WebGL layer on
          // some ANGLE backends. Read its small framebuffer before presenting
          // and flip GL's bottom-up rows when compositing over the backdrop.
          const {width,height}=panel, gl=scene.gl;
          const layer=new OffscreenCanvas(width,height);
          const context=layer.getContext("2d",options), image=context.createImageData(width,height);
          const bytes=new Uint8Array(image.data.buffer);
          glLayer=()=>{
            gl.readPixels(0,0,width,height,gl.RGBA,gl.UNSIGNED_BYTE,bytes);
            context.putImageData(image,0,0);
            output.setTransform(1,0,0,-1,0,height);
            output.drawImage(layer,0,0);
            output.resetTransform();
          };
        }
        // Keep the current renderer intact until all GL resources exist.
        if (direct) surface.remove();
        direct = false;
        hasText = false;
        textContext = textSurface.getContext("2d",options);
        surface = target;
        renderer = scene;
        renderer.backend = "WebGL2";
      };
      if (!renderer) fallback();
      if (leaving) { renderer.destroy(); return; }
      if (renderer.lost) renderer.lost.then(() => {
        if (leaving) return;
        renderer.destroy(); fallback(); resize();
      });
      let view, time = 0, ticks = 0, paints = 0, renderAlpha = 1, audio;
      const sfx = panel ? null : createOskiewarSfx({closeContext: true});
      addEventListener("pagehide", () => {
        renderer.destroy();
        renderer.gl?.getExtension("WEBGL_lose_context")?.loseContext();
        for (const layer of [canvas, surface, backdrop, textSurface]) layer.width = 0;
        sfx?.destroy();
        if (audio && audio.state !== "closed") void audio.close();
      }, {once: true});
      function resize() {
        const width = panel?.width || innerWidth, height = panel?.height || innerHeight;
        view = {width: 1080 * width / Math.max(1, height), height: 1080};
        // The display's own pixels (a 1920 ceiling and CSS pixels drew a 2560
        // screen soft), within a budget of about 2560 × 1600.
        const css = Math.max(1, width) * Math.max(1, height);
        const scale = panel ? 1 : Math.min((devicePixelRatio || 1) / pixelScale, Math.sqrt(4096000 / css));
        canvas.width = Math.max(1, Math.round(width * scale));
        canvas.height = Math.max(1, Math.round(height * scale));
        const supersampled = renderer.backend === "Panel";
        output.imageSmoothingEnabled = supersampled;
        if (!supersampled) {
          surface.width = canvas.width; surface.height = canvas.height;
        }
        if (!direct) {
          if (!layered) { backdrop.width = canvas.width; backdrop.height = canvas.height; }
          textSurface.width = canvas.width; textSurface.height = canvas.height;
        }
        ctx.setTransform(canvas.width / view.width, 0, 0, canvas.height / 1080, 0, 0);
        textContext.setTransform(canvas.width / view.width, 0, 0, canvas.height / 1080, 0, 0);
        renderer.setLogicalSize(view.width, 1080);
      }
      resize();
      if (!panel) addEventListener("resize", resize);
      globalThis.__oskiewarKeys = new Set();
      globalThis.__oskiewarTouch = {pointer: {x: 0, y: 0, active: false, down: false}};
      if (!panel) {
        addEventListener("keydown", event => {
          if (concert && /^(Digit[1-3]|Key[RGH])$/.test(event.code)) {
            if (!event.repeat) port.postMessage({type:"fx-key",code:event.code});
            event.preventDefault(); return;
          }
          globalThis.__oskiewarKeys.add(event.code);
          if (["Space", "Tab", "ArrowUp", "ArrowDown", "ArrowLeft", "ArrowRight"].includes(event.code)) event.preventDefault();
        });
        addEventListener("keyup", event => globalThis.__oskiewarKeys.delete(event.code));
        addEventListener("blur", () => { globalThis.__oskiewarKeys.clear(); globalThis.__oskiewarTouch.pointer.down = false; });
        for (const name of ["pointerdown", "pointerup", "pointermove", "pointercancel"]) canvas.addEventListener(name, event => {
          const p = globalThis.__oskiewarTouch.pointer;
          Object.assign(p, {x: event.clientX / innerHeight * 1080, y: event.clientY / innerHeight * 1080, active: true});
          if (name !== "pointermove") p.down = name === "pointerdown";
        });
        const unlockAudio = () => { audio ||= new AudioContext(); void audio.resume(); void sfx.unlock(); };
        addEventListener("pointerdown", unlockAudio); addEventListener("keydown", unlockAudio);
      }
      const tone = (frequency, seconds = .12, volume = .05, pan = 0) => {
        if (!audio || !Number.isFinite(frequency)) return;
        const osc = audio.createOscillator(), gain = audio.createGain(), stereo = audio.createStereoPanner();
        osc.frequency.value = Math.max(20, Math.min(20000, frequency));
        const duration = Math.max(.01, Math.min(2, Number(seconds) || .12));
        gain.gain.setValueAtTime(Math.max(.001, Math.min(.2, volume)), audio.currentTime);
        gain.gain.exponentialRampToValueAtTime(.001, audio.currentTime + duration);
        stereo.pan.value = Math.max(-1, Math.min(1, pan));
        osc.connect(gain).connect(stereo).connect(audio.destination); osc.start(); osc.stop(audio.currentTime + duration);
      };
      const urls = new Map(), pending = new Set();
      const fileURL = path => {
        if (urls.has(path)) return urls.get(path);
        if (pending.has(path)) throw Error("Cyclic import: " + path);
        const file = game.files[path];
        if (!file) throw Error("Missing bundled file: " + path);
        pending.add(path);
        let body = file.text ?? Uint8Array.from(atob(file.base64), c => c.charCodeAt(0));
        if (/\.m?js$/.test(path)) body = body.replace(/(\bfrom\s*|\bimport\s*\(?\s*)(["'])(\.\.?\/[^"']+)\2/g,
          (match, lead, quote, spec) => lead + quote + fileURL(new URL(spec, "https://bundle.invalid/" + path).pathname.slice(1)) + quote);
        const url = URL.createObjectURL(new Blob([body], {type: /\.m?js$/.test(path) ? "text/javascript" : file.type}));
        urls.set(path, url); pending.delete(path); return url;
      };
      const mod = game.manifest.entry ? await import(fileURL(game.manifest.entry)) : null; // (none: oskiewar.oskie is all inside the engine)
      // An optional second paint argument lets a cartridge interpolate its
      // own state without changing the engine's fixed simulation clock.
      const hooks = panel && typeof mod?.paint === "function"
        ? {...mod, paint:api => mod.paint(api,renderAlpha)} : mod;
      const noOp = () => {};
      const buttons = ["A", "B", "X", "Y", "LeftShoulder", "RightShoulder", "LeftTrigger", "RightTrigger", "View", "Menu", "LeftStick", "RightStick", "ArrowUp", "ArrowDown", "ArrowLeft", "ArrowRight"];
      // A WebKit sandbox can deny gamepads for the life of the document.
      // Don't pay for a security exception on every simulation tick.
      let padsBlocked = false;
      const gamepads = () => {
        if (!panel && !padsBlocked) {
          try { return navigator.getGamepads?.() ?? []; }
          catch (error) { padsBlocked = error.name === "SecurityError"; }
        }
        return [];
      };
      const pad = (index = 0) => {
        if (panel && index === 0 && panelPad) return panelPad;
        const raw = gamepads()[index];
        if (raw) return {connected: true, down: raw.buttons.flatMap((b, i) => b.pressed ? [buttons[i]] : []), leftX: raw.axes[0] || 0, leftY: -(raw.axes[1] || 0), rightX: raw.axes[2] || 0, rightY: -(raw.axes[3] || 0)};
        return {connected: index === 0, down: index ? [] : [...globalThis.__oskiewarKeys].map(k => ({KeyW:"ArrowUp",KeyA:"ArrowLeft",KeyS:"ArrowDown",KeyD:"ArrowRight",KeyJ:"X",KeyK:"A",KeyI:"Y",Space:"B",Enter:"A",Escape:"Menu",Tab:"View"})[k] || k), leftX:0,leftY:0,rightX:0,rightY:0};
      };
      // The pads really plugged in. The fight seats a second player on a pad
      // whose index is inside this list (couch versus); an empty list kept
      // every fight one player against the dummy.
      const controllers = () => {
        if (panel) return panelPad ? [{index:0, name:"Panel", connected:true}] : [];
        return [...gamepads()].filter(Boolean).map(raw => ({index: raw.index, name: raw.id, connected: true}));
      };
      const rgb = (r = 255, g = r, b = r) => `rgb(${r},${g},${b})`;
      const box = (x,y,w,h,r,g,b) => {if (direct) return; ctx.fillStyle=rgb(r,g,b);ctx.fillRect(x,y,w,h);};
      const write = (text,x,y,size=32,r,g,b) => {
        hasText = true;
        // A shaped screen can bring corner text into its visible area.
        const safe = panel?.safe;
        if (safe) {
          const zoom = safe.scale;
          if (x > view.width * safe.right) x = view.width * safe.right - (view.width - x)*zoom;
          else if (x < view.width * safe.left) x = view.width * safe.left + x*zoom;
          if (y < 1080 * safe.top) y = 1080 * safe.top + y*zoom;
          else if (y > 1080 * safe.bottom) y = 1080 * safe.bottom - (1080-y)*zoom;
          size *= zoom;
          textContext.shadowColor = "#102634";
          textContext.shadowBlur = 2;
          textContext.strokeStyle = "#102634";
          textContext.lineWidth = 10;
          textContext.lineJoin = "round";
          textContext.shadowOffsetY = 1;
        }
        textContext.fillStyle=rgb(r,g,b);
        textContext.font=`${size}px "Comic Relief"`;
        textContext.textBaseline="alphabetic";
        const sx=canvas.width/view.width, sy=canvas.height/1080;
        // Original host baseline and multiline spacing (font ascent: 2160/2048).
        String(text).split("\n").forEach((line,i) => {
          const left = Math.round(x*sx)/sx, baseline = Math.round((y+size*2160/2048+i*size*1.15)*sy)/sy;
          if (safe) textContext.strokeText(line,left,baseline);
          textContext.fillText(line,left,baseline);
        });
      };
      const host = {
        runtime: () => ({monotonicUs: time * 1e6, unixMs: Date.now(), simCount: ticks, paintCount: paints, renderAlpha}),
        gamepad: pad, controllers, capabilities: () => ({platform:"web",inputFamily:"keyboard"}), telemetry:noOp,
        gameSignal:sfx?.signal || noOp, saveReplay:async()=>false, publishLive:noOp, analytics:noOp,
        ac:()=>({fighters:[],player:account ? {handle:account.handle,colors:account.colors || [],anonymous:false} : {handle:"",colors:[],anonymous:true},moodHandle:"",mood:"",source:"oskie"}),
        drum:panel ? (...args) => cue("drum", ...args) : sfx.drum,
        synth:panel ? (...args) => cue("tone", ...args) : tone, oscillator:noOp, oscillatorStop:noOp, skateAudio:noOp,
        wipe:(r,g,b)=> concert ? box(0,0,view.width,1080,8+r*.13,4+g*.065,13+b*.15) : box(0,0,view.width,1080,r,g,b), box,
        line:(x,y,x2,y2,width,r,g,b)=>{if (direct) return; ctx.strokeStyle=rgb(r,g,b);ctx.lineWidth=width;ctx.beginPath();ctx.moveTo(x,y);ctx.lineTo(x2,y2);ctx.stroke();},
        triangle:(x,y,x2,y2,x3,y3,r,g,b)=>{if (direct) return; ctx.fillStyle=rgb(r,g,b);ctx.beginPath();ctx.moveTo(x,y);ctx.lineTo(x2,y2);ctx.lineTo(x3,y3);ctx.fill();},
        triangle3d:(...values)=>renderer.triangle3d(...values),
        postEffects:undefined,frame:undefined,write,systemWrite:write,comicWrite:write,gameView:()=>view,
        downstreamGame:mod ? {manifest:game.manifest,files:game.files,mod:hooks,asset:fileURL} : null,
      };
      // The engine, then what runs inside it: the game's own `inside` files, or
      // for an overlay oskiewar's fight. Compiled as a module; no eval / unsafe-eval.
      const inside = game.manifest.inside?.length ? game.manifest.inside.map(path => game.files[path].text) : [engineSources["oskiewar-fight.js"] ?? ""];
      const engineURL = blob(`export default function(host) { let {${Object.keys(host).join(",")}} = host;\n${engineSources["oskiewar-engine.js"]}\n${inside.join("\n")}\nreturn {boot, sim, paint, fault:()=>downstreamFault || (clientError ? "Engine stopped" : "")};\n}`);
      const {default: createPiece} = await import(engineURL);
      if (leaving) return;
      const piece = createPiece(host);
      piece.boot();
      if (piece.fault()) throw Error(piece.fault());
      running = true;
      let previous = panel ? 0 : performance.now(), accumulator = 0;
      let cued = event.data.cue === true;
      let sampleStart, sampleFrames = 0, renderMs = 0;
      let capturePending = false;
      async function capture() {
        // Copy a directly presented swap texture before it expires on presentation.
        const shrink = Math.min(1, 1280 / canvas.width);
        const small = new OffscreenCanvas(Math.max(1, Math.round(canvas.width * shrink)), Math.max(1, Math.round(canvas.height * shrink)));
        const snapshot = small.getContext("2d");
        if (layered) snapshot.drawImage(canvas, 0, 0, small.width, small.height);
        if (direct || layered) snapshot.drawImage(surface, 0, 0, small.width, small.height);
        if (hasText || (!direct && !layered))
          snapshot.drawImage(layered ? textSurface : canvas, 0, 0, small.width, small.height);
        const captured = await small.convertToBlob({type: "image/png"});
        if (!leaving && captured.size < 650000) port.postMessage({type:"frame",bytes:await captured.arrayBuffer()});
      }
      function frame(stamp, steps) {
        if (!running) return;
        try {
          const renderStart = profile ? performance.now() : 0;
          const speed = concert && Number.isFinite(audioSample?.bpm) ? Math.max(20,Math.min(400,audioSample.bpm))/180 : 1;
          if (steps == null) {
            accumulator += Math.min(.1, (stamp - previous) / 1000)*speed;
            steps = Math.floor(accumulator * 60);
            accumulator -= steps / 60;
          }
          previous = stamp;
          for (let i = 0; i < steps; i++) { time += 1/60; ticks++; piece.sim(); }
          if (hasText) {
            textContext.clearRect(0, 0, view.width, 1080);
            hasText = false;
          }
          // Sustained overdraw is cheaper on a GPU. Switch between frames,
          // without restarting the cartridge. A worker may have no GL device.
          if (renderer.backend === "Panel" && heavyFrames >= 0) {
            heavyFrames = renderer.heavy ? heavyFrames + 1 : 0;
            if (heavyFrames === 3) {
              try { fallback(); resize(); } catch { heavyFrames = -1; }
            }
          }
          renderer.beginFrame(); piece.paint(); paints++;
          if (piece.fault()) throw Error(piece.fault());
          renderer.present(audioSample || (concert ? neutralSound : effect ? {low:0,high:0,peak:0,sampleTime:time} : undefined));
          if (audioSample) {
            const submitted = performance.timeOrigin + performance.now();
            audioRelayMs = submitted - (audioSample.sentAt ?? audioSample.received);
            sampleToSubmitMs = (audioSample.graphTime-audioSample.sampleTime)*1000 + submitted - audioSample.received;
            outputOffsetMs = submitted - audioSample.outputAt;
          }
          // Text is the final stratum in the original host, above depth-tested
          // world and HUD geometry. Rebuild the captured canvas so old text
          // cannot stick to the backdrop when a game doesn't wipe every frame.
          if (!direct && !layered) {
            output.clearRect(0, 0, canvas.width, canvas.height);
            output.drawImage(backdrop, 0, 0);
            if (renderer.backend === "Panel") output.drawImage(surface, 0, 0, canvas.width, canvas.height);
            else if (glLayer) glLayer();
            else if (panel) {
              // Snapshot the submitted swap texture before it expires. Reading
              // the WebGPU canvas directly can composite a transparent frame.
              const image = surface.transferToImageBitmap();
              try { output.drawImage(image, 0, 0); }
              finally { image.close(); }
            } else output.drawImage(surface, 0, 0);
            if (hasText) output.drawImage(textSurface, 0, 0);
          }
          if (panel) {
            const pixels = output.getImageData(0, 0, canvas.width, canvas.height).data;
            port.postMessage({type:"pixels", pixels, sounds:sounds.splice(0)}, [pixels.buffer]);
            return;
          }
          if (capturePending) {
            capturePending = false;
            void capture();
          }
          if (["default","none","crosshair","pointer"].includes(globalThis.__oskiewarCursor)) canvas.style.cursor=globalThis.__oskiewarCursor;
          if (profile) {
            if (sampleStart === undefined || cued) {
              sampleStart = stamp;
              port.postMessage({type: "first-frame", backend: renderer.backend, screenEffect:renderer.screenEffect, audioRelayMs, sampleToSubmitMs, outputOffsetMs, audioFrame: audioSample?.frame, bass:audioSample?.low, treble:audioSample?.high, gpuMs: renderer.gpuMs, triangles: renderer.scene.triangleCount, width: canvas.width, height: canvas.height});
            } else {
              sampleFrames++;
              renderMs += performance.now() - renderStart;
              const elapsed = stamp - sampleStart;
              if (elapsed >= 250) {
                port.postMessage({type: "frame-stats", frames: sampleFrames, elapsed, renderMs,
                  backend: renderer.backend, screenEffect:renderer.screenEffect, audioRelayMs, sampleToSubmitMs, outputOffsetMs, audioFrame: audioSample?.frame, bass:audioSample?.low, treble:audioSample?.high, gpuMs: renderer.gpuMs, triangles: renderer.scene.triangleCount, width: canvas.width, height: canvas.height});
                sampleStart = stamp;
                sampleFrames = 0;
                renderMs = 0;
              }
            }
          }
          if (!cued) requestAnimationFrame(frame);
        } catch (error) { report(error); }
      }
      port.onmessage = async ({data}) => {
        if (panel) {
          if (data.type !== "step" || !running) return;
          globalThis.__oskiewarKeys.clear();
          for (const key of data.keys) globalThis.__oskiewarKeys.add(key);
          Object.assign(globalThis.__oskiewarTouch.pointer, data.pointer);
          panelPad = data.pad;
          // Curated walls can distribute a common score to every viewer.
          // It arrives before simulation, even on a zero-step display frame.
          if (data.shared !== undefined && typeof mod?.shared === "function") {
            try { await mod.shared(data.shared); } catch (error) { report(error); return; }
          }
          renderAlpha = data.alpha ?? 1;
          frame(previous + data.elapsed, data.steps);
          return;
        }
        if (concert && (data.type === "audio" || data.type === "play") && data.audio) {
          const a = data.audio;
          if ([a.low,a.high,a.peak,a.sampleTime,a.received,a.graphTime,a.outputAt,a.frame].every(Number.isFinite))
            audioSample = a;
        }
        if (data.type === "audio" && cued && data.refresh && running && audioSample) {
          frame(performance.now());
          return;
        }
        if (data.type === "play" && cued) {
          cued = false;
          previous = performance.now();
          sampleStart = undefined;
          requestAnimationFrame(frame);
          return;
        }
        if (data.type === "account") { account = data.account?.handle ? data.account : null; publishAccount(); return; }
        if (data.type !== "capture" || !running) return;
        if (direct || layered) {
          capturePending = true;
          if (cued) frame(performance.now());
        } else await capture();
      };
      if (!panel) requestAnimationFrame(frame);
      port.postMessage({type:"ready", backend: renderer.backend});
    } catch (error) { report(error); }
  });
}

export function engineSource(panelScene) {
  if (panelScene) return `(${engineBootstrap})(null,null,${panelScene})`;
  return `(${engineBootstrap})(${createOskieWebGPU},${createScreenFx})`;
}

export function engineSandboxDocument(nonce) {
  const source = engineSource().replace(/<\//g, "<\\/");
  return `<!doctype html><html><head><meta charset="utf-8"><meta http-equiv="Content-Security-Policy" content="default-src 'none'; script-src 'nonce-${nonce}' blob:; worker-src blob:; img-src blob: data:; media-src blob:; font-src blob:; style-src 'unsafe-inline'; connect-src blob:; base-uri 'none'; form-action 'none'"></head><body><script nonce="${nonce}">${source}</script></body></html>`;
}
