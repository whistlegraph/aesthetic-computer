import {connectSplitGamepads, performanceAxis} from "../lib/split-gamepads.mjs";
import {bagItemAddress, generatedTapeRecipe} from "../lib/bag-address.mjs";
import {merryFrame} from "../lib/merry-order.mjs";
// Split pieces, or full commands separated by |. Use split:edge for a one-pixel seam.
// split horizontal mo*:bpm157 ^top | mo* ^kit | mo* ^bass
const columns = new Set(["v", "vertical", "side"]);
const rows = new Set(["h", "horizontal", "stack"]);
const merry = /^mo(?:\d+(?:\.\d+)?|\.\d+)?\*?(?::|$)/i;
let group, clockTimer, bagRequest, activeTour;

function parsePanes(params) {
  if (params.length === 1 && params[0] === "butterfly") {
    return {side:false, panes:[["!tto"], ["!5mj"], ["!psh"], ["!2xz"]]};
  }
  if (params.length === 1 && params[0] === "ground-glass") {
    return {side:false, panes:["quill","reedrim","root","heel"].map(stem => ["video","scrub",stem,"16","60"])};
  }
  const words = params.length === 1 && params[0] === "night-relay"
    ? ["horizontal", "mo*:bpm157:border1:inset2:colorcyan", "^top", "|", "mo*:border1:inset2:colorcoral", "^kit", "|", "mo*:border1:inset2:colorviolet", "^bass"]
    : [...params];
  const grouped = words.includes("|");
  let side = false;
  if (grouped && (columns.has(words[0]) || rows.has(words[0]))) {
    side = columns.has(words.shift());
  }
  if (!grouped) {
    // The original trailing h / horizontal flag puts standalone pieces side by side.
    side = words.includes("h") || words.includes("horizontal");
    const [first = "prompt", second = first] = words.filter(word => !rows.has(word));
    return {side, panes: [[first], [second]]};
  }
  const panes = [[]];
  for (const word of words) {
    if (word === "|") panes.push([]);
    else panes.at(-1).push(word);
  }
  if (panes.some(lane => !lane.length)) return;
  return {side, panes};
}

function isTapeLane(words) {
  return !!generatedTapeRecipe(words[0]) || /^(?:video~)?![a-z0-9]+$/i.test(words.join("~")) ||
    /^video~(?:scrub|synth)(?:~|$)/.test(words.join("~"));
}

function isClockedLane(words) {
  return isTapeLane(words) || /^clock(?:[:~]|$)/i.test(words[0]) || /^\*[a-z0-9]+$/i.test(words[0]);
}

// Runs in the host document with the pane windows and their shared audio device.
function connectFrames(upcoming, connectPads, columns, axis) {
  const frames = Array.from(document.querySelectorAll("#content iframe[data-split-pane]"));
  const firstPane = frames[0].parentElement;
  const target = location.origin;
  const post = (frame, data) => frame?.contentWindow?.postMessage(data, target);
  const bridge = {
    get top() { return frames[0]; }, get bottom() { return frames[1]; }, frames, columns,
    sendToTop: data => post(frames[0], data),
    sendToBottom: data => post(frames[1], data),
    sendToBoth: data => {post(frames[0], {...data,to:1});post(frames[1], {...data,to:2});}
  };
  const groupId = new URL(frames[0].src).searchParams.get("splitmix");
  if (!groupId) {
    for (const [i, frame] of frames.entries()) {
      const label = document.createElement("div");
      label.className = "split-label";
      label.textContent = "P" + (i + 1) + ": " + decodeURIComponent(new URL(frame.src).pathname.slice(1));
      frame.after(label);
    }
  }
  let context;
  let audioEpoch;
  if (groupId) {
    bridge.groupId = groupId;
    bridge.audio = options => {
      if (!context || context.state === "closed") {
        // Allow two device callbacks of headroom for a live ensemble. Explicit
        // latency settings still win, and all panes share this one device.
        context = new AudioContext(options?.latencyHint === "interactive"
          ? {...options, latencyHint:.022} : options);
        bridge.output = context.createGain();
        bridge.output.connect(context.destination);
        audioEpoch = undefined;
      }
      return context;
    };
    // Only the next section is cued. Each incoming worklet runs on the live
    // device clock, behind a muted output until its pane becomes playable.
    const gains = new WeakMap(), cued = new Map();
    bridge.paneOutput = frame => {
      if (!gains.has(frame)) {
        const node = context.createGain();
        node.gain.value = frames.includes(frame) ? 1 : 0;
        node.connect(bridge.output);
        gains.set(frame, node);
      }
      return gains.get(frame);
    };
    function discard(frame) {
      frame.remove();
      gains.get(frame)?.disconnect();
      gains.delete(frame);
    }
    const address = frame => frame?.dataset.splitSource || frame?.src;
    function prepare(sources) {
      frames.forEach((current, i) => {
        const src = sources?.[i] && new URL(sources[i], target);
        const next = cued.get(i);
        const tapeFormat = path => /^\/!s-[a-z0-9]+-(\d+(?:\.\d+)?-\d+)$/.exec(path)?.[1];
        const format = tapeFormat(new URL(address(current)).pathname);
        if (format && src?.origin === target && tapeFormat(src.pathname) === format) {
          if (next) { discard(next); cued.delete(i); }
          if (src.href !== address(current)) {
            current.dataset.splitCue = src.pathname.slice(1);
            current.contentWindow.acPrepareSplitTape?.(current.dataset.splitCue);
          }
          return;
        }
        if (src?.origin === target && address(next) === src.href) return;
        if (next) {
          if (src?.origin === target && src.href !== address(current) &&
              next.contentWindow.acCueSplitPiece?.(src.href)) {
            next.dataset.splitSource = src.href;
            return;
          }
          discard(next);
          cued.delete(i);
        }
        if (!src || src.origin !== target || address(current) === src.href) return;
        const frame = document.createElement("iframe");
        frame.allow = "autoplay";
        frame.inert = true;
        frame.className = "split-cue";
        frame.src = src.href;
        current.parentElement.append(frame);
        cued.set(i, frame);
      });
    }
    bridge.section = (sources, upcoming) => {
      frames.forEach((current, i) => {
        const url = new URL(sources[i], target);
        if (url.origin !== target) return;
        // If a performer entered the prompt in one seat, the score still
        // owns the next section. Restore that instrument at the next cut.
        if (current.contentWindow.location.pathname === "/prompt") {
          delete current.dataset.splitSource;
          current.src = url.href;
          return;
        }
        if (address(current) === url.href) return;
        if (current.contentWindow.acTakeSplitTape?.(url.pathname.slice(1))) {
          current.dataset.splitSource = url.href;
          delete current.dataset.splitCue;
          return;
        }
        const next = cued.get(i);
        if (address(next) !== url.href) {
          delete current.dataset.splitSource;
          current.src = url.href;
          return;
        }
        cued.set(i, current);
        next.id = current.id;
        next.title = current.title;
        next.dataset.splitPane = current.dataset.splitPane;
        current.removeAttribute("id");
        current.removeAttribute("data-split-pane");
        frames[i] = next;
        current.inert = true;
        current.className = "split-cue";
        next.inert = false;
        next.className = "";
        // Both ramps use the same device time. A held gesture can never
        // delay the conductor, and an unchanged pane keeps its gesture.
        const at = context?.currentTime;
        if (at !== undefined) for (const [frame, from, to] of [[current, 1, 0], [next, 0, 1]]) {
          const gain = gains.get(frame)?.gain;
          gain?.cancelScheduledValues(at);
          gain?.setValueAtTime(from, at);
          gain?.linearRampToValueAtTime(to, at + 0.008);
        }

      });
      // Let retiring worklets release their buffers before starting new ones.
      clearTimeout(bridge.prepareTimer);
      bridge.prepareTimer = setTimeout(() => prepare(upcoming), 32);
    };
    if (upcoming) prepare(upcoming);
    // One output timestamp and one network reading for every deck in the split.
    let stampAt = -Infinity, zeroFrame, lastOffset;
    bridge.deckZeroFrame = () => {
      const net = window.acSplitDeckClock;
      if (context?.state !== "running") return null;
      const offset = net?.id === groupId ? net.offset : 0;
      if (offset !== lastOffset || performance.now() - stampAt > 2000) {
        const stamp = context.getOutputTimestamp?.();
        if (context.currentTime < 0.2) return null;
        const stamped = stamp?.contextTime > 0 && stamp.performanceTime > 0;
        const outputTime = stamped ? stamp.contextTime : context.currentTime - (context.outputLatency || context.baseLatency || 0);
        const utc = performance.timeOrigin + (stamped ? stamp.performanceTime : performance.now()) + offset;
        const measured = Math.round((outputTime - utc / 1000) * context.sampleRate);
        // Output timestamps jitter by render quanta. Follow slow device drift
        // without nudging every locked deck on each noisy observation.
        const error = measured - zeroFrame;
        if (zeroFrame === undefined || Math.abs(offset - lastOffset) > 2 || Math.abs(error) > context.sampleRate * 0.1) zeroFrame = measured;
        else zeroFrame += Math.round(error * 0.05);
        lastOffset = offset;
        stampAt = performance.now();
      }
      return zeroFrame;
    };
    bridge.audioTimeAt = epoch => {
      const net = window.acSplitDeckClock;
      if (net?.id === groupId) {
        const zero = bridge.deckZeroFrame();
        if (zero != null) return (Math.round((epoch + net.offset) * context.sampleRate / 1000) + zero) / context.sampleRate;
      }
      // Both worklets address the very same device frame for a UTC deadline.
      if (audioEpoch === undefined) {
        const stamp = context.getOutputTimestamp();
        audioEpoch = stamp.contextTime > 0
          ? performance.timeOrigin + stamp.performanceTime - stamp.contextTime * 1000
          : Date.now() - (context.currentTime - (context.outputLatency || 0)) * 1000;
      }
      return (epoch - audioEpoch) / 1000;
    };
  }
  window.__splitFrames = bridge;
  const stopPads = groupId && connectPads(bridge, axis);
  function relay(event) {
    if (event.origin !== target || !event.data || typeof event.data !== "object" || event.data._splitRelay) return;
    const from = frames.findIndex(frame => frame.contentWindow === event.source);
    if (from < 0) return;
    for (const [i, frame] of frames.entries()) {
      if (i !== from && (!event.data.to || event.data.to === i+1)) {
        post(frame, {...event.data, from:from+1, _splitRelay:true});
      }
    }
  }
  window.addEventListener("message", relay);
  const removed = new MutationObserver(() => {
    if (firstPane.isConnected) return;
    removed.disconnect();
    stopPads?.();
    clearTimeout(bridge.prepareTimer);
    if (context && context.state !== "closed") context.close().catch(() => {});
    window.removeEventListener("message", relay);
    if (window.__splitFrames === bridge) delete window.__splitFrames;
  });
  removed.observe(document.body, {subtree:true, childList:true});
}

async function boot({params, colon, dom, notice, send, clock, system}) {
  const edge = colon?.includes("edge");
  const bagName = params.length === 1 && /^\^[\w-]+$/.test(params[0]) && params[0].slice(1).toLowerCase();
  let layout;
  if (bagName) {
    const request = bagRequest = new AbortController();
    try {
      const response = await fetch("/aesthetic.computer/bags.json", {cache:"no-cache", signal:request.signal});
      if (!response.ok) throw new Error("HTTP " + response.status);
      const {bags} = await response.json();
      if (request.signal.aborted) return;
      const items = Object.hasOwn(bags, bagName) && bags[bagName].items;
      if (!items?.length) { notice("NO PIECES IN ^" + bagName); return; }
      layout = {side:false, panes:items.map(item => bagItemAddress(item).split("~"))};
    } catch {
      if (!request.signal.aborted) notice("COULD NOT OPEN ^" + bagName);
      return;
    } finally {
      if (bagRequest === request) bagRequest = undefined;
    }
  } else layout = parsePanes(params);
  if (!layout) { notice("SPLIT NEEDS A PIECE ON EACH SIDE OF |"); return; }
  const {side, panes} = layout;
  const quad = colon?.includes("quad") || (bagName && panes.length === 4);
  if (quad && panes.length !== 4) { notice("SPLIT:QUAD NEEDS FOUR PANES"); return; }
  const nine = colon?.includes("3x3") || (bagName && panes.length === 9);
  if (nine && panes.length !== 9) { notice("SPLIT:3X3 NEEDS NINE PANES"); return; }
  const gridSize = nine ? 3 : quad ? 2 : 0;
  const linked = panes.every(lane => merry.test(lane[0]));
  const clocked = panes.every(isClockedLane);
  const id = linked || clocked ? crypto.randomUUID() : null;
  if (clocked) {
    const publishClock = async (samples = 1) => {
      for (let i = 0; i < samples && clockTimer === timer; i++) {
        if (await clock.resync() && clockTimer === timer) {
          const offset = clock.networkTime() - (performance.timeOrigin + performance.now());
          send({type:"split:deck-clock", content:{id, offset}});
        }
      }
    };
    const timer = clockTimer = setInterval(publishClock, 30000);
    // Discard boot queue latency as soon as a shorter round trip arrives.
    publishClock(3);
  }
  if (linked) {
    const free = token => token.split(":").includes("free");
    const tempo = token => token.match(/:bpm(\d+(?:\.\d+)?)/i)?.[1];
    const bpm = panes.filter(lane => !free(lane[0])).map(lane => tempo(lane[0])).find(Boolean) || "120";
    for (const lane of panes) {
      const value = free(lane[0]) ? tempo(lane[0]) || bpm : bpm;
      lane[0] = lane[0].replace(/:bpm\d+(?:\.\d+)?/i, "").replace(/^[^:]+/, "$&:bpm" + value);
    }
    function updateAddress() {
      const words = [side ? "vertical" : "horizontal", ...panes.flatMap((lane, i) => i ? ["|", ...lane] : lane)];
      send({type:"rewrite-url-path", content:{path:"/split" + (nine ? ":3x3" : quad ? ":quad" : "") + (edge ? ":edge" : "") + "~" + words.map(encodeURIComponent).join("~")}});
    }
    group = new BroadcastChannel("ac-merry-" + id);
    const ready = new Set();
    const synced = clock.resync();
    let start, transport;
    const timing = (utc, authority) => ({utc, at:Date.now() + utc - clock.networkTime(), authority});
    const channel = group;
    group.onmessage = async ({data}) => {
      if (data?.type === "lane-state" && Number.isInteger(data.pane) && panes[data.pane-1] &&
          Number.isFinite(data.bpm) && data.bpm >= 20 && data.bpm <= 400) {
        const lane = panes[data.pane-1];
        lane[0] = lane[0].replace(/:free(?=:|$)/g, "").replace(/:bpm[\d.]+/, ":bpm" + data.bpm);
        if (data.free) lane[0] += ":free";
        updateAddress();
        return;
      }
      if (data?.type === "join" && transport) {
        channel.postMessage({type:"grid", pane:data.pane, ...transport});
        return;
      }
      if (data?.type === "set-tempo" && Number.isFinite(data.bpm) && data.bpm >= 20 && data.bpm <= 400) {
        if (!transport) return;
        const change = timing(clock.networkTime() + 80, start.authority);
        const beat = transport.beat + (change.at - transport.at) * transport.bpm / 60000;
        transport = {at:change.at, beat, bpm:data.bpm};
        group.postMessage({type:"tempo", ...change, ...transport});
        for (const lane of panes) if (!free(lane[0])) lane[0] = lane[0].replace(/:bpm[\d.]+/, ":bpm" + data.bpm);
        updateAddress();
        return;
      }
      if (data?.type !== "ready" || !Number.isInteger(data.pane) || data.pane < 1 || data.pane > panes.length) return;
      ready.add(data.pane);
      if (ready.size === panes.length) {
        const online = await synced;
        if (group !== channel) return;
        const barMs = 240000 / Number(bpm);
        start ??= timing(Math.ceil((clock.networkTime() + 350) / barMs) * barMs, online ? "NET UTC" : "LOCAL");
        transport ??= {at:start.at, beat:0, bpm:Number(bpm)};
        channel.postMessage({type:"start", ...start});
      }
    };
  }
  const paneSource = (words, index) => {
    const route = words.map(word => encodeURIComponent(word).replace(/%3A/gi, ":")).join("~");
    const query = new URLSearchParams({nogap:"true", player:String(index+1)});
    const density = new URLSearchParams(location.search).get("density");
    if (density) query.set("density", density);
    if (id) {
      query.set("splitmix", id);
      if (clocked && isTapeLane(words)) query.set("deck", "1");
      query.set("lanes", String(panes.length));
    }
    return "/" + route + "?" + query.toString();
  };
  const sources = panes.map(paneSource);
  let upcoming;
  if (clocked && system?.merry?.running) {
    activeTour = system.merry;
    const sourcesFor = piece => {
      if (!piece) return;
      const [disk, ...params] = piece.split("~");
      const [name, ...flags] = disk.split(":");
      if (name !== "split" || flags.some(flag => flag !== "edge" && flag !== "quad" && flag !== "3x3") ||
          flags.includes("edge") !== !!edge || flags.includes("quad") !== !!quad || flags.includes("3x3") !== !!nine ||
          !params.includes("|")) return false;
      const next = parsePanes(params);
      if (!next || next.side !== side || next.panes.length !== panes.length || !next.panes.every(isClockedLane)) return false;
      return next.panes.map(paneSource);
    };
    const nextSources = () => {
      const tour = activeTour;
      const current = sourcesFor(tour.pipeline[tour.currentIndex].piece);
      if (!current) return;
      const upcoming = current.slice();
      const rest = tour.pipeline.slice(tour.currentIndex+1);
      if (tour.loop) rest.push(...(tour.nextOrder || tour.pipeline));
      // Each seat gets at most one muted understudy. Keep it across sections
      // that repeat the active part, without starting another AC or audio device.
      for (const entry of rest) {
        if (entry.piece.split("~").some(word => word.startsWith("!") && !generatedTapeRecipe(word))) break;
        const next = sourcesFor(entry.piece);
        if (!next) break;
        for (let i=0; i<current.length; i++) if (upcoming[i] === current[i]) upcoming[i] = next[i];
      }
      return upcoming;
    };
    upcoming = nextSources();
    send({type:"merry:address", content:{command:activeTour.originalCommand}});
    activeTour.cutSplit = piece => {
      const sources = sourcesFor(piece);
      if (!sources) return false;
      send({type:"split:section", content:{id, sources, upcoming:nextSources()}});
      return true;
    };
  }
  dom.html`
    <style>
      #content {position:absolute; inset:0; ${gridSize
        ? "display:grid;grid-template:repeat("+gridSize+",minmax(0,1fr)) / repeat("+gridSize+",minmax(0,1fr));gap:" + (edge ? 1 : 0) + "px"
        : "display:flex;flex-direction:" + (side ? "row" : "column")};
        width:100%; height:100%; padding:0; margin:0; background:${gridSize && edge ? "#948eaa" : "#121212"}; pointer-events:auto}
      #content .split-label {position:absolute;left:4px;top:4px;z-index:1;pointer-events:none;
        font:10px monospace;color:#ccc;background:#333;padding:2px 6px}
      #content .split-label:last-child {${side ? "left:auto;right:4px" : "top:auto;bottom:4px"}}
      #content .split-pane {position:relative;display:flex; flex:1 1 0; min-width:0; min-height:0; box-sizing:border-box; padding:var(--inset); background:#121212}
      #content .split-pane[data-pad]::after {content:"";position:absolute;inset:0;pointer-events:none;border:3px solid var(--pad,#ffdd8a);box-shadow:inset 0 0 0 1px #39293c;z-index:2}
      #content .split-pane[data-pad="1"]::after {--pad:#79dfce}
      #content .split-pane[data-pad="2"]::after {--pad:#f6a0cb}
      #content .split-pane[data-pad="3"]::after {--pad:#8dc8ff}
      #content .split-cue {position:absolute;inset:0;visibility:hidden;pointer-events:none}
      #content .split-edge {flex:0 0 0; position:relative; z-index:1; pointer-events:none}
      #content .split-edge::after {content:""; position:absolute; inset:0;
        ${side ? "width" : "height"}:1px; background:#948eaa}
      #content iframe {display:block; min-width:0; min-height:0; width:100%; height:100%; box-sizing:border-box; border:var(--border) solid var(--color)}
    </style>
    ${sources.map((src, i) => {
      const {border, inset, color} = merryFrame(panes[i][0]);
      return `<div class="split-pane" style="--inset:${inset}px;--border:${border}px;--color:${color}">
        <iframe data-split-pane="${i+1}" id="${["split-top","split-bottom"][i] || "split-" + (i+1)}"
          title="Piece ${i+1}" allow="autoplay" src="${src.replaceAll("&", "&amp;")}"></iframe></div>`;
    }).join(edge && !gridSize ? '<div class="split-edge" aria-hidden="true"></div>' : "")}
    <script>(${connectFrames.toString()})(${JSON.stringify(upcoming || null)}, ${connectSplitGamepads.toString()}, ${gridSize || 1}, ${performanceAxis.toString()})</script>
  `;
}
function leave() {
  if (activeTour) delete activeTour.cutSplit;
  activeTour = undefined;
  bagRequest?.abort();
  clearInterval(clockTimer);
  clockTimer = undefined;
  group?.close();
  group = undefined;
}
function act({event, jump}) { if (event.is("keyboard:down:Escape")) jump("prompt"); }
function paint({wipe}) { wipe(18); return false; }
function meta() { return {title:"Split View", desc:"Run pieces side by side or stacked."}; }
export {boot, paint, act, leave, meta};
