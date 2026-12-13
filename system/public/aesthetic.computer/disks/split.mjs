// Split two pieces, or two full commands separated by |.
// split vertical mo:bpm157 nick skip | mo glow dusk
const columns = new Set(["v", "vertical", "side"]);
const rows = new Set(["h", "horizontal", "stack"]);
const merry = /^mo(?:\d+(?:\.\d+)?|\.\d+)?\*?(?::|$)/i;
let group;

function parsePanes(params) {
  const words = [...params];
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
  const bar = words.indexOf("|");
  const panes = [words.slice(0, bar), words.slice(bar + 1)];
  if (panes.some(lane => !lane.length || lane.includes("|"))) return;
  return {side, panes};
}

// Runs in the host document, where the two actual frame windows live.
function connectFrames() {
  const first = document.getElementById("split-top");
  const second = document.getElementById("split-bottom");
  const target = location.origin;
  const post = (frame, data) => frame.contentWindow?.postMessage(data, target);
  const bridge = {
    top:first, bottom:second,
    sendToTop: data => post(first, data),
    sendToBottom: data => post(second, data),
    sendToBoth: data => {post(first, {...data,to:1});post(second, {...data,to:2});}
  };
  const groupId = new URL(first.src).searchParams.get("splitmix");
  if (!groupId) {
    for (const [i, frame] of [first, second].entries()) {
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
        context = new AudioContext(options);
        audioEpoch = undefined;
      }
      return context;
    };
    bridge.audioTimeAt = epoch => {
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
  function relay(event) {
    if (event.origin !== target || !event.data || typeof event.data !== "object" || event.data._splitRelay) return;
    if (event.source === first.contentWindow) post(second, {...event.data, from:1, _splitRelay:true});
    if (event.source === second.contentWindow) post(first, {...event.data, from:2, _splitRelay:true});
  }
  window.addEventListener("message", relay);
  const removed = new MutationObserver(() => {
    if (first.isConnected) return;
    removed.disconnect();
    if (context && context.state !== "closed") context.close().catch(() => {});
    window.removeEventListener("message", relay);
    if (window.__splitFrames === bridge) delete window.__splitFrames;
  });
  removed.observe(document.body, {subtree:true, childList:true});
}

function boot({params, dom, notice, send, clock}) {
  const layout = parsePanes(params);
  if (!layout) { notice("SPLIT NEEDS A PIECE ON EACH SIDE OF |"); return; }
  const {side, panes} = layout;
  const linked = panes.every(lane => merry.test(lane[0]));
  const id = linked ? crypto.randomUUID() : null;
  if (linked) {
    const bpm = panes.map(lane => lane[0].match(/:bpm(\d+(?:\.\d+)?)/i)?.[1]).find(Boolean) || "120";
    for (const lane of panes) lane[0] = lane[0].replace(/:bpm\d+(?:\.\d+)?/i, "") + ":bpm" + bpm;
    group = new BroadcastChannel("ac-merry-" + id);
    const ready = new Set();
    const synced = clock.resync();
    let start;
    const timing = (utc, authority) => ({utc, at:Date.now() + utc - clock.networkTime(), authority});
    const channel = group;
    group.onmessage = async ({data}) => {
      if (data?.type === "set-tempo" && Number.isFinite(data.bpm) && data.bpm >= 20 && data.bpm <= 400) {
        group.postMessage({type:"tempo", bpm:data.bpm, ...timing(clock.networkTime() + 80, start?.authority)});
        for (const lane of panes) lane[0] = lane[0].replace(/:bpm[\d.]+/, ":bpm" + data.bpm);
        const words = ["split", side ? "vertical" : "horizontal", ...panes[0], "|", ...panes[1]];
        send({type:"rewrite-url-path", content:{path:"/" + words.map(encodeURIComponent).join("~")}});
        return;
      }
      if (data?.type !== "ready" || ![1,2].includes(data.pane)) return;
      ready.add(data.pane);
      if (ready.size === 2) {
        const online = await synced;
        if (group !== channel) return;
        const barMs = 240000 / Number(bpm);
        start ??= timing(Math.ceil((clock.networkTime() + 350) / barMs) * barMs, online ? "NET UTC" : "LOCAL");
        channel.postMessage({type:"start", ...start});
      }
    };
  }
  const sources = panes.map((words, index) => {
    const route = words.map(word => encodeURIComponent(word).replace(/%3A/gi, ":")).join("~");
    const query = new URLSearchParams({nogap:"true", player:String(index+1)});
    const density = new URLSearchParams(location.search).get("density");
    if (density) query.set("density", density);
    if (id) {
      query.set("splitmix", id);
    }
    return "/" + route + "?" + query.toString().replaceAll("&", "&amp;");
  });
  dom.html`
    <style>
      #content {position:absolute; inset:0; display:flex; flex-direction:${side ? "row" : "column"};
        width:100%; height:100%; padding:0; margin:0; background:#121212; pointer-events:auto}
      #content .split-label {position:absolute;left:4px;top:4px;z-index:1;pointer-events:none;
        font:10px monospace;color:#ccc;background:#333;padding:2px 6px}
      #content .split-label:last-child {${side ? "left:auto;right:4px" : "top:auto;bottom:4px"}}
      #content iframe {display:block; flex:1 1 0; min-width:0; min-height:0; width:100%; height:100%; border:0}
    </style>
    <iframe id="split-top" title="First piece" allow="autoplay" src="${sources[0]}"></iframe>
    <iframe id="split-bottom" title="Second piece" allow="autoplay" src="${sources[1]}"></iframe>
    <script>(${connectFrames.toString()})()</script>
  `;
}
function leave() { group?.close(); group = undefined; }
function act({event, jump}) { if (event.is("keyboard:down:Escape")) jump("prompt"); }
function paint({wipe}) { wipe(18); return false; }
function meta() { return {title:"Split View", desc:"Run two pieces side by side or stacked."}; }
export {boot, paint, act, leave, meta};
