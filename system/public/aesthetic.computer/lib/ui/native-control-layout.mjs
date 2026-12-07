// A piece paints a document in AC pixels. Its native controls occupy the same
// document coordinates, keeping browser focus, hit testing and scrolling intact.
export function attachNativeControlLayout(root, describe) {
  const canvas = document.querySelector("canvas[data-ac-visit-canvas]");
  const page = root.firstElementChild;
  const keys = new WeakMap();
  let nodes = new Map(), nextKey = 0, revision = 0, previous = "", frame = 0;
  const lifetime = new AbortController(), events = { signal: lifetime.signal };
  const colors = matchMedia("(forced-colors: active)");
  const probe = document.createElement("span");
  probe.setAttribute("aria-hidden", "true");
  probe.style.cssText = "position:absolute;width:1rem;height:1px;pointer-events:none;color:CanvasText;background:Canvas;border:1px solid Highlight";
  root.append(probe);
  function publish() {
    frame = 0;
    if (!root.isConnected || !canvas?.width) return;
    const rect = canvas.getBoundingClientRect(), scale = rect.width / canvas.width;
    if (!scale) return;
    const currentNodes = new Map();
    function item(node, kind, text = node.textContent) {
      if (!keys.has(node)) keys.set(node, ++nextKey);
      const key = keys.get(node);
      currentNodes.set(key, node);
      return { key, kind, text };
    }
    const lines = describe(item);
    nodes = currentNodes;
    const style = getComputedStyle(probe);
    const doc = { lines, width: Math.floor(root.clientWidth / scale),
      target: Math.ceil(44 / scale), em: probe.getBoundingClientRect().width / scale,
      colors: colors.matches ? [style.backgroundColor, style.color, style.borderColor].map(c => c.match(/\d+/g).slice(0,3).map(Number)) : null };
    const serialized = JSON.stringify(doc);
    if (serialized !== previous) {
      previous = serialized;
      window.signal({ type: "native-controls:document", revision: ++revision, ...doc });
    }
    sendView();
  }
  let lastView = "";
  function sendView() {
    const scale = canvas.getBoundingClientRect().width / canvas.width;
    if (!scale) return;
    const active = document.activeElement;
    const view = { scroll: Math.round(root.scrollTop / scale),
      focus: active?.matches(":focus-visible") ? keys.get(active) || 0 : 0 };
    const serial = JSON.stringify(view);
    if (lastView !== serial) {
      lastView = serial;
      window.signal({ type: "native-controls:view", ...view });
    }
  }
  window.when("dom:place-controls", layout => {
    if (!root.isConnected || layout.revision !== revision) return;
    const scale = canvas.getBoundingClientRect().width / canvas.width;
    page.style.height = layout.height * scale + "px";
    for (const { key, x, y, w, h } of layout.boxes) {
      const n = nodes.get(key);
      if (!n) continue;
      Object.assign(n.style, { position: "absolute", left: x * scale + "px", top: y * scale + "px",
        width: w * scale + "px", height: h * scale + "px" });
    }
    root.dataset.acPainted = "";
    sendView();
  });
  function schedule() { if (!frame) frame = requestAnimationFrame(publish); }
  const resize = new ResizeObserver(schedule);
  for (const n of [canvas, root, probe]) resize.observe(n);
  const observer = new MutationObserver(schedule);
  observer.observe(page, { subtree: true, childList: true, characterData: true, attributes: true,
    attributeFilter: ["hidden", "disabled", "aria-disabled", "data-active", "value", "max"] });
  observer.observe(root, { attributes: true, attributeFilter: ["data-over"] });
  const canvasSize = new MutationObserver(schedule);
  canvasSize.observe(canvas, { attributes: true, attributeFilter: ["width", "height"] });
  for (const type of ["focusin", "focusout", "scroll"]) root.addEventListener(type, sendView, events);
  root.addEventListener("input", schedule, events);
  colors.addEventListener("change", schedule, events);
  schedule();
  return () => { lifetime.abort(); cancelAnimationFrame(frame); observer.disconnect(); resize.disconnect(); canvasSize.disconnect(); };
}
