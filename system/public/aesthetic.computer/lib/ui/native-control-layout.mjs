// Measure the actual native hit targets and project their edges into the AC framebuffer.
// The CSS faces remain available during resize, in forced colors and when the piece exits.
export function attachNativeControlLayout(root) {
  const canvas = document.querySelector("canvas[data-ac-visit-canvas]");
  if (!canvas) return () => {};
  const colors = matchMedia("(forced-colors: active)");
  let revision = 0, frame = 0, previous = "", closed = false;
  const lifetime = new AbortController();
  const events = { signal: lifetime.signal };
  function measure() {
    frame = 0;
    if (closed || colors.matches || !root.isConnected) return;
    const rect = canvas.getBoundingClientRect();
    if (!rect.width || !rect.height) return;
    const scaleX = canvas.width / rect.width, scaleY = canvas.height / rect.height;
    const px = x => Math.round((x - rect.left) * scaleX);
    const py = y => Math.round((y - rect.top) * scaleY);
    const controls = [];
    for (const node of root.querySelectorAll("[data-ac-face]")) {
      const b = node.getBoundingClientRect();
      if (!b.width || !b.height || b.bottom < rect.top || b.top > rect.bottom) continue;
      const x = px(b.left), y = py(b.top);
      const control = { kind: node.dataset.acFace, x, y, w: px(b.right) - x, h: py(b.bottom) - y,
        focused: node.matches(":focus-visible") };
      if (control.kind === "seek") control.fraction = Number(node.max) > 0 ? node.valueAsNumber / Number(node.max) : 0;
      else {
        const icon = node.querySelector(".pixel-icon")?.getBoundingClientRect();
        if (icon) {
          control.iconX = px(icon.left + icon.width / 2);
          control.iconY = py(icon.top + icon.height / 2);
        }
        control.showPause = node.dataset.glyph === "pause";
      }
      controls.push(control);
    }
    const snapshot = JSON.stringify([canvas.width, canvas.height, controls]);
    if (snapshot === previous) return;
    previous = snapshot;
    delete root.dataset.acPainted;
    window.signal({ type: "native-controls:layout", revision: ++revision, controls,
      width: canvas.width, height: canvas.height });
  }
  function schedule() {
    if (!closed && !frame) frame = requestAnimationFrame(measure);
  }
  function reset() {
    previous = "";
    delete root.dataset.acPainted;
    schedule();
  }
  window.when("native-controls:painted", drawn => {
    if (!closed && drawn === revision && !colors.matches) root.dataset.acPainted = "";
  });
  const resize = new ResizeObserver(schedule);
  resize.observe(canvas); resize.observe(root); resize.observe(root.firstElementChild);
  const mutations = new MutationObserver(schedule);
  mutations.observe(root.firstElementChild, { childList: true, subtree: true, characterData: true, attributes: true });
  const canvasSize = new MutationObserver(reset);
  canvasSize.observe(canvas, { attributes: true, attributeFilter: ["width", "height"] });
  for (const event of ["scroll", "focusin", "focusout", "input"]) root.addEventListener(event, schedule, events);
  colors.addEventListener("change", reset, events);
  document.fonts?.addEventListener("loadingdone", schedule, events);
  schedule();
  return () => {
    closed = true; cancelAnimationFrame(frame); lifetime.abort();
    resize.disconnect(); mutations.disconnect(); canvasSize.disconnect();
    delete root.dataset.acPainted;
  };
}
