// The host owns this badge so it also covers a parked prompt or an open MIME reel.
import { createRolloutBadge, deploySteps } from "./release-badge.mjs";

export function createRolloutOverlay() {
  const paint = createRolloutBadge();
  const badge = document.createElement("a");
  badge.href = "/commits";
  badge.style.cssText = "position:fixed;top:max(8px,env(safe-area-inset-top));right:max(8px,env(safe-area-inset-right));z-index:2147483647;line-height:0";
  const canvas = document.createElement("canvas");
  canvas.width = 112;
  canvas.height = 15;
  canvas.style.cssText = "display:block;position:static;width:224px;max-width:80vw;height:auto;image-rendering:pixelated";
  canvas.setAttribute("aria-hidden", "true");
  badge.append(canvas);
  const ctx = canvas.getContext("2d");
  const reduced = matchMedia("(prefers-reduced-motion: reduce)");
  let state, timer;
  const cssColor = n => "#" + n.toString(16).padStart(6, "0");
  function draw() {
    ctx.clearRect(0, 0, canvas.width, canvas.height);
    ctx.font = "8px monospace";
    ctx.textBaseline = "top";
    paint(state, canvas.width, reduced.matches ? 0 : performance.now(), () => 5,
      (x, y, w, h, color) => {
        ctx.fillStyle = cssColor(color);
        ctx.fillRect(x, y, w, h);
      },
      (ch, x, y, color) => {
        ctx.fillStyle = cssColor(color);
        ctx.fillText(ch, x, y);
      });
  }
  return function show(phase, label = "", subject = "") {
    clearInterval(timer);
    if (!phase) {
      state = null;
      paint(null);
      badge.remove();
      return;
    }
    const startedAt = state?.startedAt || Date.now();
    state = { phase, startedAt: label ? 0 : startedAt, label, subject };
    const current = state;
    const title = "Version " + (label || deploySteps[phase - 1]) + (subject ? " " + subject : "");
    badge.setAttribute("aria-label", title + ". View commits");
    badge.title = title;
    if (!badge.isConnected) document.body.append(badge);
    draw();
    if (!reduced.matches && label !== "update ready") timer = setInterval(draw, 75);
    if (label) return;
    fetch("/api/version?rollout=1", { cache: "no-store", credentials: "omit" })
      .then(r => r.ok ? r.json() : null)
      .then(data => {
        if (!data || state !== current || data.phase !== phase) return;
        state.subject = data.upcoming || "";
        if (phase === 1 && Number.isFinite(data.phaseAge)) state.startedAt = Date.now() - data.phaseAge;
        const history = data.history?.filter(item => item.stages?.length === deploySteps.length) || [];
        if (history.length) {
          state.stageTypical = deploySteps.map((_, i) => history.reduce((n, item) => n + item.stages[i], 0) / history.length);
          state.typical = state.stageTypical.reduce((sum, ms) => sum + ms, 0);
        }
        draw();
      }).catch(() => {});
  };
}
