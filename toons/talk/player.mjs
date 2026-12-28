import { lines, paint, stage, start, url, call } from "./cut.mjs";
import { fps, frames } from "./score.mjs";

const screen = document.querySelector("canvas");
const play = document.getElementById("movie");
const cc = document.getElementById("cc");
const caption = document.getElementById("caption");
const ctx = screen.getContext("2d", { alpha: false });
const roll = new Audio(url);
const view = stage();
let show, animation, autoPaused = false, captions = false, timer;
const action = "Tap to call a pup. Space pauses. C toggles captions.";

function controls() {
  clearTimeout(timer);
  cc.classList.remove("hidden");
  if (show && !roll.paused) timer = setTimeout(() => cc.classList.add("hidden"), 1650);
}

function subtitle() {
  const line = show && captions && lines.find(({ start, end }) => start <= show.frame && show.frame < end);
  const text = line?.text || "";
  if (caption.textContent !== text) caption.textContent = text;
}

function resize() {
  const ratio = Math.min(devicePixelRatio || 1, 2200 / Math.max(innerWidth, innerHeight));
  screen.width = Math.max(1, Math.round(innerWidth * ratio));
  screen.height = Math.max(1, Math.round(innerHeight * ratio));
  paint(view, ctx, show);
}

function tick() {
  if (!show || roll.paused) return;
  const f = Math.min(frames - 1, Math.floor(roll.currentTime * fps));
  if (f !== show.frame) {
    show.frame = f;
    paint(view, ctx, show);
    subtitle();
  }
  animation = requestAnimationFrame(tick);
}

function stop() {
  cancelAnimationFrame(animation);
  show = null;
  subtitle();
  play.ariaLabel = "Replay Fetch!";
  paint(view, ctx, show);
  controls();
}

function begin(restart = false) {
  cancelAnimationFrame(animation);
  if (restart || !show) {
    show = start();
    roll.currentTime = 0;
    subtitle();
  }
  play.ariaLabel = action;
  roll.play().then(() => {
    cancelAnimationFrame(animation);
    tick();
    controls();
  }).catch(error => {
    if (error.name !== "AbortError") stop();
  });
  paint(view, ctx, show);
}

function pause() {
  if (!show || roll.paused) return begin();
  roll.pause();
  cancelAnimationFrame(animation);
  play.ariaLabel = "Resume Fetch!";
  controls();
}

play.addEventListener("click", event => {
  if (!show || show.frame >= 933) return begin(true);
  if (roll.paused) return begin();
  call(show, event.detail ? event.clientX / innerWidth : .5, event.detail ? event.clientY / innerHeight : .5);
  paint(view, ctx, show);
});
cc.addEventListener("click", () => {
  captions = !captions;
  cc.setAttribute("aria-pressed", String(captions));
  subtitle();
  controls();
});
window.addEventListener("keydown", event => {
  if (event.ctrlKey || event.metaKey || event.altKey || event.repeat) return;
  if (event.code === "Space") {
    event.preventDefault();
    pause();
  } else if (event.code === "KeyR") begin(true);
  else if (event.code === "KeyC") cc.click();
  else if (event.code === "Enter" && event.target === document.body) play.click();
});
document.addEventListener("visibilitychange", () => {
  if (document.hidden) {
    autoPaused = !!show && !roll.paused;
    if (autoPaused) pause();
  } else if (autoPaused && show && roll.paused) {
    autoPaused = false;
    begin();
  }
});
window.addEventListener("pointermove", controls);
window.addEventListener("resize", resize);
roll.addEventListener("ended", stop);
resize();
