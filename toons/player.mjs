import { draw, fps, frames, callPup, newShow } from "../system/public/aesthetic.computer/disks/toons.mjs";
import { soundtrack, rate } from "./sound.mjs";

const screen = document.querySelector("canvas");
const button = document.querySelector("button");
const ctx = screen.getContext("2d");
let audio, track, source, show, origin, paused = false, autoPaused = false, animation;
const now = () => audio ? audio.currentTime : performance.now() / 1000;

function paint() {
  if (!show) draw(ctx, 18, 0, true);
  else draw(ctx, show.frame, show.guests, false, show.tap);
}

function resize() {
  const factor = Math.min(devicePixelRatio || 1, 2400 / Math.max(innerWidth, innerHeight));
  screen.width = Math.max(1, Math.round(innerWidth * factor));
  screen.height = Math.max(1, Math.round(innerHeight * factor));
  paint();
}

function tick() {
  const f = Math.floor((now() - origin) * fps);
  if (f >= frames) {
    show = null;
    source = null;
    button.ariaLabel = "Replay Fetch!";
    paint();
    return;
  }
  if (f !== show.frame) {
    show.frame = f;
    paint();
  }
  animation = requestAnimationFrame(tick);
}

function play() {
  const Context = window.AudioContext || window.webkitAudioContext;
  if (!audio && Context) {
    try { audio = new Context(); }
    catch { /* A browser with audio disabled can still run the silent film. */ }
  }
  if (audio && !track) {
    const [left, right] = soundtrack();
    track = audio.createBuffer(2, left.length, rate);
    track.copyToChannel(left, 0);
    track.copyToChannel(right, 1);
  }
  cancelAnimationFrame(animation);
  source?.stop();
  if (audio) {
    audio.resume();
    source = audio.createBufferSource();
    source.buffer = track;
    source.connect(audio.destination);
    source.start();
  }
  paused = false;
  show = newShow();
  origin = now();
  button.ariaLabel = "Call another pup. Space pauses playback.";
  paint();
  animation = requestAnimationFrame(tick);
}

function pause() {
  if (!show) return play();
  paused = !paused;
  if (paused) {
    audio?.suspend();
    cancelAnimationFrame(animation);
    button.ariaLabel = "Resume Fetch!";
  } else {
    audio?.resume();
    if (!audio) origin = now() - show.frame / fps;
    button.ariaLabel = "Call another pup. Space pauses playback.";
    animation = requestAnimationFrame(tick);
  }
}

button.addEventListener("click", e => {
  if (paused) return pause();
  if (!show || show.frame >= 375) return play();
  callPup(show, e.detail ? e.clientX / innerWidth : 0.5, e.detail ? e.clientY / innerHeight : 0.5);
  if (audio) {
    const chirp = audio.createBufferSource();
    chirp.buffer = track;
    chirp.connect(audio.destination);
    chirp.start(0, 26 / fps, 0.1);
  }
  paint();
});

window.addEventListener("keydown", e => {
  if (e.code === "Space") {
    e.preventDefault();
    if (!e.repeat) pause();
  } else if (e.code === "KeyR" && !e.repeat && !e.metaKey && !e.ctrlKey) play();
  else if (e.code === "Enter" && !e.repeat && document.activeElement !== button) button.click();
});
document.addEventListener("visibilitychange", () => {
  if (document.hidden) {
    autoPaused = Boolean(show && !paused);
    if (autoPaused) pause();
  } else if (autoPaused && paused) pause();
});
window.addEventListener("resize", resize);
resize();
