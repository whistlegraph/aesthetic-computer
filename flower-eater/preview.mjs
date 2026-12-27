// Local, network-free player. build.mjs inlines this module, its imports
// and the same sample reel the cabinet plays.
import { game } from "../system/public/aesthetic.computer/lib/flower-eater/game.mjs";
import { cue } from "../system/public/aesthetic.computer/lib/flower-eater/voice.mjs";
import {
  address,
  decode,
  finished,
  hz,
  validDay,
} from "../system/public/aesthetic.computer/lib/flower-eater/meadow.mjs";

const screen = document.querySelector("canvas");
const display = screen.getContext("2d");
const output = document.querySelector("output");
const [slug, day, rhythm] = (
  location.hash.slice(1) ||
  document.documentElement.dataset.walk ||
  ""
).split("~");
const demo = slug === "flower-eater" && decode(day, rhythm);
let audio,
  buffer,
  generation = 0;
const active = new Set();
const makeCanvas = (w, h) =>
  Object.assign(document.createElement("canvas"), { width: w, height: h });

function listen() {
  if (!window.AudioContext) return;
  if (!audio) {
    audio = new AudioContext();
    const bytes = Uint8Array.from(atob(document.getElementById("reel").textContent), (c) =>
      c.charCodeAt(0),
    );
    buffer = audio.decodeAudioData(bytes.buffer).catch(() => null);
  }
  if (audio.state === "suspended") audio.resume().catch(() => {});
}
function quiet() {
  generation++;
  for (const source of active) source.stop();
  active.clear();
}
async function sing(event, index) {
  const id = generation;
  const decoded = await buffer;
  if (!decoded || id !== generation) return;
  const { offset, duration, volume } = cue(event.miss ? -1 : index);
  const source = audio.createBufferSource(),
    gain = audio.createGain();
  source.buffer = decoded;
  gain.gain.value = volume;
  source.connect(gain).connect(audio.destination);
  active.add(source);
  source.onended = () => {
    active.delete(source);
    source.disconnect();
    gain.disconnect();
  };
  source.start(audio.currentTime, offset, duration);
}
function save(canvas, day) {
  canvas.toBlob((blob) => {
    if (!blob) return;
    const a = document.createElement("a");
    a.href = URL.createObjectURL(blob);
    a.download = "flower-eater-" + day + ".png";
    a.click();
    setTimeout(() => URL.revokeObjectURL(a.href), 30000);
  });
}

const walk = game({
  makeCanvas,
  demo,
  day: validDay(day) ? day : undefined,
  onSound: sing,
  onQuiet: quiet,
  onSave: save,
  onEnd(run) {
    // Reloading the same file can play the performance you just made.
    try {
      history.replaceState(null, "", "#" + address(run));
    } catch {
      // Some local file viewers disable history. Replay stays available.
    }
  },
});

function press(...args) {
  try {
    listen();
  } catch {
    // Some web views refuse an audio context. Keep the walk playable.
  }
  walk.press(...args);
}
screen.addEventListener("pointerdown", (e) => {
  if (!e.isPrimary || e.button !== 0) return;
  e.preventDefault();
  press("Eat", e.clientX / innerWidth, e.clientY / innerHeight);
});
addEventListener("keydown", (e) => {
  if (e.altKey || e.ctrlKey || e.metaKey) return;
  const action = { Space: "Eat", Enter: "Eat", KeyR: "Replay", KeyS: "Save" }[e.code];
  if (!action) return;
  e.preventDefault();
  if (!e.repeat) press(action);
});
function resize() {
  const scale = Math.min(devicePixelRatio, 1440 / innerWidth, 1200 / innerHeight);
  screen.width = Math.max(1, Math.round(innerWidth * scale));
  screen.height = Math.max(1, Math.round(innerHeight * scale));
  paint();
}
let previous = 0,
  owed = 0,
  padDown = false,
  spoken = "";
function paint() {
  display.drawImage(walk.render(screen.width, screen.height), 0, 0);
  const status = finished(walk.state)
    ? "Space to play again. R to replay. S to save the picture."
    : walk.state.replay
      ? "Tap to skip to the picture."
      : walk.state.started
        ? "Tap or press Space when she reaches a flower."
        : demo
          ? "Tap or press Space to replay."
          : "Tap or press Space to eat.";
  if (status !== spoken) output.textContent = spoken = status;
}
function frame(now) {
  let buttons;
  try {
    buttons = navigator.getGamepads?.()[0]?.buttons;
  } catch {
    /* A restricted gamepad API must not stop touch or keyboard play. */
  }
  const pressed = [0, 1, 2, 3, 7].some((i) => buttons?.[i]?.pressed);
  if (pressed && !padDown) press(finished(walk.state) && buttons[2].pressed ? "Replay" : "Eat");
  padDown = pressed;
  if (!previous) previous = now;
  owed += (Math.min(100, now - previous) * hz) / 1000;
  previous = now;
  if (owed >= 1) {
    while (owed >= 1) {
      walk.step();
      owed--;
    }
    paint();
  }
  requestAnimationFrame(frame);
}
addEventListener("resize", resize);
document.addEventListener("visibilitychange", () => {
  previous = 0;
  if (document.hidden) quiet();
});
resize();
requestAnimationFrame(frame);
