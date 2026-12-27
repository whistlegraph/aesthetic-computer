// Flower Eater, 26.08.26
// One button, one minute. Eat flowers and paint the sky.
// flower-eater [YYYY-MM-DD | last] — see flower-eater/README.md.

import { game, pixels } from "../lib/flower-eater/game.mjs";
import {
  address,
  dateOf,
  decode,
  finished,
  validDay,
  validDemo,
} from "../lib/flower-eater/meadow.mjs";
import { cue } from "../lib/flower-eater/voice.mjs";

const last = "flower-eater:last";
const reel = "aesthetic.computer/lib/flower-eater/radio.mp3";
let walk, sample, audio, walkOptions;
let half = 0;
const playing = new Set();
const held = new Set();

function meta() {
  return { desc: "One button, one minute. Eat flowers, sing and draw in the sky." };
}

function quiet() {
  for (const voice of playing) if (!voice.killed) voice.kill(0.03);
  playing.clear();
}

function sing(event, index) {
  const { from, to, volume } = cue(event.miss ? -1 : index);
  if (!sample || !audio?.play) {
    audio?.synth?.({
      type: "noise-white",
      tone: event.miss ? 270 : 2400,
      duration: 0.065,
      volume: 0.24,
    });
    return;
  }
  for (const voice of playing) if (voice.killed) playing.delete(voice);
  const voice = audio.play(sample, { from, to, volume });
  if (voice) playing.add(voice);
}

function boot({ clock, net, params = [], store, send, download, hud }) {
  leave();
  clock?.resync?.();
  const [arg, rhythm] = params;
  if (arg) hud?.label("flower-eater", [255, 245, 220, 255]);
  const day = validDay(arg) ? arg : dateOf(clock?.time?.() ?? new Date());
  const options = {
    day,
    labelPad: 20,
    onSound: sing,
    onQuiet: quiet,
    onEnd(demo) {
      store[last] = demo;
      store.persist(last);
    },
    onSave(canvas, day) {
      const { width, height } = canvas;
      download(
        "flower-eater-" + day + ".png",
        { width, height, pixels: pixels(canvas) },
        { scale: 1, cropToScreen: false },
      );
    },
    onLink(demo) {
      send({ type: "copy", content: "https://aesthetic.computer/" + address(demo) });
    },
  };
  const demo = decode(arg, rhythm);
  const first = (walk = game({ ...options, demo }));
  if (arg === "last") {
    // Never interrupt a player who began while local storage was opening.
    const resume = (saved) => {
      if (walk !== first || first.state.started) return;
      if (validDemo(saved)) walk = game({ ...options, demo: saved });
      else first.show("No walk yet");
    };
    if (store[last]) resume(store[last]);
    else store.retrieve(last).then(resume, () => resume());
  } else if ((rhythm && !demo) || (arg && !validDay(arg))) first.show("Bad address");

  walkOptions = options;
  net
    .preload(reel)
    .then((id) => {
      if (walk && walkOptions === options) sample = id;
    })
    .catch(() => {
      /* A dry crunch still works if sound files are unavailable. */
    });
}

function leave() {
  quiet();
  held.clear();
  half = 0;
  walk = sample = audio = walkOptions = undefined;
}

function sim({ sound }) {
  audio = sound;
  // AC's lib/loop.mjs runs at 120 Hz. The cartridge and replays use 60 Hz.
  half ^= 1;
  if (!half) walk?.step();
}

function act({ event: e, screen, sound }) {
  if (!walk) return;
  audio = sound;
  if (e.is("clipboard:copy:copied")) walk.show("Copied");
  if (e.is("clipboard:copy:failed")) walk.show("Retry");
  if (e.is("touch")) {
    walk.press("Eat", e.x / screen.width, e.y / screen.height);
    return;
  }
  const pad = /^gamepad:\d+:button:([0-3]|7):push$/.exec(e.name);
  if (pad) {
    walk.press(finished(walk.state) && pad[1] === "2" ? "Replay" : "Eat");
    return;
  }
  // AC reserves Enter for returning to the prompt.
  for (const key of ["space", "r", "s", "l"]) {
    if (e.is("keyboard:up:" + key)) held.delete(key);
    if (!e.is("keyboard:down:" + key) || e.repeat || held.has(key)) continue;
    held.add(key);
    walk.press({ r: "Replay", s: "Save", l: "Link" }[key] ?? "Eat");
  }
}

function paint({ screen }) {
  if (walk) screen.pixels.set(pixels(walk.render(screen.width, screen.height)));
}

export { meta, boot, sim, act, paint, leave };
