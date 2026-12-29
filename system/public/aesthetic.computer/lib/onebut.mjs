// onebut, 26.12.28
// What a one-button microgame shares: the button, the beat it plays on, and
// where a win or a loss goes. The beat is the network clock's 120 BPM, the
// same one `merry:tune` plays on, so a game's cues land in the tune. In a
// `merry:wins` run the result moves the run on; alone, the game plays its
// own tune and starts over. An announcer calls each game and its result, and
// a second voice ad-libs what to do as the words come up.

import { beatMs, cheer, hush, playTune } from "./merry-tune.mjs?v=bb119bcb7f27";
import { reels } from "./onebut-calls.mjs?v=11fc4a24a31a";
import { adlibs } from "./onebut-adlibs.mjs?v=db81e2d7fe35";
import { marching } from "./merry-order.mjs?v=0a5d4d877f12";
import { result } from "./games.mjs?v=910cc5a42406";

export const down = (e) => (e.is("touch") || e.is("keyboard:down:space")) && !e.repeat;
export const up = (e) => e.is("lift") || e.is("keyboard:up:space");

let stopTune; // The tune of a game played alone.
let last; // The round before this one: its voices stop as it is left.
const quiet = () => (last?.line?.kill?.(0.08), last?.shout?.kill?.(0.08));
// 🎙️ The ad-libs have two voices, to hear against each other. They take
// turns: a set about on the tour, a lap about in one set. `ringer:jeffrey`
// (or `:prutti`) asks for one.
const voices = Object.keys(adlibs), sets = Object.keys(adlibs[voices[0]]);

// One play of up to `beats` beats. Beat 0 is the first even beat after a
// breath, so a game opens on the tune's strong beat; before it, the count is
// negative. In a run the slot may leave fewer beats than the game asks for.
// `set` names the game's set: its tune when it plays alone and its reel of
// calls. `call` is what the announcer sings as the game opens, and then what
// to do (the reel's `<call>-how`). `hud` is the game's own colors for its
// name in the corner label.
export function round({ system, clock, sound, net, gpuFrame, store, authorize, handle, colon, hud: corner }, beats = 12, { set = "meadow", call, hud = ["yellow", "white"] } = {}) {
  // 🧊 The scenes are boxes and words: have them recorded and drawn by the GPU.
  if (gpuFrame) {
    gpuFrame.paints = true;
    gpuFrame.probe();
  }
  const run = system?.merry?.judged ? system.merry : null;
  const now = clock.time().getTime();
  const zero = Math.ceil((now + 300) / (2 * beatMs)) * 2 * beatMs;
  if (!system?.merry?.tune) stopTune ??= playTune(sound, () => clock.time().getTime(), set, net);
  const slotEnd = run && run.currentPieceStart + run.pipeline[run.currentIndex].duration * 1000;
  const beat = (now - zero) / beatMs;
  const reel = reels[set], r = {
    clock, sound, zero, beat, was: beat, dt: 0, set, run, gpu: gpuFrame,
    calls: reel?.calls, length: reel?.length, voice: null, call,
    how: call && reel?.calls[`${call}-how`] && !run?.cycleCount ? `${call}-how` : null, // 🎶 Sung after the call, on a run's first lap.
    hud, corner, step: null, // 🏷️ The corner label: the game's colors, and the beat they last marched on.
    name: call, who: { store, authorize, handle }, // The game on the roll, and whose record a result joins (lib/games.mjs).
    beats: run ? Math.max(4, Math.min(beats, Math.floor((slotEnd - zero) / beatMs) - 2)) : beats,
    level: run?.cycleCount || 0, // Each lap of a looping run asks for a little more.
    report: run?.report,
    tuned: !!run?.tune,
    alone: !run,
    result: null, // "win" | "lose"
    at: 0, // The beat the result came on.
  };
  const who = voices.find((voice) => colon?.includes(voice)) || voices[(Math.max(0, sets.indexOf(set)) + r.level) % voices.length];
  r.lib = adlibs[who]?.[set];
  r.adlib = (words) => adlib(r, words); // For `frame`, which knows the words (onebut-art).
  quiet();
  last = r;
  console.log(`🥁 round ${zero} of ${r.beats} beats`); // Beat 0 in clock ms, for anything that plays along.
  if (reel) net?.preload?.(reel.file).then((id) => (r.voice = id)).catch(() => {}); // A game still plays unannounced.
  if (r.lib) net?.preload?.(r.lib.file).then((id) => (r.ad = id)).catch(() => {});
  return r;
}

// The announcer says `key`, if this set's reel has it and has loaded. A
// result is said softer: the game's own sounds and the cheer ring with it.
// The take is sent a moment ahead to be heard at `said.at` on the clock, so
// the word on the screen lights each syllable as it sounds (`words`, in
// onebut-art), with nothing between the two but the speaker. `when` is a
// later tick of the clock to be heard at.
const ahead = 45; // ms: time for the take to reach the speaker's own clock.
export function say(r, key, volume = 0.72, when = 0) {
  const span = r.calls?.[key];
  if (!span || !r.voice) return false;
  const now = r.clock.time().getTime(), at = Math.max(now + ahead, when);
  r.line?.kill?.(0.08); // One line at a time: a result cuts in on what was being sung.
  r.line = r.sound?.play?.(r.voice, { from: span[0] / r.length, to: span[1] / r.length, volume, at: at + Date.now() - now });
  r.said = { key, at, sung: reels[r.set]?.sung?.[key], till: at + (span[1] - span[0]) * 1000 };
  hush(span[1] - span[0] + 0.1);
  console.log(`🥁 said ${key}`);
  return true;
}

// 🎙️ An ad-lib: the second voice calls out `words`, what the game has just
// put on the screen, from one side and then the other. The count-in is the
// announcer's: an ad-lib waits for beat 0 and for the announcer to finish its
// lines, and a new ad-lib fades out the one before it. Words the announcer
// has just sung are left to the announcer.
// False is "not yet": ask again with the next frame, if the words still stand.
const letters = (words = "") => words.toLowerCase().replace(/[^a-z]+/g, "");
export function adlib(r, words, volume = 0.55) {
  const span = r.lib?.lines[words];
  if (!span || r.result) return true; // Nothing to say.
  if (r.sang && letters(words).includes(r.sang)) return true; // Just sung.
  const now = r.clock.time().getTime();
  if (!r.ad || r.beat < 0 || (r.call && r.beat < 1.5) || r.how || now < (r.said?.till || 0) - 150 || now < (r.cried || 0) + 350) return false;
  r.shout?.kill?.(0.2);
  r.side = -(r.side || 0.3);
  r.shout = r.sound?.play?.(r.ad, { from: span[0] / r.lib.length, to: span[1] / r.lib.length, volume, pan: r.side, at: Date.now() + ahead });
  r.cried = now;
  console.log(`🎙️ ad-lib ${words}`);
  return true;
}

// The beat right now, for a press.
export const since = (r) => (r.clock.time().getTime() - r.zero) / beatMs;

// From `sim`: move the round's beat on. `dt` is the seconds that passed.
export function tick(r) {
  r.was = r.beat;
  r.beat = since(r);
  r.dt = Math.min(0.1, Math.max(0, (r.beat - r.was) * beatMs / 1000));
  if (r.call && r.beat < 1.5 && say(r, r.call)) r.call = null; // Called once, as the game opens.
  // 🎶 Then what to do, sung in on the half beat after the call ends. A game
  // that opened unannounced, or is already over, goes without.
  if (r.how && (r.result || (r.call && r.beat >= 1.5))) r.how = null;
  if (r.how && !r.call) {
    const half = beatMs / 2, on = r.zero + Math.ceil((r.said.till + 40 - r.zero) / half) * half;
    if (r.clock.time().getTime() >= on - ahead && say(r, r.how, 0.72, on)) {
      r.sang = letters(r.said.sung?.map(([syllable]) => syllable).join("")); // The ad-lib voice need not say it again.
      r.how = null;
    }
  }
  // 🏷️ The game's name in the corner label wears its colors, which march a
  // letter a beat. In a run the label is the run's timeline, and the name
  // is one slot of it (`merryHudLine`).
  const step = Math.floor(r.beat);
  if (step !== r.step && r.name) {
    r.step = step;
    if (r.run) r.run.hud = { index: r.run.currentIndex, colors: r.hud, beat: step };
    else r.corner?.label?.(marching(r.name, r.result ? [r.result === "win" ? "lime" : "red"] : r.hud, step), undefined, 0, r.name);
  }
  return r;
}

// True on the one `sim` in which beat `b` goes by.
export const crossed = (r, b) => r.was < b && r.beat >= b;

// Play `spec` on beat `b` to the sample: it is sent half a beat ahead.
export function cue(r, sound, b, spec) {
  if (!crossed(r, b - 0.5)) return;
  const wall = Date.now() - r.clock.time().getTime();
  sound?.synth?.({ ...spec, at: r.zero + b * beatMs + wall });
}

// A press that counts: one still landing from the game before is let go by.
export const press = (r, e) => down(e) && !r.result && since(r) > -0.3;

// `sung` false leaves the announcer's "yay" or "aww" out: the game has its
// own word for it. `hold` is how long in ms a run waits at the least before
// it moves on, for a game with more to say than that (1.4 beats, if not).
export function end(r, won, sound, { sung = true, hold } = {}) {
  if (r.result) return;
  r.result = won ? "win" : "lose";
  r.at = since(r);
  r.shout?.kill?.(0.08); // The result has the floor.
  r.step = null; // And the corner label shows it with the next tick.
  console.log(`🥁 ${r.result} on beat ${r.at.toFixed(2)}${r.gpu?.available ? ", drawn by the GPU" : ""}`);
  r.report?.(r.result, hold); // The run moves on in time.
  if (r.name) result(r.who, r.name, won).catch((err) => console.warn("🏁 result not kept:", err));
  if (!r.tuned) cheer(sound, won, r.set); // A tuned run sings the result itself.
  if (sung) say(r, won ? "yay" : "aww", 0.55);
}

// Beats since the result, or -1 while the game is still open.
export const after = (r) => (r.result ? r.beat - r.at : -1);

// Alone, the game starts over four beats after it ends.
export const again = (r) => r.alone && after(r) > 4;

export function leave() {
  stopTune?.();
  stopTune = null;
  quiet(); // No voice sings on into the prompt.
}
