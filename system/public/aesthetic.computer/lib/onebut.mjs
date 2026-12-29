// onebut, 26.12.28
// What a one-button microgame shares: the button, the beat it plays on, and
// where a win or a loss goes. The beat is the network clock's 120 BPM, the
// same one `merry:tune` plays on, so a game's cues land in the tune. In a
// `merry:wins` run the result moves the run on; alone, the game plays its
// own tune and starts over. An announcer calls each game and its result.

import { beatMs, cheer, hush, playTune } from "./merry-tune.mjs?v=84a3854957a8";
import { reels } from "./onebut-calls.mjs?v=ba1f5ff54f37";
import { result } from "./games.mjs?v=c059ec1ad4c7";

export const down = (e) => (e.is("touch") || e.is("keyboard:down:space")) && !e.repeat;
export const up = (e) => e.is("lift") || e.is("keyboard:up:space");

let stopTune; // The tune of a game played alone.

// One play of up to `beats` beats. Beat 0 is the first even beat after a
// breath, so a game opens on the tune's strong beat; before it, the count is
// negative. In a run the slot may leave fewer beats than the game asks for.
// `set` names the game's set: its tune when it plays alone and its reel of
// calls. `call` is what the announcer says as the game opens.
export function round({ system, clock, sound, net, gpuFrame, store, authorize, handle }, beats = 12, { set = "meadow", call } = {}) {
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
    name: call, who: { store, authorize, handle }, // The game on the roll, and whose record a result joins (lib/games.mjs).
    beats: run ? Math.max(4, Math.min(beats, Math.floor((slotEnd - zero) / beatMs) - 2)) : beats,
    level: run?.cycleCount || 0, // Each lap of a looping run asks for a little more.
    report: run?.report,
    tuned: !!run?.tune,
    alone: !run,
    result: null, // "win" | "lose"
    at: 0, // The beat the result came on.
  };
  console.log(`🥁 round ${zero} of ${r.beats} beats`); // Beat 0 in clock ms, for anything that plays along.
  if (reel) net?.preload?.(reel.file).then((id) => (r.voice = id)).catch(() => {}); // A game still plays unannounced.
  return r;
}

// The announcer says `key`, if this set's reel has it and has loaded. A
// result is said softer: the game's own sounds and the cheer ring with it.
// The take is sent a moment ahead to be heard at `said.at` on the clock, so
// the word on the screen lights each syllable as it sounds (`words`, in
// onebut-art), with nothing between the two but the speaker.
const ahead = 45; // ms: time for the take to reach the speaker's own clock.
export function say(r, key, volume = 0.72) {
  const span = r.calls?.[key];
  if (!span || !r.voice) return false;
  const now = r.clock.time().getTime(), at = now + ahead;
  r.sound?.play?.(r.voice, { from: span[0] / r.length, to: span[1] / r.length, volume, at: at + Date.now() - now });
  r.said = { key, at, sung: reels[r.set]?.sung?.[key], till: at + (span[1] - span[0]) * 1000 };
  hush(span[1] - span[0] + 0.1);
  console.log(`🥁 said ${key}`);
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

export function end(r, won, sound) {
  if (r.result) return;
  r.result = won ? "win" : "lose";
  r.at = since(r);
  console.log(`🥁 ${r.result} on beat ${r.at.toFixed(2)}${r.gpu?.available ? ", drawn by the GPU" : ""}`);
  r.report?.(r.result); // The run moves on in time.
  if (r.name) result(r.who, r.name, won).catch((err) => console.warn("🏁 result not kept:", err));
  if (!r.tuned) cheer(sound, won, r.set); // A tuned run sings the result itself.
  say(r, won ? "yay" : "aww", 0.55);
}

// Beats since the result, or -1 while the game is still open.
export const after = (r) => (r.result ? r.beat - r.at : -1);

// Alone, the game starts over four beats after it ends.
export const again = (r) => r.alone && after(r) > 4;

export function leave() {
  stopTune?.();
  stopTune = null;
}
