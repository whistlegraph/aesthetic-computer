// onebut, 26.12.28
// What a one-button microgame shares: the button, the beat it plays on, and
// where a win or a loss goes. The beat is the network clock's 120 BPM, the
// same one `merry:tune` plays on, so a game's cues land in the tune. In a
// `merry:wins` run the result moves the run on; alone, the game plays its
// own tune and starts over.

import { beatMs, cheer, playTune } from "./merry-tune.mjs?v=4298036f55fc";

export const down = (e) => (e.is("touch") || e.is("keyboard:down:space")) && !e.repeat;
export const up = (e) => e.is("lift") || e.is("keyboard:up:space");

let stopTune; // The tune of a game played alone.

// One play of up to `beats` beats. Beat 0 is the first even beat after a
// breath, so a game opens on the tune's strong beat; before it, the count is
// negative. In a run the slot may leave fewer beats than the game asks for.
export function round({ system, clock, sound }, beats = 12) {
  const run = system?.merry?.judged ? system.merry : null;
  const now = clock.time().getTime();
  const zero = Math.ceil((now + 300) / (2 * beatMs)) * 2 * beatMs;
  if (!system?.merry?.tune) stopTune ??= playTune(sound, () => clock.time().getTime());
  const slotEnd = run && run.currentPieceStart + run.pipeline[run.currentIndex].duration * 1000;
  const beat = (now - zero) / beatMs;
  return {
    clock, zero, beat, was: beat, dt: 0,
    beats: run ? Math.max(4, Math.min(beats, Math.floor((slotEnd - zero) / beatMs) - 2)) : beats,
    level: run?.cycleCount || 0, // Each lap of a looping run asks for a little more.
    report: run?.report,
    tuned: !!run?.tune,
    alone: !run,
    result: null, // "win" | "lose"
    at: 0, // The beat the result came on.
  };
}

// The beat right now, for a press.
export const since = (r) => (r.clock.time().getTime() - r.zero) / beatMs;

// From `sim`: move the round's beat on. `dt` is the seconds that passed.
export function tick(r) {
  r.was = r.beat;
  r.beat = since(r);
  r.dt = Math.min(0.1, Math.max(0, (r.beat - r.was) * beatMs / 1000));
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
  r.report?.(r.result); // The run moves on in time.
  if (!r.tuned) cheer(sound, won); // A tuned run sings the result itself.
}

// Beats since the result, or -1 while the game is still open.
export const after = (r) => (r.result ? r.beat - r.at : -1);

// Alone, the game starts over four beats after it ends.
export const again = (r) => r.alone && after(r) > 4;

export function leave() {
  stopTune?.();
  stopTune = null;
}
