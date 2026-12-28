// onebut, 26.12.28
// What a one-button microgame shares: the button, the clock it runs against,
// and where a win or a loss goes. In a `merry:wins` run the result moves the
// run on; alone, the game shows it and a press plays again.

const beat = 650; // ms a result stays up before anything follows it.

export const down = (e) => (e.is("touch") || e.is("keyboard:down:space")) && !e.repeat;
export const up = (e) => e.is("lift") || e.is("keyboard:up:space");

// A press that counts in this round: one still landing from the game before
// (the last pump of a balloon) is let go by.
export const press = (r, e) => down(e) && performance.now() - r.began > 350;

// One play. `seconds` is its length alone; in a run the slot sets it, less
// the beat the result needs before the slot is over.
export function round(system, seconds = 6) {
  const run = system?.merry?.judged ? system.merry : null;
  const slot = run?.pipeline[run.currentIndex]?.duration;
  return {
    began: performance.now(),
    length: run ? Math.max(2, slot - 1) : seconds,
    level: run?.cycleCount || 0, // Each lap of a looping run asks for more.
    report: run?.report,
    alone: !run,
    result: null, // "win" | "lose"
    at: 0,
    tick: performance.now(),
  };
}

// Seconds played (the clock stops at the result), and the share of it left.
export const played = (r) => ((r.result ? r.at : performance.now()) - r.began) / 1000;
export const left = (r) => Math.max(0, 1 - played(r) / r.length);

// Seconds since the last call, for a `sim` that moves by real time.
export function step(r) {
  const now = performance.now(), dt = Math.min(0.1, (now - r.tick) / 1000);
  r.tick = now;
  return dt;
}

export function end(r, won, sound) {
  if (r.result) return;
  r.result = won ? "win" : "lose";
  r.at = performance.now();
  (won ? [523.25, 783.99] : [311.13, 207.65]).forEach((tone, i) => setTimeout(() =>
    sound?.synth?.({ type: won ? "triangle" : "sawtooth", tone, duration: 0.14, attack: 0.01, decay: 0.6, volume: 0.3 }), i * 90));
}

// From `sim`: a run hears the result once it has had its beat.
export function settle(r) {
  if (!r.report || !r.result || performance.now() - r.at < beat) return;
  r.report(r.result);
  r.report = null;
}

// Alone, the game is over and a press may start it again.
export const over = (r) => r.alone && !!r.result && performance.now() - r.at > beat;

// Over the game's own picture: the clock along the bottom, the word that
// says what to do, then the result.
export function frame({ ink, screen }, r, word) {
  const { width: w, height: h } = screen, share = left(r);
  ink(0, 0, 0, 90).box(0, h - 4, w, 4);
  ink(share > 0.3 ? [255, 255, 255] : [255, 90, 70]).box(0, h - 4, Math.round(w * share), 4);
  if (!r.result) return ink(255, 255, 255, 230).write(word, { center: "x", y: h - 20 });
  const won = r.result === "win";
  ink(won ? [60, 220, 120, 70] : [230, 60, 60, 70]).box(0, 0, w, h);
  ink(won ? [200, 255, 215] : [255, 205, 195]).write(won ? "yes" : "no", { center: "xy", size: 2 });
  if (over(r)) ink(255, 255, 255, 160).write("press to play again", { center: "x", y: h - 20 });
}
