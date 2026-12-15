// Reduce the original Rax edit to its opening. Test the new arranging function
// on those same four bars, stopping before synthesis, feel, placement or mix.
import { readFileSync } from "node:fs";
import { createHash } from "node:crypto";
import assert from "node:assert/strict";
const read = filename => readFileSync(new URL("../../pop/gundrum/" + filename, import.meta.url), "utf8");
const hash = data => createHash("sha256").update(data).digest("hex");
// The saved comparison has enough data to repeat the opening without a mix,
// the private event report or the rest of the band.
const replay = process.argv.includes("--replay");
const original = replay ? null : read("out/gunrunmicro-edit-rax.json");
const saved = replay && JSON.parse(readFileSync(new URL("opening.json", import.meta.url), "utf8"));
function fromSnapshot({ bpm, stepsPerBar, sections, first, cues }) {
  const movements = sections.map(([title, bars]) => ({ title, bars }));
  const mvt = movements[0].title;
  const bell = first.low.filter(([step]) => step < stepsPerBar).map(([step]) => step);
  const notes = (kind, rows) => rows.map(([step, midi]) =>
    ({ mvt, voice: "bell", kind, step, midi, vel: 1 }));
  const events = [
    ...notes("agogo", first.low), ...notes("chime", first.chimes),
    ...cues.map(({ name, ...cue }, i) =>
      ({ ...cue, gun: "sung-" + name, mvt: i ? null : mvt, voice: "orn" })),
  ];
  return { bpm, bell, events, movements };
}
const { bpm, bell, events, movements } = replay ? fromSnapshot(saved) : JSON.parse(original);
const source = read("bin/gunrunmicro.mjs");
const hookText = source.match(/const HOOK = (\[[\s\S]*?\n\]);/)[1];
const HOOK = JSON.parse(hookText.replace(/\/\/[^\n]*/g, "").replace(/,(\s*\])/g, "$1"));
const cues = events.filter(e => e.gun?.startsWith("sung-"))
  .map(({ gun, step, grid, time, semis }) => ({ name: gun.slice(5), step, grid, time, semis }));
assert.equal(cues[0].name, "hello");
assert.equal(cues[0].step, 3);
assert.equal(cues.at(-1).name, "goodbye");
assert.equal(cues.at(-1).semis, 2);
const input = events.filter(e => e.mvt === movements[0].title);
let arrangement;
const BAR = 12;
let cursor = 0;
// The function also writes other movements. They only need names and start
// positions here. The comparison reads back the opening alone.
const sections = movements.map(({ title, bars }) => {
  const section = { title, start: cursor, entries: [] };
  cursor += BAR * bars;
  return section;
});
// The public replay computes the opening from the original bell, cue and
// published hook. The revised rows below are used only as a test oracle.
if (replay && !process.argv.includes("--studio")) {
  assert.equal(hash(hookText), saved.sha256.hook, "The source hook has changed");
  assert.equal(saved.stepsPerBar, BAR);
  const strokes = [[5, 11], [5, 11], [0, 4, 7, 11], bell];
  arrangement = input.filter(e => e.gun === "sung-hello" ||
    (e.kind === "agogo" && strokes[Math.floor(e.step / BAR)].includes(e.step % BAR)));
  // Each fragment rises an octave. Leave room for the voice in bars 1–2.
  for (const [bar, count] of [2, 3, 5, 8].entries()) {
    const phrase = HOOK[bar === 2 ? 2 : 0].slice(0, count);
    for (const [offset, note] of phrase) arrangement.push({
      mvt: sections[0].title, kind: "chime", midi: note + 12,
      step: bar * BAR + [8, 3, 0, 0][bar] + offset,
    });
  }
} else {
  const { arrangeRax } = await import("../../pop/gundrum/bin/gunrunmicro-rax.mjs");
  arrangement = structuredClone(input);
  arrangeRax({ events: arrangement, movements: sections, HOOK, BAR, BELL_STROKES: bell,
    STEP: 60 / bpm / 3, STOPS: [], can: null });
}
const part = list => {
  const bar = list.filter(e => e.mvt === sections[0].title).sort((a,b) => a.step - b.step);
  const pairs = kind => bar.filter(e => e.kind === kind).map(e => [e.step, e.midi]);
  const chimes = pairs("chime");
  return {
    helloStep: bar.find(e => e.gun === "sung-hello").step,
    low: pairs("agogo"), chimes,
    counts: [0,1,2,3].map(n => chimes.filter(([step]) => Math.floor(step / BAR) === n).length),
  };
};
const first = part(input), revised = part(arrangement);
assert.deepEqual(first.low.filter(([t]) => t < BAR).map(([t]) => t), bell);
assert.equal(revised.helloStep, first.helloStep);
assert.deepEqual(first.counts, [8,8,8,5]);
assert.deepEqual(revised.counts, [2,3,5,8]);
if (replay) {
  assert.deepEqual(first, saved.first);
  assert.deepEqual(revised, saved.revised);
}
// An optional independently printed score can check the reduction. Read only
// the opening pitches, grid steps and tempo. Keep the full report local.
const verify = process.argv.indexOf("--verify-rewrite");
if (verify !== -1) {
  const raw = readFileSync(process.argv[verify + 1]);
  const report = JSON.parse(raw);
  assert.equal(report.bpm, bpm);
  assert.deepEqual(part(report.events), revised);
  console.error("Opening matches the rendered score (SHA-256 " + hash(raw) + ").");
}
console.log(JSON.stringify({
  bpm, divisionsPerBeat: 3, stepsPerBar: BAR,
  sections: movements.map(({ title, bars }) => [title, bars]), first, revised, cues,
  sha256: { original: replay ? saved.sha256.original : hash(original), hook: hash(hookText), arranger: replay && !process.argv.includes("--studio") ? saved.sha256.arranger : hash(read("bin/gunrunmicro-rax.mjs")) },
}, null, 2).replace(/\[\s+(\d+),\s+(\d+)\s+\]/g, "[$1, $2]"));
