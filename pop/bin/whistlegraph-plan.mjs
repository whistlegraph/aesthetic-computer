#!/usr/bin/env node
// whistlegraph-plan.mjs — what a voice sings, gesture by gesture, as JSON for whistlegraph-sing.py.
// Each syllable with its seconds and the gestures drawn in it: a turn of 30° or more inside a mark
// starts a new gesture (aesel/media/whistlegraph/format.mjs), so a bend is a new note mid-syllable.
//   node pop/bin/whistlegraph-plan.mjs score.whistlegraph [voice] > plan.json
import { readFileSync } from "node:fs";
import { readWhistlegraph, perform, bend } from "../../aesel/media/whistlegraph/format.mjs";
const [file, voice] = process.argv.slice(2);
const wg = readWhistlegraph(readFileSync(file));
const p = perform(wg, { voice: voice ?? 0 });
const syllables = p.syllables.map((s) => ({ text: s.text, from: s.from, to: s.to, mark: s.mark, gestures: [] }));
for (const stroke of p.strokes) for (const g of stroke.gestures) syllables[g.syllable].gestures.push({ kind: g.kind, from: g.from, to: g.to, note: g.note ?? null, rise: g.rise ?? 0 });
// Where the score writes no notes, the melody follows the pen: a running note (A4 to begin, A3 sung) carried from
// syllable to syllable, stepped along the major pentatonic at each turn, up when the pen heads up the page.
let running = 69;
for (const s of syllables) {
  s.gestures.sort((a, b) => a.from - b.from);
  for (const g of s.gestures) {
    g.written = g.note !== null;
    if (g.written) running = g.note; else running = g.note = Math.max(36, Math.min(84, g.kind === "start" ? running : bend(running, g.rise)));
  }
}
console.log(JSON.stringify({ voice: p.id, lang: p.lang, syllables }, null, 1));
