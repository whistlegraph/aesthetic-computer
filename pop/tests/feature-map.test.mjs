import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { readFileSync } from "node:fs";
import { test } from "node:test";
import { fileURLToPath } from "node:url";

const at = name => new URL("../" + name, import.meta.url);
const json = name => JSON.parse(readFileSync(at(name), "utf8"));
// Build in memory so tests never overwrite an open listening map.
const html = execFileSync(process.execPath, [fileURLToPath(at("bin/feature-map.mjs")), "--stdout"], {
  encoding: "utf8", maxBuffer: 32 * 1024 * 1024,
});
const data = JSON.parse(html.match(/<script type="application\/json" id="data">(.+?)<\/script>/s)[1]);
const wav = id => Buffer.from(data.clips[id].audio, "base64");

test("each diagram point opens a path and every listed track has a studio home", () => {
  const ids = new Set(data.traces.map(t => t.id));
  assert.deepEqual(new Set(Array.from(html.matchAll(/<g data-sound="([^"]+)"/g), m => m[1])), ids);
  assert.deepEqual(new Set(Array.from(html.matchAll(/<g [^>]*data-route="([^"]+)"/g), m => m[1])), ids);
  const homes = Object.values(data.groups).flat().map(item => item.id);
  assert.equal(new Set(homes).size, data.size);
  const source = json("../system/public/pop.aesthetic.computer/releases/catalog.json");
  assert.deepEqual(data.catalogue.map(t => t.slug), source.tracks.map(t => t.slug));
  for (const t of data.catalogue) assert(homes.includes(t.folder), t.slug);
  assert.doesNotMatch(html, /(?:file:\/\/|\/Users\/|\/home\/|pop-library\.json|juke-remote\.json)/);
  assert.match(html, /href="(?:\.\.\/\.\.\/\.\.\/papers\/arxiv-ac-sound\/ac-sound|https:\/\/papers\.aesthetic\.computer\/ac-sound-26-arxiv)\.pdf"/);
  assert.doesNotMatch(html, /<(?:script|link|img|audio|source)\b[^>]*(?:src|href)="https?:/i);
});

test("all previews are reachable, nonempty PCM WAVs at the comparison rate", () => {
  const controls = data.traces.flatMap(t => t.clips ?? []).concat(data.voices, data.fx);
  assert.deepEqual(new Set(controls), new Set(Object.keys(data.clips)));
  for (const id of new Set(controls)) {
    const b = wav(id);
    assert.equal(b.toString("ascii", 0, 4), "RIFF", id);
    assert.equal(b.toString("ascii", 8, 16), "WAVEfmt ", id);
    assert.equal(b.readUInt32LE(4), b.length - 8, id);
    assert.equal(b.readUInt32LE(40), b.length - 44, id);
    const channels = ["Left to right","Stereo mix"].includes(id) ? 2 : 1;
    assert.deepEqual([20, 22, 34].map(i => b.readUInt16LE(i)), [1, channels, 16], id);
    assert.equal(b.readUInt16LE(32), channels * 2);
    assert.equal(b.readUInt32LE(28), 48000 * channels * 2);
    assert.equal(b.readUInt32LE(24), 48000, id);
    assert(b.subarray(44).some(v => v), id);
    assert.equal(b.readInt16LE(b.length - 2), 0, id);
  }
});

test("the stripe changes only three samples per row and skips all padding", () => {
  const { wrist: { pixels } } = json("../papers/arxiv-ac-sound/measurements.json");
  const raw = wav("Sung"), normal = wav("RGB return"), stripe = wav("Stripe");
  assert.equal(raw.length, 44 + 2 * pixels.withLength);
  assert.equal(normal.length, raw.length);
  assert.equal(stripe.length, raw.length);
  const changed = [];
  for (let i = 44; i < normal.length; i += 2)
    if (normal.readInt16LE(i) !== stripe.readInt16LE(i)) changed.push((i - 44) / 2);
  const expected = Array.from({ length: pixels.height }, (_, row) =>
    [0,1,2].map(c => 3 * (row * pixels.width + data.stripe.column) + c));
  assert.deepEqual(changed, expected.flat());
});

test("the published hook reconstructs the saved four bars without the studio arranger", () => {
  const path = "../papers/arxiv-ac-sound/opening";
  const replay = execFileSync(process.execPath, [fileURLToPath(at(path + ".mjs")), "--replay"], { encoding: "utf8" });
  assert.deepEqual(JSON.parse(replay), json(path + ".json"));
});

test("the two openings have equal duration and the two lullabies span twelve beats", () => {
  const first = wav("First score"), rewrite = wav("Rewrite");
  assert.equal(first.length, rewrite.length);
  assert(!first.equals(rewrite));
  assert.equal(data.marks.length, 7);
  assert.equal(data.marks.reduce((n,m) => n + m.beats, 0), 12);
  for (const bpm of [56, 84]) {
    const frames = (wav(bpm + " BPM").length - 44) / 2;
    assert.equal(frames, Math.ceil((60 / bpm * 12 + .45) * 48000));
  }
});

test("the pen turns change pitch within a single vowel and the room follows the band", () => {
  assert.deepEqual(data.pen.Straight.notes,[57]);
  assert.deepEqual(data.pen["Three turns"].notes,[57,60,57,60]);
  assert.equal(wav("Straight").length,wav("Three turns").length);
  assert(!wav("Straight").equals(wav("Three turns")));
  const {Loose:loose,"Move band":one,"Move both":both}=data.timings;
  assert.deepEqual(one.room,loose.room);
  assert.deepEqual(one.band,both.band);
  assert.notDeepEqual(one.room,both.room);
  assert(both.room.every((t,i)=>Math.abs(t-both.band[i]-.012)<1e-6));
});

test("the UI taps cross the listener and summing the mix cancels the side signal", () => {
  const taps = wav("Left to right"), stride = (taps.length-44)/6;
  for (let k=0; k<6; k++) {
    const start = 44 + k*stride;
    let l=0, r=0;
    for(let i=start; i<start+stride; i+=4) {
      l+=taps.readInt16LE(i)**2;
      r+=taps.readInt16LE(i+2)**2;
    }
    assert(k < 3 ? l>r : r>l);
  }
  const stereo = wav("Stereo mix"), mono = wav("Mono sum");
  assert.equal(stereo.length-44,(mono.length-44)*2);
  let sidePeak = 0;
  for (let i=44; i<stereo.length; i+=4) {
    const l = stereo.readInt16LE(i), r = stereo.readInt16LE(i+2);
    sidePeak = Math.max(sidePeak,Math.abs(l-r)/2);
    assert(Math.abs(mono.readInt16LE(44+(i-44)/2) - (l+r)/2) <= 1);
  }
  assert(sidePeak > 1000);
});
