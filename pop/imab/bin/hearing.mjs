#!/usr/bin/env node
// hearing.mjs — does the translated imab sing understandably? An end-to-end check by ear
// (@jeffrey 2026-12-04: "not sure if my syllables are that understandable via whisper ai …
// can we run an e2e test that can understand syllables, and help us with pronunciation").
//
// For each line of pop/imab/i18n/<lang>.json's lead, Whisper large-v3-turbo (multilingual,
// told the language) listens three times:
//   said   the line as jeffrey-pvc says it (bin/i18n.mjs) — is the source right?
//   sung   the line as bin/lingua.py sings it, alone, on the tune — did singing keep it?
//   mix    the line in the finished bake, first pass — can it be heard over the band?
// Each is scored by words (how many of the line's words were heard) and letters (edit
// similarity), and for the sung take each heard word's start is set against the note its
// first syllable sits on. Words heard wrong or heard unsure (token probability < 0.5) are
// listed with what was heard instead: the pronunciation to fix, by a `say` respelling in the
// language file (what jeffrey-pvc is asked to say, the lyric staying as written).
//
//   node pop/imab/bin/hearing.mjs da [--json]
import { readFileSync, writeFileSync, existsSync, mkdtempSync } from "node:fs";
import { spawnSync } from "node:child_process";
import { resolve } from "node:path";
import { tmpdir } from "node:os";

const lang = process.argv[2] || "da";
const HERE = import.meta.dirname, WORK = resolve(process.env.HOME, ".cache/ac/imab/reveal");
const MODEL = process.env.WHISPER_MODEL || resolve(process.env.HOME, "models/ggml-large-v3-turbo-q5_0.bin");
const L = JSON.parse(readFileSync(resolve(HERE, `../i18n/${lang}.json`), "utf8"));
const J = JSON.parse(readFileSync(resolve(WORK, `lingua-${lang}.json`), "utf8"));
const BAKE = resolve(HERE, `../out/imab-hitbaker-reveal-${lang}.wav`);
const BAR = 4 * 60 / 124, MIX0 = 12 * BAR - 0.06;   // bar 8 of the release edit (four bars of intro first), less the lead-in
const tmp = mkdtempSync(resolve(tmpdir(), "hearing-"));

const norm = (s) => s.toLowerCase().normalize("NFC").replace(/['’]/g, "").replace(/[^\p{L}\s]/gu, " ").split(/\s+/).filter(Boolean);
const lev = (a, b) => { const d = Array.from({ length: a.length + 1 }, (_, i) => [i, ...Array(b.length).fill(0)]); for (let j = 1; j <= b.length; j++) d[0][j] = j; for (let i = 1; i <= a.length; i++) for (let j = 1; j <= b.length; j++) d[i][j] = Math.min(d[i - 1][j] + 1, d[i][j - 1] + 1, d[i - 1][j - 1] + (a[i - 1] === b[j - 1] ? 0 : 1)); return d[a.length][b.length]; };
const sim = (a, b) => 1 - lev(a, b) / Math.max(1, a.length, b.length);

function hear(file, from = null, to = null) {
  const wav = `${tmp}/w${Math.random().toString(36).slice(2)}.wav`;
  const cut = from != null ? ["-ss", String(Math.max(0, from)), "-to", String(to)] : [];
  spawnSync("ffmpeg", ["-v", "error", "-y", "-i", file, ...cut, "-ac", "1", "-ar", "16000", wav]);
  const r = spawnSync("whisper-cli", ["-m", MODEL, "-l", lang, "-ojf", "-of", wav, "-np", wav], { encoding: "utf8" });
  if (r.status !== 0) throw new Error(`whisper-cli: ${r.stderr.slice(-300)}`);
  const out = JSON.parse(readFileSync(`${wav}.json`, "utf8"));
  // words from tokens: a token starting with a space starts a new word
  const words = [];
  for (const seg of out.transcription ?? []) for (const tk of seg.tokens ?? []) {
    if (/^\[_|^<\|/.test(tk.text)) continue;
    const start = (tk.offsets?.from ?? 0) / 1000;
    if (/^\s/.test(tk.text) || !words.length) words.push({ text: tk.text.trim(), start, p: tk.p ?? 1 });
    else { const w = words.at(-1); w.text += tk.text; w.p = Math.min(w.p, tk.p ?? 1); }
  }
  const text = (out.transcription ?? []).map((s) => s.text).join(" ").trim();
  return { text, words: words.filter((w) => norm(w.text).length) };
}

function score(want, got) {
  const W = norm(want), G = norm(got.text);
  const heard = W.filter((w) => G.some((g) => sim(w, g) >= 0.74)).length;
  const trouble = [];
  W.forEach((w, i) => {
    const best = got.words.map((g) => ({ g, s: sim(w, norm(g.text).join("")) })).sort((a, b) => b.s - a.s)[0];
    if (!best || best.s < 0.74) trouble.push({ word: w, heard: best ? best.g.text : "—", why: "misheard" });
    else if (best.g.p < 0.5) trouble.push({ word: w, heard: best.g.text, why: `unsure (p ${best.g.p.toFixed(2)})` });
  });
  return { words: heard / W.length, letters: sim(W.join(" "), G.join(" ")), trouble };
}

const said = JSON.parse(spawnSync("node", [resolve(HERE, "i18n.mjs"), lang], { encoding: "utf8" }).stdout).lead;
const report = [];
let tot = { said: 0, sung: 0, mix: 0 };
for (const [j, line] of L.lead.entries()) {
  const ph = J.phrases[j], a = ph.notes[0][0] - 0.15, b = ph.notes.at(-1)[0] + ph.notes.at(-1)[1] + 0.35;
  const S = hear(said[j]), G = hear(resolve(WORK, `full-performance-${lang}.wav`), a, b);
  const M = existsSync(BAKE) ? hear(BAKE, MIX0 + a, MIX0 + b) : { text: "", words: [] };
  const r = { line: line.text, said: { heard: S.text, ...score(line.text, S) }, sung: { heard: G.text, ...score(line.text, G) }, mix: { heard: M.text, ...score(line.text, M) } };
  // timing: each heard sung word against the note its first syllable sits on
  const firsts = []; let k = 0;
  for (const w of norm(line.text)) { firsts.push(ph.notes[Math.min(k, ph.notes.length - 1)][0] - a); k += Math.max(1, (w.match(/[aeiouyæøåáéíóú]+/g) || []).length); }
  r.sung.timing = norm(line.text).map((w, i) => { const g = G.words.find((x) => sim(w, norm(x.text).join("")) >= 0.6); return g ? +(g.start - firsts[i]).toFixed(2) : null; });
  report.push(r);
  for (const kk of ["said", "sung", "mix"]) tot[kk] += r[kk].words / L.lead.length;
}
if (process.argv.includes("--json")) { console.log(JSON.stringify({ lang, report, tot }, null, 2)); process.exit(0); }
const pct = (x) => `${Math.round(100 * x)}%`.padStart(4);
console.log(`hearing ${lang} — Whisper ${MODEL.split("/").pop()} told "${lang}"\n`);
console.log(`${"line".padEnd(22)} ${"said".padEnd(5)} ${"sung".padEnd(5)} ${"mix".padEnd(5)}  heard (sung) / heard (mix)`);
for (const r of report) console.log(`${r.line.padEnd(22)} ${pct(r.said.words)}  ${pct(r.sung.words)}  ${pct(r.mix.words)}   "${r.sung.heard}" / "${r.mix.heard}"`);
console.log(`${"all".padEnd(22)} ${pct(tot.said)}  ${pct(tot.sung)}  ${pct(tot.mix)}\n`);
console.log("pronunciation — words heard wrong or unsure, and what was heard:");
let any = false;
for (const r of report) for (const kk of ["said", "sung", "mix"]) for (const t of r[kk].trouble) { any = true; console.log(`  ${kk.padEnd(4)} "${t.word}" in "${r.line}": ${t.why}, heard "${t.heard}"`); }
if (!any) console.log("  none");
console.log("\nsung timing — each word's heard start minus its note (s):");
for (const r of report) console.log(`  ${r.line.padEnd(22)} ${r.sung.timing.map((x) => (x == null ? "  ?  " : (x >= 0 ? "+" : "") + x.toFixed(2))).join(" ")}`);
