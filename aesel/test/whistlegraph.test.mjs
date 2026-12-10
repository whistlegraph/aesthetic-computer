import test from "node:test";
import assert from "node:assert/strict";
import { mkdtemp, readFile, writeFile, rm, copyFile } from "node:fs/promises";
import { spawnSync } from "node:child_process";
import { existsSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { readWhistlegraph, writeWhistlegraph, whistlegraphProblems, checkWhistlegraph, perform, MIME } from "../media/whistlegraph/format.mjs";
import { stage, paint, rendererIds } from "../media/whistlegraph/render.mjs";
import { renderPage } from "../media/whistlegraph/film.mjs";
import { decode } from "../media/picture/png.mjs";
import { Console, coreFor, play } from "../src/cores.mjs";
import { create, run } from "../src/media/whistlegraph.mjs";

const EXAMPLE = new URL("../media/whistlegraph/examples/imab.whistlegraph", import.meta.url);
const imab = async () => readWhistlegraph(await readFile(EXAMPLE));
const FFMPEG = ["/opt/homebrew/bin/ffmpeg", "/usr/local/bin/ffmpeg", "ffmpeg"].some((file) => (file.includes("/") ? existsSync(file) : spawnSync(file, ["-version"]).status === 0));
async function folder(t) {
  const dir = await mkdtemp(join(tmpdir(), "aesel-whistlegraph-"));
  t.after(() => rm(dir, { recursive: true, force: true }));
  return dir;
}
// A small score: two marks, sung in two languages, the second voice drawing mark 0 across two syllables.
const small = () => ({
  format: "ac.whistlegraph", version: 1, manifest: { title: "two" },
  marks: [{ name: "line", points: [[0, 0], [10, 0]], alts: [[[0, 1], [10, 1]]] }, { name: "post", points: [[10, 0], [10, 10]] }],
  voices: [
    { id: "en", lang: "en", syllables: [{ text: "one", mark: 0, from: 0, to: 0.5 }, { text: "two", mark: 1, from: 0.6, to: 1 }] },
    { id: "da", lang: "da", syllables: [{ text: "en", mark: 0, from: 0, to: 0.3 }, { text: "-de", mark: 0, from: 0.3, to: 0.7 }, { text: "to", mark: 1, from: 0.8, to: 1.2 }, { text: "hej", mark: null, from: 1.3, to: 1.5 }] },
  ],
});

test("the butterfly reads, round-trips, and keeps the reel's timing", async () => {
  const wg = await imab();
  assert.equal(wg.marks.length, 20);
  assert.equal(wg.voices[0].syllables.length, 21);
  assert.equal(wg.voices[0].syllables.find((s) => s.mark === null).text, "it’s"); // the pickup: the pen travels
  assert.equal(wg.voices[0].start, 54.214); // the chorus downbeat in the published mp3
  assert.deepEqual(readWhistlegraph(writeWhistlegraph(wg)), wg);
  assert.equal(MIME, "application/vnd.aesthetic.whistlegraph+json");
});

test("problems are sentences, and every voice sings every mark", () => {
  const wg = small();
  assert.deepEqual(whistlegraphProblems(wg), []);
  wg.voices[1].syllables = wg.voices[1].syllables.filter((s) => s.mark !== 1);
  assert.match(whistlegraphProblems(wg).join("\n"), /da\) syllables|never sings mark 1/);
  const local = small(); local.voices[0].audio = "/Users/someone/song.mp3";
  assert.match(whistlegraphProblems(local).join("\n"), /neither a key of files nor an https address/);
  const lang = small(); lang.voices[0].lang = "English";
  assert.match(whistlegraphProblems(lang).join("\n"), /language tag/);
  assert.throws(() => readWhistlegraph("{"), /Not a whistlegraph/);
});

test("a performance follows its voice, and a take is chosen the same way every time", () => {
  const wg = readWhistlegraph(small());
  const da = perform(wg, { voice: "da" });
  assert.equal(da.lang, "da");
  assert.deepEqual([da.strokes[0].from, da.strokes[0].to], [0, 0.7]); // mark 0 runs across "en-de"
  assert.equal(perform(wg).strokes[0].points, wg.marks[0].points); // take 0 is the drawing as written
  const takes = Array.from({ length: 12 }, (_, take) => perform(wg, { take }).strokes[0].points);
  assert.ok(takes.some((points) => points === wg.marks[0].alts[0]));
  assert.deepEqual(perform(wg, { take: 5 }).strokes[0].points, perform(wg, { take: 5 }).strokes[0].points);
});

test("the checker lists the butterfly's turns as gestures and advises only where drawing and singing disagree", async () => {
  const check = checkWhistlegraph(await imab());
  assert.deepEqual(check.notes, [], "the butterfly's four turns are gestures, not faults");
  const wing = check.gestures.find((g) => g.mark === 0 && g.alt === undefined);
  assert.ok(wing && wing.turns.length === 1 && wing.turns[0].degrees >= 70);
  assert.equal(check.gestures.filter((g) => g.alt === undefined).length, 4);
  // a straight line sung on two syllables has no turn to part them
  assert.deepEqual(checkWhistlegraph(readWhistlegraph(small())).notes, ["da: marks[0] (line) is sung on 2 syllables but turns 0 times; draw a turn of 30° or more where each new syllable starts."]);
});

test("every renderer draws the stroke of the syllable being sung, and the page is finished", async () => {
  const wg = await imab(), played = perform(wg), staged = stage(wg, played, { width: 135, height: 240 });
  for (const renderer of rendererIds()) {
    const before = paint(staged, 0, renderer), during = paint(staged, 0.6, renderer), after = paint(staged, 30, renderer);
    const differs = (a, b) => a.some((value, i) => value !== b[i]);
    assert.ok(differs(before, during), `${renderer} draws during "I'm"`);
    assert.ok(differs(during, after), `${renderer} keeps drawing`);
  }
  const page = decode(renderPage(wg, { width: 128, height: 128 }));
  assert.equal(page.width, 128);
});

test("the core plays a .whistlegraph, and its buttons swap the renderer and the take", async (t) => {
  const dir = await folder(t), file = join(dir, "imab.whistlegraph");
  await copyFile(EXAMPLE, file);
  assert.equal(coreFor(file).id, "whistlegraph");
  const machine = await Console.open(file);
  const ran = play(machine, [{ frames: 45 }]);
  assert.ok(machine.frames === 45 && ran.sound === null);
  const sky = Uint8Array.from(machine.frame());
  play(machine, [{ frames: 1, hold: ["right"] }]);
  assert.equal(machine.machine.status().renderer, "paper");
  assert.notDeepEqual(machine.frame().slice(0, 4), sky.slice(0, 4)); // a different ground
  play(machine, [{ frames: 1, hold: ["a"] }]);
  assert.equal(machine.machine.status().take, 1);
  await writeFile(file, "{}");
  await assert.rejects(machine.reload(), /format must be/);
});

test("the medium starts a cloud, adds a voice, embeds its sound and renders a film", { skip: !FFMPEG && "needs ffmpeg" }, async (t) => {
  const root = await folder(t);
  const made = await create({ root, name: "cloud" });
  assert.equal(made.preview.mime, "video/mp4");
  assert.deepEqual(made.metadata.check, []);
  const outline = JSON.parse(await readFile(join(root, "outline.json"), "utf8"));
  assert.equal(outline.marks.length, 5);
  const syllables = outline.voices[0].syllables.map((s) => ({ ...s, text: s.text.toUpperCase() }));
  const sung = await run({ root, action: "set_voice", input: { voice: { id: "loud", lang: "en", syllables }, renderer: "paper" } });
  assert.match(sung.summary, /loud \(en\).*paper/);
  // Half a second of silence as a wav, embedded as the loud voice's sound.
  const wav = join(root, "tone.wav");
  spawnSync(["/opt/homebrew/bin/ffmpeg", "/usr/local/bin/ffmpeg"].find(existsSync) || "ffmpeg", ["-loglevel", "error", "-f", "lavfi", "-i", "anullsrc=r=8000:cl=mono", "-t", "0.5", wav]);
  const heard = await run({ root, action: "set_audio", input: { voice: "loud", path: wav } });
  assert.equal(heard.metadata.film.audio, true);
  const file = readWhistlegraph(await readFile(join(root, "score.whistlegraph")));
  assert.equal(file.voices[1].audio, "loud.wav");
  const checked = await run({ root, action: "check", input: {} });
  assert.equal(checked.summary, "Nothing to check");
  await assert.rejects(run({ root, action: "set_audio", input: { url: "http://example.com/a.mp3" } }), /https/);
});

test("a turn of 30° or more is a gesture: a shift between a mark's syllables, or a bend inside one", async () => {
  const { turnsOf, turnStep } = await import("../media/whistlegraph/format.mjs");
  const { stage } = await import("../media/whistlegraph/render.mjs");
  const peak = [[0, 100], [25, 50], [50, 0], [75, 50], [100, 100]], arc = Array.from({ length: 25 }, (_, i) => [200 + 50 * Math.cos((Math.PI * i) / 24), 50 - 50 * Math.sin((Math.PI * i) / 24)]);
  const base = { format: "ac.whistlegraph", version: 1, manifest: { title: "ear" } };
  const sung = (syllables) => readWhistlegraph({ ...base, marks: [{ points: peak, note: 64 }, { points: arc, note: 60 }], voices: [{ id: "en", lang: "en", syllables }] });
  // "kit" up the ear, a turn at its tip, "ty" down: one mark, two syllables
  const ear = sung([{ text: "kit", mark: 0, from: 0, to: 0.5 }, { text: "ty", mark: 0, from: 0.6, to: 1 }, { text: "home", mark: 1, from: 1.2, to: 2 }]);
  assert.equal(turnsOf(peak, turnStep(ear)).length, 1);
  assert.equal(turnsOf(arc, turnStep(ear)).length, 0, "a smooth curve holds its note");
  const [up, curve] = perform(ear).strokes;
  assert.deepEqual(up.gestures.map((g) => [g.kind, g.syllable, g.from, g.note]), [["start", 0, 0, 64], ["shift", 1, 0.6, 62]], "the pen heads down after the tip, so ty bends down a step");
  assert.equal(curve.gestures.length, 1);
  assert.deepEqual(checkWhistlegraph(ear).notes, []);
  // the same ear sung on one syllable bends inside it; notes override the default bend
  const bent = sung([{ text: "here", mark: 0, from: 0, to: 1 }, { text: "home", mark: 1, from: 1.2, to: 2 }]);
  assert.deepEqual(perform(bent).strokes[0].gestures.map((g) => g.kind), ["start", "bend"]);
  bent.marks[0].notes = [67, 72];
  assert.deepEqual(perform(bent).strokes[0].gestures.map((g) => g.note), [67, 72]);
  // the pen darts again at the turn: the first dot of the second gesture is born at its start
  const staged = stage(ear, perform(ear), { width: 200, height: 200 });
  const second = up.gestures[1], dot = staged.strokes[0].dots.find((d) => d.u >= second.at0 + 1e-9);
  assert.ok(Math.abs(dot.born - second.from) < 0.05);
  // advice only where drawing and singing disagree
  bent.marks[0].notes = [67];
  assert.ok(checkWhistlegraph(bent).notes.some((n) => /2 gestures .* but 1 notes/.test(n)));
  const smooth = readWhistlegraph({ ...base, marks: [{ points: arc }], voices: [{ id: "en", lang: "en", syllables: [{ text: "come", mark: 0, from: 0, to: 0.5 }, { text: "home", mark: 0, from: 0.6, to: 1 }] }] });
  assert.ok(checkWhistlegraph(smooth).notes.some((n) => /sung on 2 syllables but turns 0 times/.test(n)));
});

