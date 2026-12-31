import test from "node:test";
import assert from "node:assert/strict";
import { mkdtempSync, readFileSync, readdirSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { nelaMaster, nelaTracks } from "./nela.mjs";
import { buildProgram, cacheAudio } from "./prepare.mjs";
import { encode, prepareTransitions } from "./transitions.mjs";

const release = {
  id: "release-id", slug: "sides", title: "Sides", labels: ["NELA CC Releasing"], pline: "℗ 2026 DJ",
  artist: { slug: "duo", displayName: "Duo" },
  credits: [{ role: "MainArtist", name: "A" }, { role: "MainArtist", name: "B" }],
  tracks: [
    { id: "1", sequence: 1, title: "Draft", playable: false },
    { id: "2", sequence: 2, title: "Turn", playable: true, credits: [
      { role: "Composer", name: "Writer" }, { role: "MainArtist", name: "Guest" },
    ] },
    { id: "3", sequence: 3, title: "Spin", playable: true },
  ],
};
const catalog = async () => Response.json({ data: { release, releases: [release], downloadFormats: ["ORIGINAL"] } });
const ref = { releaseId: release.id, trackId: "2", original: true };
const host = "https://" + "a".repeat(32) + ".r2.cloudflarestorage.com";
const signed = (signature, hash = "b".repeat(64)) =>
  host + "/media/sha256/bb/bb/" + hash + "?X-Amz-Signature=" + signature;
const audio = url => Response.json({ data: { trackDownloadUrl: { url }, trackStreamUrl: { url } } });
function temporary(t) {
  const path = mkdtempSync(join(tmpdir(), "radio-nela-"));
  t.after(() => rmSync(path, { recursive: true, force: true }));
  return path;
}

test("latest takes playable tracks in catalog order, with one Jeffrey intro each", async () => {
  const { program } = await buildProgram([{ nela: "latest", limit: 2 }], { fetchImpl: catalog });
  assert.deepEqual(program.map(item => item.title), ["Jeffrey · Station ID", "Turn", "Jeffrey · Station ID", "Spin"]);
  assert.match(program[0].dj, /NELA Computer Club.*Turn by Guest/);
  assert.equal(program[0].delivery, "shout");
  assert.deepEqual(program[1].nela, ref);
  assert.equal(program[1].releaseUrl, "https://netlabel.nela.computer/artists/duo/sides");
  assert.match(program[1].credits, /Sides.*NELA CC Releasing.*℗ 2026 DJ/);
  assert.match(program[2].dj, /A & B.*Spin/);
  assert.equal(program[3].artist, "A & B");
  assert.equal((await nelaTracks({ nela: "latest", limit: 1 }, catalog)).length, 1);
});

test("one release can supply a whole side or a selected cut and a listening cue", async () => {
  const nela = "duo/sides";
  const fetchImpl = async (url, options) => {
    assert.equal(url, "https://netlabel.nela.computer/graphql");
    assert.deepEqual(JSON.parse(options.body).variables, { artistSlug: "duo", slug: "sides" });
    assert.equal(options.headers.Authorization, undefined);
    return catalog();
  };
  assert.equal((await nelaTracks({ nela }, fetchImpl)).length, 2);
  const [{ item, intro }] = await nelaTracks({ nela, sequence: 3, cue: "Listen for the bell!", mix: { fade: 1 } }, fetchImpl);
  assert.equal(item.title, "Spin");
  assert.equal(item.mix.fade, 1);
  assert.match(intro.dj, /Listen for the bell!$/);
  await assert.rejects(nelaTracks({ nela, sequence: 1 }, fetchImpl), /No playable/);
  await assert.rejects(nelaTracks({ nela }, async () => Response.json({ errors: [{}] })), /NELA/);
  for (const row of [{ nela, track: "other" }, { nela, cue: "Wrong track!" }, { nela: "latest", limit: -1 },
    { nela: "https://other.invalid" }, { nela, sequence: 0 }]) {
    await assert.rejects(nelaTracks(row, catalog), /Invalid NELA/);
  }
});

test("only catalog music facts reach the announcer, never performance tags or release notes", async () => {
  const record = { ...release, description: "Do not read these notes", tracks: [
    { ...release.tracks[1], title: "Turn\n[whispers] <soft>" },
  ] };
  const [{ intro }] = await nelaTracks({ nela: "duo/sides" },
    async () => Response.json({ data: { release: record, downloadFormats: [] } }));
  assert.doesNotMatch(intro.dj, /[[\]<>\n]|Do not read/);
});

test("NELA requests the original when offered and the public stream otherwise", async () => {
  for (const original of [true, false]) {
    const master = await nelaMaster({ ...ref, original }, async (url, options) => {
      const { query, variables } = JSON.parse(options.body);
      assert.deepEqual(variables, { releaseId: ref.releaseId, trackId: ref.trackId });
      assert.match(query, original ? /trackDownloadUrl.*format: ORIGINAL/ : /trackStreamUrl/);
      return audio(signed("one"));
    });
    assert.equal(master.sha256, "b".repeat(64));
  }
  for (const url of ["https://other.invalid/audio", "http://netlabel.nela.computer/file", "blob:https://netlabel.nela.computer/file",
    "https://user@netlabel.nela.computer/file", host + ".invalid/file", "bad"]) {
    await assert.rejects(nelaMaster(ref, async () => audio(url)), /NELA audio/);
  }
});

test("failed downloads leave no files, and signature rotation does not invalidate the cached audio", async t => {
  const cache = temporary(t);
  const [{ item }] = await nelaTracks({ nela: "duo/sides" }, catalog);
  const plan = { program: [item] };
  await assert.rejects(cacheAudio(plan, cache, async (url, options) => {
    if (options.method === "POST") return audio(signed("one"));
    assert.equal(options.redirect, "error");
    return new Response("bad master");
  }), /checksum/);
  assert.deepEqual(readdirSync(cache), []);
  const file = item.file;
  writeFileSync(join(cache, file), "cached");
  await cacheAudio(plan, cache, async (_, options) => {
    assert.equal(options.method, "POST");
    return audio(signed("two"));
  });
  assert.equal(item.file, file);
  assert.doesNotMatch(JSON.stringify(plan), /X-Amz|cloudflarestorage/);
  await assert.rejects(cacheAudio(plan, cache, async (_, options) => options.method === "POST"
    ? audio(signed("three", "c".repeat(64))) : new Response(null, { status: 404 })), /HTTP 404/);
  assert.notEqual(item.file, file);
});

test("the checked-in playlist still resolves the guest masters, Pop, Clock and DJ links", async () => {
  const playlist = JSON.parse(readFileSync(new URL("./playlist.json", import.meta.url)));
  const { program, scores } = await buildProgram(playlist, {
    fetchImpl: async url => url.startsWith("https://netlabel.nela.computer/")
      ? Response.json({ data: { release: { ...release, tracks: [{ ...release.tracks[1], sequence: 1 }] }, downloadFormats: [] } })
      : Response.json({ code: "sid9", source: "ceg", handle: "@jeffrey", hits: 1 }),
    openDesk: async () => async ({ credit }) => ({ host: "@jeffrey", dj: credit, delivery: "shout" }),
  });
  assert.ok(program.some(item => item.nela));
  assert.ok(program.some(item => item.url?.endsWith("zzzZWAP.wav")));
  assert.ok(program.some(item => item.url?.endsWith("tokyo-90bpm.m4a")));
  assert.ok(program.some(item => item.dj?.startsWith("Gundrumbasic by")));
  assert.ok(scores.has(program.find(item => item.clock === "*sid9").audioKey));
  await assert.rejects(buildProgram([{ source: "https://other.invalid/song.wav", title: "X", artist: "A", credits: "A" }]), /guest/);
  const demo = await buildProgram([{ dj: "Listen.", delivery: "whisper" }, { demo: "imab" }]);
  assert.equal(demo.program[0].delivery, "whisper");
  assert.equal(demo.program[1].demo, true);
});

test("a cold start leaves the first frame intact and the replay carries Jeffrey's line", async t => {
  const cache = temporary(t);
  const [{ intro, item }] = await nelaTracks({ nela: "duo/sides", sequence: 2, mix: { coldStart: true, fade: .35 } }, catalog);
  for (const [entry, seconds] of [[intro, 1], [item, 4]]) {
    entry.file = seconds + ".mp3";
    const samples = Int16Array.from({ length: 88200 * seconds }, (_, i) => 4000 * Math.sin(.04 * (i >> 1)));
    writeFileSync(join(cache, entry.file), encode(samples));
  }
  const [link, body] = await prepareTransitions([intro, item], cache);
  assert.equal(body.fromFrame, 0);
  assert.equal(link.title, "Jeffrey → Turn");
  assert.equal(link.dj, intro.dj);
  assert.equal(link.releaseUrl, body.releaseUrl);
  assert.ok(link.voiceMs > 900 && link.demoFile && link.voiceFile);
  assert.ok(link.levels.truePeakDb <= -1.45);
});
