import test from "node:test";
import assert from "node:assert/strict";
import { openRadioDesk, resolveClock } from "./dj.mjs";
import { clockScore, renderClock } from "./clock.mjs";
import { indexAudio } from "./frames.mjs";

const snapshot = { code: "sid9", source: "ceg", hits: 51, handle: "@jeffrey" };
const lookup = row => resolveClock("*sid9", async url => {
  assert.equal(new URL(url).searchParams.get("view"), "credits");
  return Response.json(row);
});

test("clock credits and audio use the same public record", async () => {
  const { facts, credit, score, item } = await lookup({ ...snapshot, user: "internal-id" });
  assert.deepEqual(facts.openingNotes, ["4C", "4E", "4G"]);
  assert.equal(item.artist, "@jeffrey");
  assert.match(credit, /51 Clock hits/);
  assert.doesNotMatch(JSON.stringify({ facts, item }), /internal-id/);
  assert.ok(Math.abs(indexAudio(renderClock(score)).duration - 24000) < 100);
  const anonymous = await lookup({ ...snapshot, hits: 0, handle: null });
  assert.equal(anonymous.item.artist, "Anonymous");
  assert.match(anonymous.credit, /0 Clock hits/);
  await assert.rejects(lookup({ ...snapshot, hits: null }));
  for (const s of ["_", '"hello"', "{gm1}ceg", "ceg*"]) assert.throws(() => clockScore(s));
});

test("only the verified DJ can prepare, remember and reuse a link", async () => {
  const notes = [], prompts = [];
  let author = "guest", reads = 0;
  const options = {
    host: "@guest", session: async () => ({ access_token: "test-bearer" }),
    verify: async () => ({ handle: author }),
    fetchImpl: async (url, init) => {
      assert.equal(init.headers.Authorization, "Bearer test-bearer");
      assert.equal(new URL(url).searchParams.get("scope"), "rax-radio");
      reads++;
      if (init.method === "POST") notes.push(JSON.parse(init.body));
      return Response.json({ notes });
    },
    infer: async (prompt, opts) => {
      assert.equal(opts.handle, "@guest");
      assert.equal((await opts.session()).access_token, "test-bearer");
      prompts.push(prompt);
      return "Listen for the rising notes.";
    },
  };
  const cue = await lookup(snapshot);
  assert.equal((await (await openRadioDesk(options))(cue)).host, "@guest");
  const again = await openRadioDesk(options);
  assert.equal((await again(cue)).dj, notes[0].text);
  assert.equal(prompts.length, 1);
  await again(await lookup({ ...snapshot, hits: 52 }));
  assert.ok(prompts[1].includes(notes[0].text));
  assert.match(notes[1].text, /52 Clock hits/);
  const before = reads;
  author = "someoneelse";
  await assert.rejects(openRadioDesk(options), /does not match/);
  assert.equal(reads, before);
});
