import assert from "node:assert/strict";
import test from "node:test";
import { ObjectId } from "mongodb";
import { ask, providers, translations, wordy } from "../backend/chat-translate.mjs";
import { createTranslator, readerLang } from "../public/aesthetic.computer/lib/chat-translate.mjs";

// A collection that answers the few queries chat-translate makes.
function fakeCollection(docs) {
  const match = (d, q) =>
    Object.entries(q).every(([k, v]) => {
      if (v?.$in) return v.$in.some((x) => String(x) === String(d[k]));
      if (v?.$gte) return d[k] >= v.$gte;
      return String(d[k]) === String(v);
    });
  return {
    docs,
    find(q = {}) {
      let rows = docs.filter((d) => match(d, q));
      const cursor = {
        sort: () => ((rows = [...rows].sort((a, b) => b.when - a.when)), cursor),
        skip: (n) => ((rows = rows.slice(n)), cursor),
        limit: (n) => ((rows = rows.slice(0, n)), cursor),
        toArray: async () => rows,
      };
      return cursor;
    },
    async bulkWrite(ops) {
      for (const { replaceOne: r } of ops) {
        const i = docs.findIndex((d) => d._id === r.filter._id);
        const doc = { _id: r.filter._id, ...r.replacement };
        if (i >= 0) docs[i] = doc;
        else docs.push(doc);
      }
    },
  };
}

function fakeDb(rooms) {
  const cols = { "chat-translations": fakeCollection([]) };
  for (const [name, docs] of Object.entries(rooms)) cols[name] = fakeCollection(docs);
  return { collection: (name) => (cols[name] ||= fakeCollection([])), cols };
}

// A model that answers with `rows` for whatever it is asked, and counts.
function fakeModel(rowsFor) {
  const calls = [];
  const fetch = async (url, init) => {
    const body = JSON.parse(init.body);
    const texts = JSON.parse(body.messages[0].content).map((m) => m.text);
    calls.push({ body, texts });
    return {
      ok: true,
      json: async () => ({ content: [{ type: "tool_use", input: { messages: rowsFor(texts) } }] }),
    };
  };
  return { fetch, calls };
}

let pn = 0; // each test its own provider, so one that rests never leaks into the next
const one = () => [{ name: `test${pn++}`, url: "https://model.test", model: "m", headers: {} }];
const msg = (text, extra = {}) => ({ _id: new ObjectId(), text, when: new Date(), ...extra });

test("wordy wants two letters in a row", () => {
  assert.equal(wordy("hej"), true);
  assert.equal(wordy("ø!"), false);
  assert.equal(wordy("<3 !!!"), false);
  assert.equal(wordy("ok"), true);
});

test("ask keeps translations and blanks the ones already in the target", async () => {
  const { fetch, calls } = fakeModel(() => [
    { i: 0, lang: "da", text: "good morning" },
    { i: 1, lang: "en", text: "hello there" },
    { i: 7, lang: "da", text: "out of range" },
  ]);
  const out = await ask(["god morgen", "hello there"], "en", { providers: one(), fetch });
  assert.deepEqual([...out], [{ lang: "da", text: "good morning" }, { lang: "en", text: "" }]);
  assert.equal(out.model, "m");
  assert.equal(calls[0].body.tool_choice.name, "translations");
  assert.match(calls[0].body.system, /English/);
});

test("translations asks the model once, keeps the answer, and serves it after", async () => {
  const hej = msg("hej alle sammen");
  const hi = msg("hi everyone");
  const gone = msg("farvel", { deleted: true });
  const heart = msg("<3");
  const db = fakeDb({ "chat-clock": [hej, hi, gone, heart], "chat-system": [] });
  const { fetch, calls } = fakeModel((texts) =>
    texts.map((t, i) => (t.startsWith("hej") ? { i, lang: "da", text: "hi everyone" } : { i, lang: "en", text: "" })),
  );
  const ids = [hej._id, hi._id, gone._id, heart._id];
  const list = one();

  const first = await translations(db, ids, "en", { providers: list, fetch });
  assert.deepEqual(first[String(hej._id)], { lang: "da", text: "hi everyone" });
  assert.deepEqual(first[String(hi._id)], { lang: "en" });
  assert.deepEqual(first[String(gone._id)], { lang: null });
  assert.deepEqual(first[String(heart._id)], { lang: null });
  assert.equal(calls.length, 1);
  assert.deepEqual(calls[0].texts, ["hej alle sammen", "hi everyone"]);

  const again = await translations(db, ids, "en", { providers: list, fetch });
  assert.deepEqual(again, first);
  assert.equal(calls.length, 1, "the second reader costs nothing");

  hej.text = "hej igen"; // an edit
  await translations(db, [hej._id], "en", { providers: list, fetch });
  assert.equal(calls.length, 2);
  assert.deepEqual(calls[1].texts, ["hej igen"]);
});

test("translations serves only the newest 500 messages of a room", async () => {
  const old = msg("gammel besked", { when: new Date(0) });
  const recent = Array.from({ length: 500 }, (_, i) => msg(`ny ${i}`, { when: new Date(1000 + i) }));
  const db = fakeDb({ "chat-clock": [old, ...recent], "chat-system": [] });
  const { fetch, calls } = fakeModel((texts) => texts.map((t, i) => ({ i, lang: "da", text: "new" })));
  const out = await translations(db, [old._id, recent[0]._id], "en", { providers: one(), fetch });
  assert.deepEqual(out[String(old._id)], { lang: null });
  assert.deepEqual(out[String(recent[0]._id)], { lang: "da", text: "new" });
  assert.deepEqual(calls[0].texts, ["ny 0"]);
});

test("Laklok resolves a cached Norwegian guess from the same Danish line, in either lookup order", async () => {
  for (const order of [["en", "da"], ["da", "en"]]) {
    const line = msg("er det en gave?");
    const db = fakeDb({ "chat-clock": [line] });
    const model = fakeModel(() => [{ i: 0, lang: "no", text: "is it a gift?" }]);
    const danish = fakeModel(() => [{ i: 0, lang: "da", text: "" }]);
    const read = (to) => translations(db, [line._id], to, {
      providers: one(), fetch: to === "en" ? model.fetch : danish.fetch,
    });
    for (const to of order) await read(to);
    const result = await translations(db, [line._id], "en", { providers: [] });
    assert.deepEqual(result[line._id], { lang: "da", text: "is it a gift?" });
    assert.equal(model.calls.length, 1);
    assert.equal(danish.calls.length, 1);

    const m = { id: String(line._id), text: line.text };
    const reader = createTranslator({
      to: "en", fetch: async () => ({ ok: true, json: async () => ({ messages: result }) }),
    });
    reader.want([m]);
    await new Promise(setImmediate);
    assert.equal(reader.text(m), line.text);
    assert.equal(reader.chip(m).label, "EN");
    reader.flip(m);
    assert.equal(reader.text(m), "is it a gift?");
    assert.equal(reader.chip(m).label, "DA");
  }
});

test("the room hint stays with each line and never overrides other rooms, edits or specific Norwegian labels", async () => {
  const edited = msg("vi ses");
  const bokmal = msg("jeg vil ikke");
  const nynorsk = msg("eg vil ikkje");
  const norwegian = msg("hva skjer?");
  const unknown = msg("god jul");
  const other = msg("er det en gave?");
  const lines = [edited, bokmal, nynorsk, norwegian, unknown, other];
  const db = fakeDb({ "chat-clock": lines.slice(0, -1), "chat-system": [other] });
  const danish = fakeModel((texts) => texts.map((text, i) =>
    text === norwegian.text ? { i, lang: "no", text: "hvad sker der?" } : { i, lang: "da", text: "" }));
  await translations(db, lines.filter((m) => m !== unknown).map((m) => m._id), "da",
    { providers: one(), fetch: danish.fetch });
  edited.text = "hva gjør du?";
  const model = fakeModel((texts) => texts.map((text, i) => ({
    i, lang: text === bokmal.text ? "nb" : text === nynorsk.text ? "nn" : "no", text: "translated",
  })));
  const result = await translations(db, lines.map((m) => m._id), "en", { providers: one(), fetch: model.fetch });
  assert.deepEqual(lines.map((m) => result[m._id].lang), ["no", "nb", "nn", "no", "no", "no"]);
  const { body } = model.calls[0];
  const items = JSON.parse(body.messages[0].content);
  assert.deepEqual(items.map((m) => m.danishRoom), [true, true, true, true, true, undefined]);
  assert.match(body.system, /could equally be Danish or Norwegian/);
  assert.deepEqual(Object.keys(items[0]).sort(), ["danishRoom", "i", "text"]);
});

test("without a provider, unknown messages are left out to be asked again", async () => {
  const hej = msg("hej");
  const db = fakeDb({ "chat-clock": [hej], "chat-system": [] });
  const out = await translations(db, [hej._id], "en", { providers: [] });
  assert.deepEqual(out, {});
});

test("a provider that fails hands the ask to the next, and rests", async () => {
  const [a] = one(), [b] = one();
  const hits = [];
  const fetch = async (url, init) => {
    const name = init.headers["x-who"];
    hits.push(name);
    if (name === "a") return { ok: false, status: 401, text: async () => "invalid x-api-key" };
    return { ok: true, json: async () => ({ content: [{ type: "tool_use", input: { messages: [{ i: 0, lang: "da", text: "hi" }] } }] }) };
  };
  a.headers = { "x-who": "a" };
  b.headers = { "x-who": "b" };
  b.model = "fallback";
  const first = await ask(["hej"], "en", { providers: [a, b], fetch });
  assert.deepEqual(hits, ["a", "b"]);
  assert.equal(first.model, "fallback");
  await ask(["hej"], "en", { providers: [a, b], fetch });
  assert.deepEqual(hits, ["a", "b", "b"], "the failed key sits out");
});

test("providers reads the keys in order and skips a missing one", () => {
  const list = providers({ ANTHROPIC_CREDITS_KEY: "sk-1111", OPENROUTER_API_KEY: "or-2222" });
  assert.deepEqual(list.map((p) => p.url), ["https://api.anthropic.com/v1/messages", "https://openrouter.ai/api/v1/messages"]);
  assert.equal(list[0].headers["x-api-key"], "sk-1111");
  assert.equal(list[1].headers.Authorization, "Bearer or-2222");
  assert.deepEqual(providers({}), []);
  const capped = providers({ OPENROUTER_API_KEY: "or-shared", OPENROUTER_TRANSLATE_KEY: "or-capped" });
  assert.equal(capped.length, 1);
  assert.equal(capped[0].headers.Authorization, "Bearer or-capped", "translation spends its own capped key");
});

test("readerLang folds a browser tag into a served language", () => {
  assert.equal(readerLang({ language: "en-US" }), "en");
  assert.equal(readerLang({ language: "da-DK" }), "da");
  assert.equal(readerLang({ language: "nn-NO" }), "nb");
  assert.equal(readerLang({ language: "tlh" }), "en");
  assert.equal(readerLang(undefined), "en");
});

test("Danish stays as written until tapped, including after an edit", async () => {
  const line = { id: "0123456789abcdef01234567", from: "@a", text: "god morgen" };
  let time = 0;
  let translation = "good morning";
  const t = createTranslator({
    to: "en",
    now: () => time,
    fetch: async () => {
      const messages = { [line.id]: { lang: "da", text: translation } };
      return { ok: true, json: async () => ({ messages }) };
    },
  });

  t.want([line]);
  await new Promise(setImmediate);
  assert.equal(t.text(line), "god morgen");
  assert.deepEqual(t.chip(line), { label: "EN", translated: false });
  t.flip(line);
  assert.equal(t.text(line), "good morning");
  assert.deepEqual(t.chip(line), { label: "DA", translated: true });
  assert.equal(line.text, "god morgen");
  t.flip(line);
  assert.equal(t.text(line), "god morgen");

  t.flip(line);
  line.text = "god aften";
  translation = "good evening";
  time += 1000;
  t.want([line]);
  line.text = "god nat"; // Edited again while the reply is in flight.
  await new Promise(setImmediate);
  assert.equal(t.chip(line), null);
  translation = "good night";
  time += 1000;
  t.want([line]);
  await new Promise(setImmediate);
  assert.equal(t.text(line), "god nat");
  t.flip(line);
  assert.equal(t.text(line), "good night");
});

test("the translator batches, honors an explicit auto list, flips, and forgets an edit", async () => {
  const id = (n) => n.toString(16).padStart(24, "0");
  const messages = [
    { id: id(1), from: "@a", text: "god morgen" },
    { id: id(2), from: "@b", text: "good morning" },
    { id: id(3), from: "@c", text: "bonjour tout le monde" },
    { id: "demo-1", from: "@d", text: "staged" },
    { id: id(4), from: "log", text: "a log line" },
  ];
  const asked = [];
  const answers = {
    [id(1)]: { lang: "da", text: "good morning" },
    [id(2)]: { lang: "en" },
    [id(3)]: { lang: "fr", text: "hello everyone" },
  };
  let changes = 0;
  let clock = 0;
  const t = createTranslator({
    to: "en",
    auto: ["da"],
    onChange: () => changes++,
    now: () => clock,
    fetch: async (url) => {
      asked.push(url);
      const ids = new URL(url, "https://x").searchParams.get("ids").split(",");
      return { ok: true, json: async () => ({ messages: Object.fromEntries(ids.map((i) => [i, answers[i]])) }) };
    },
  });

  t.want(messages);
  t.want(messages); // busy: no second request
  await new Promise((r) => setTimeout(r, 0));
  assert.equal(asked.length, 1);
  assert.match(asked[0], /to=en/);
  assert.deepEqual(new URL(asked[0], "https://x").searchParams.get("ids").split(",").sort(), [id(1), id(2), id(3)]);
  assert.equal(changes, 1);

  const [da, en, fr] = messages;
  assert.equal(t.text(da), "good morning"); // auto
  assert.deepEqual(t.chip(da), { label: "DA", translated: true });
  assert.equal(t.text(en), "good morning");
  assert.equal(t.chip(en), null); // already the reader's
  assert.equal(t.text(fr), "bonjour tout le monde"); // not auto: a tap away
  assert.deepEqual(t.chip(fr), { label: "EN", translated: false });

  t.flip(fr);
  assert.equal(t.text(fr), "hello everyone");
  t.flip(da);
  assert.equal(t.text(da), "god morgen");
  assert.deepEqual(t.chip(da), { label: "EN", translated: false });

  clock += 1000;
  t.want(messages);
  assert.equal(asked.length, 1, "known messages are not asked again");

  fr.text = "bonsoir";
  assert.equal(t.text(fr), "bonsoir");
  assert.equal(t.chip(fr), null);
  clock += 1000;
  t.want(messages, (m) => m !== da); // only what is on screen
  assert.equal(asked.length, 2, "an edit is asked about at once");
  assert.equal(new URL(asked[1], "https://x").searchParams.get("ids"), id(3));
});
