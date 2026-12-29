import test from "node:test";
import assert from "node:assert/strict";
import { safe, musical, tuned, wordTune, lineFault } from "../netlify/functions/sketch-lib.mjs";

test("a drawing without a tune gets the word's own, quoted and quiet", () => {
  const out = tuned("snake", "(wipe blue)\n(circle w/2 h/2 10)");
  assert.equal(out, '(wipe blue)\n(circle w/2 h/2 10)\n(melody "{triangle:0.35} gbafe")');
  assert.ok(musical(out));
  assert.ok(safe(out));
  assert.equal(wordTune("hot air balloon"), "{triangle:0.35} .cca_adf_baggccb");
});

test("the model's tune is kept, quoted, and brought under conversation volume", () => {
  assert.equal(tuned("x", "(melody cdefg)"), '(melody "{0.4} cdefg")');
  assert.equal(tuned("x", '(melody "{sine:0.9} 5c e g")'), '(melody "{sine:0.5} 5c e g")');
  assert.equal(tuned("x", '(clock "ceg dfa")'), '(clock "{0.4} ceg dfa")');
  assert.equal(tuned("x", '(melody "{harp:0.3} .cdef > gab")'), '(melody "{harp:0.3} .cdef > gab")');
});

test("tunes that reach outside the drawing are unsafe", () => {
  assert.equal(safe('(melody "{say} cde")'), false);
  assert.equal(safe('(melody "{sample} cde")'), false);
  assert.equal(safe('(melody "{#abc123} cde")'), false);
  assert.equal(safe('(melody "cd\\"hello\\"e")'), false);
  assert.equal(safe('(melody "{square:0.3} 5cdeg dfa")'), true);
  assert.equal(safe("(0.5s (pluck c4))\n(melody \"ceg\")"), true);
  assert.equal(safe("(mic)\n(melody \"ceg\")"), false);
  assert.equal(musical("(clock)"), false);
});

test("a line that would not run says why, so the model can mend just that line", () => {
  assert.match(lineFault("(circle w/2 - 5 u*0.4)"), /operator stands between spaces/);
  assert.match(lineFault("(circle -(sin f) 2 3)"), /nothing on its left/);
  assert.equal(lineFault("(box 0 h/2+(sin f)*u w h)"), null, "math glues to a paren group");
  assert.equal(lineFault("(circle w/2 h/2 0.4*u)"), null);
  assert.equal(lineFault("(-(sin f) 2)"), null, "an operator at the head is the call itself");
  assert.equal(lineFault("(scroll 1 -1)"), null);
  assert.equal(lineFault("(circle w/2-u*0.07 h/2+u*0.1-frame%8 u*0.4)"), null);
  assert.equal(lineFault('(melody "{triangle:0.4} 5c e g > d .cdefgab+c")'), null);
  assert.equal(lineFault("(2s... red blue)"), null);
  assert.equal(lineFault("(0.5s (wipe (... red yellow blue)))"), null);
  assert.match(lineFault("(ink rgb(1, 2, 3))"), /rgb/);
  assert.equal(safe("(wipe blue)\n(repeat 3 i"), false, "a whole program must still balance");
});

const drain = async (stream) => {
  const reader = stream.getReader(), decoder = new TextDecoder();
  let out = "";
  for (;;) { const { done, value } = await reader.read(); if (done) return out; out += decoder.decode(value); }
};

test("a drawing outlives the tab that asked and is shared with the next one", async () => {
  const { share, streamFrom } = await import("../netlify/functions/sketch-lib.mjs");
  let emit, finish;
  const job = share("otter", (onText) => new Promise((resolve) => { emit = onText; finish = resolve; }));
  assert.equal(share("otter", null), job, "a second asker joins the same job");
  assert.equal(share("heron", null), null, "no job is started by a look");

  const first = streamFrom(job);
  const reader = first.getReader();
  emit("(wipe ");
  await reader.cancel("tab closed"); // the first visitor leaves mid-stream
  emit("blue)");
  assert.equal(job.text, "(wipe blue)", "the model kept writing");

  const second = drain(streamFrom(job)); // a late joiner gets the backlog first
  emit("\n(melody \"ceg\")");
  finish({ code: "abc" });
  assert.equal(await second, '(wipe blue)\n(melody "ceg")\n\u0000{"code":"abc"}');
  await job.promise;
  assert.equal(share("otter", null), null, "finished jobs are forgotten");
});

// A fake house model: each call answers with the next reply as Anthropic SSE,
// a few characters to an event, and remembers the request body it was sent.
const model = (...replies) => {
  const sent = [];
  const fetchImpl = async (url, init) => {
    sent.push(JSON.parse(init.body));
    const { text = "", stop = "end_turn" } = replies[sent.length - 1];
    const events = [{ type: "message_start", message: { usage: { input_tokens: 100 } } },
      ...(text.match(/[\s\S]{1,7}/g) || []).map((t) => ({ type: "content_block_delta", delta: { type: "text_delta", text: t } })),
      { type: "message_delta", delta: { stop_reason: stop }, usage: { output_tokens: 20 } }];
    return new Response(events.map((e) => `event: ${e.type}\ndata: ${JSON.stringify(e)}\n\n`).join(""));
  };
  return { sent, with: { env: { OPENROUTER_API_KEY: "test-only" }, fetchImpl } };
};
const { drawSketch, remixSketch } = await import("../backend/aesel-sketch.mjs");
const said = (message) => typeof message.content === "string" ? message.content : message.content.map((b) => b.text).join("");

test("a word is drawn line by line, and a wrong line is written again from where it stood", async () => {
  const house = model({ text: '(wipe blue)\n(circle w/2 - 5 h/2 10)\n(ink red)\n' },
    { text: '(circle w/2-5 h/2 10)\n(melody "{triangle:0.4} ceg")' });
  let seen = "";
  const drawn = await drawSketch("moon", (t) => (seen += t), house.with);
  assert.equal(drawn.program, '(wipe blue)\n(circle w/2-5 h/2 10)\n(melody "{triangle:0.4} ceg")');
  assert.equal(seen, drawn.program + "\n", "only lines that pass are shown");
  assert.deepEqual(drawn.usage, { input_tokens: 200, output_tokens: 31 }); // the cut reply is counted from its text
  assert.equal(drawn.model, house.sent[0].model);
  assert.match(house.sent[0].system, /^You draw a single word/);
  assert.equal(house.sent[0].max_tokens, 4000);
  assert.deepEqual(house.sent[0].messages, [{ role: "user", content: "moon" }]);
  const [asked, wrote, mend] = house.sent[1].messages;
  assert.equal(said(asked), "moon");
  assert.equal(said(wrote), "(wipe blue)\n(circle w/2 - 5 h/2 10)");
  assert.match(said(mend), /operator stands between spaces/);
});

test("a word that cannot be drawn, or is refused, is skipped", async () => {
  assert.deepEqual(Object.keys(await drawSketch("the", undefined, model({ text: "SKIP" }).with)), ["skip", "model", "usage"]);
  const refused = await drawSketch("x", undefined, model({ text: "(wipe red)\n", stop: "refusal" }).with);
  assert.equal(refused.skip, true);
  assert.equal(refused.program, undefined);
  const open = await drawSketch("sun", undefined, model({ text: "(repeat 3 i\n(circle i*9 9 4)" }).with);
  assert.equal(open.program, "(repeat 3 i\n(circle i*9 9 4))", "a form left open is closed");
});

const circle = '; dot\n(wipe navy)\n(def r u*0.2)\n(ink yellow)\n(circle w/2 h/2 r)\n(melody "{sine:0.3} 5c e g")';

test("a remix sends the program and the request, and returns the program written again", async () => {
  const brighter = '(wipe (2s... gold orange))\n(def r u*0.2)\n(ink white)\n(circle w/2 h/2 r)\n(melody "{sine:0.3} 5c e g")';
  const house = model({ text: "```lisp\n" + brighter + "\n```\n" });
  let seen = "";
  const remix = await remixSketch(circle, "make it brighter", (t) => (seen += t), house.with);
  assert.deepEqual(remix, { program: brighter, model: house.sent[0].model, usage: { input_tokens: 100, output_tokens: 20 } });
  assert.equal(seen, brighter + "\n");
  const [{ system, messages, max_tokens }] = house.sent;
  assert.equal(messages.length, 1);
  assert.ok(messages[0].content.includes(circle), "the program reaches the model whole");
  assert.ok(messages[0].content.includes("make it brighter"));
  assert.ok(messages[0].content.indexOf(circle) < messages[0].content.indexOf("make it brighter"));
  assert.doesNotMatch(system, /^You draw a single word/);
  for (const taught of ["KidLisp essentials:", "The tune:", "Begin writing at once", "slow single-core computer", "reply exactly: SKIP"])
    assert.ok(system.includes(taught), taught);
  assert.equal(max_tokens, 4000);
});

test("a remix's wrong line is mended, with the program and request still in front of the model", async () => {
  const house = model({ text: "(wipe navy)\n(ink rgb(255, 0, 0))\n(circle 1 2 3)\n" },
    { text: "(ink 255 0 0)\n(circle w/2 h/2 u*0.2)" });
  const remix = await remixSketch(circle, "make it red", undefined, house.with);
  assert.equal(remix.program, "(wipe navy)\n(ink 255 0 0)\n(circle w/2 h/2 u*0.2)");
  assert.equal(remix.usage.input_tokens, 200);
  const [asked, wrote, mend] = house.sent[1].messages;
  assert.equal(said(asked), house.sent[0].messages[0].content);
  assert.equal(said(wrote), "(wipe navy)\n(ink rgb(255, 0, 0))");
  assert.match(said(mend), /rgb\(\) or hsl\(\)/);
  assert.equal(house.sent[1].system, house.sent[0].system);

  const stuck = model(...Array(3).fill({ text: "(wipe navy)\n(mic)\n" })); // mended twice, then it keeps what passed
  assert.equal((await remixSketch(circle, "listen", undefined, stuck.with)).program, "(wipe navy)\n(wipe navy)\n(wipe navy)");
  assert.equal(stuck.sent.length, 3);
});

test("a request that is not a change to the drawing, or is refused, is skipped", async () => {
  const skipped = await remixSketch(circle, "what time is it", undefined, model({ text: "SKIP\n" }).with);
  assert.deepEqual(Object.keys(skipped), ["skip", "model", "usage"]);
  assert.equal(skipped.skip, true);
  const refused = await remixSketch(circle, "x", undefined, model({ text: "(wipe red)\n", stop: "refusal" }).with);
  assert.deepEqual(Object.keys(refused), ["skip", "model", "usage"]);
  await assert.rejects(remixSketch(circle, "x", undefined, { env: {} }), /no inference key/);
});
