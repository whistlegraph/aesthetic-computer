import test from "node:test";
import assert from "node:assert/strict";
import { HandleColorBook, handleCharacterColors } from "../src/handle-colors.mjs";

const tick = () => new Promise((resolve) => setTimeout(resolve, 5));

test("a handle's colours are asked for once, kept, and read as the site stores them", async () => {
  const asked = [];
  let changes = 0;
  const book = new HandleColorBook({
    fetch: async (url) => {
      asked.push(url);
      const name = new URL(url).searchParams.get("handle");
      if (name === "down") throw new Error("timeout");
      if (name === "gone") return { ok: false, status: 404 };
      return { ok: true, json: async () => ({ colors: name === "plain" ? null : [{ r: 9, g: 8, b: 7 }, { r: 6, g: 5, b: 4 }] }) };
    },
    onchange: () => { changes += 1; },
    retryMs: 20,
  });
  assert.equal(book.saved("@Jeffrey"), undefined, "unknown while asking");
  assert.equal(book.saved("@jeffrey"), undefined, "the same person, once");
  assert.equal(book.saved("jeffrey"), undefined);
  await tick();
  assert.equal(asked.length, 1);
  assert.match(asked[0], /handle=jeffrey$/);
  assert.deepEqual(book.saved("@jeffrey"), [{ r: 9, g: 8, b: 7 }, { r: 6, g: 5, b: 4 }]);
  assert.deepEqual(handleCharacterColors("@je", book.saved("@jeffrey")), [[9, 8, 7], [6, 5, 4], [90, 220, 140]], "the @ takes the first colour; past the list the palette (e is the fifth)");
  assert.equal(changes, 1);

  book.saved("@plain"); book.saved("@gone"); book.saved("@down");
  await tick();
  assert.equal(book.saved("@plain"), null, "chose none");
  assert.equal(book.saved("@gone"), null, "refused counts as none");
  assert.equal(book.saved("@down"), null, "a timeout counts as none for a while");
  assert.equal(asked.length, 4);
  await new Promise((resolve) => setTimeout(resolve, 30));
  book.saved("@down");
  book.saved("@plain");
  await tick();
  assert.equal(asked.length, 5, "only the failed one is asked again after the wait");
  assert.equal(book.saved("not a handle!"), null);
  assert.equal(asked.length, 5);
});
