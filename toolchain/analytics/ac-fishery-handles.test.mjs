import test from "node:test";
import assert from "node:assert/strict";
import { handleWords, nameKey, newHandles } from "./ac-fishery-wallpaper.mjs";

const row = (id, handle) => ({ id, handle, at: 1 });

test("the first reading of new handles is history, and later ones are said once", () => {
  const state = {};
  assert.deepEqual(newHandles([row("h1", "cozy_sac")], state), []);
  assert.deepEqual(newHandles([row("h1", "cozy_sac")], state), []);
  assert.deepEqual(newHandles([row("h1", "cozy_sac"), row("h2", "Izzy")], state).map(m => m.handle), ["Izzy"]);
  assert.deepEqual(newHandles([row("h1", "cozy_sac"), row("h2", "Izzy")], state), []);
});

test("a failed reading says nothing and forgets nothing", () => {
  const state = {};
  newHandles([], state);
  assert.deepEqual(newHandles(null, state), []);
  assert.deepEqual(newHandles([row("h3", "soypablete")], state).map(m => m.handle), ["soypablete"]);
  assert.deepEqual(newHandles(null, state), []);
  assert.deepEqual(newHandles([row("h3", "soypablete")], state), []);
});

test("a row without a plain handle is never said", () => {
  const state = { handlesSeen: new Set() };
  assert.deepEqual(newHandles([row("h4", ""), row("h5", "a b; rm"), { handle: "ok" }, row("h6", "-n"),
    row("h7", "a..b"), row("h8", "seventeen_letters")], state), []);
});

test("handles are spoken as words", () => {
  assert.equal(handleWords([row("h1", "cozy_sac")]), "New handle, cozy sac.");
  assert.equal(handleWords([row("h1", "a.b"), row("h2", "c-d"), row("h3", "e")]), "New handles, a b, c d and e.");
  assert.equal(handleWords([]), "");
});

test("a handle's sung name is its clip in the Rax song bank", () => {
  assert.equal(nameKey("cozy_sac"), "name-cozy-sac");
  assert.equal(nameKey("Izzy"), "name-izzy");
  assert.equal(nameKey("fm.vigil"), "name-fm-vigil");
});
