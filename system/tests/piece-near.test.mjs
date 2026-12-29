// The prompt's real misses against the real disks: which go somewhere at once,
// which are only a guess, and which are just words to draw.
import test from "node:test";
import assert from "node:assert/strict";
import { readdirSync } from "node:fs";
import { near, edits } from "../backend/piece-near.mjs";
import { names, HELD } from "../backend/aesel-prompt-agent.mjs";

const disks = new URL("../public/aesthetic.computer/disks/", import.meta.url);
const all = names(readdirSync(disks).filter((f) => /\.(mjs|lisp)$/.test(f)).map((f) => f.replace(/\.(mjs|lisp)$/, "")));

// [entry, name] goes there at once.
const SURE = [
  ["laer-klokke", "laer-klokken"], ["notepad", "notepat"], ["laer", "laer-klokken"], ["aer-klokken", "laer-klokken"],
  ["laerklokken", "laer-klokken"], ["lær klokken", "laer-klokken"], ["laklok.com", "laklok"], ["otepat", "notepat"],
  ["aklok", "laklok"], ["laer klokken", "laer-klokken"], ["lawr-klokken", "laer-klokken"],
  ["laer-klokjen", "laer-klokken"], ["lær", "laer-klokken"], ["lae", "laer-klokken"], ["notepta", "notepat"],
  ["reaky-flowers", "freaky-flowers"], ["laer-klok", "laer-klokken"], ["laer-klokk", "laer-klokken"],
  ["laer-klokkwn", "laer-klokken"], ["laer-klollen", "laer-klokken"], ["laer-", "laer-klokken"],
  ["learklokken", "laer-klokken"], ["lae-klokken", "laer-klokken"], ["laer-klokkeb", "laer-klokken"],
  ["camer", "camera"], ["melo", "melody"], ["laar-klokken", "laer-klokken"], ["freaky flowers", "freaky-flowers"],
  ["pryttivox", "pruttivox"], ["pruttivok", "pruttivox"], ["ruttivox", "pruttivox"], ["meldy", "melody"],
];
// [entry, name] is a guess for the agent, never gone to unasked. `typo` ones may be asked "did you mean".
const GUESS = [
  ["ist", "list"], ["ect", "rect"], ["nopan", "nopaint"], ["cam", "camera"], ["ight", null], // fight or right
  ["robot", "robo", "typo"], ["world", "word", "typo"], ["black", "blank", "typo"], ["shark", "share", "typo"],
  ["market", "marker", "typo"], ["angle", "angel", "typo"], ["lines", "line", "typo"],
];
// Words and lines that are close to nothing: drawn, or the agent's, as before.
const NOTHING = ["dragon", "snake", "snakes", "cat", "sun", "blue", "hello", "moon", "square", "snak",
  "blue cirlce", "go to laklok", "red bumblebee", "how do i make music?", "ab", ""];

test("a sure slip names its piece", () => {
  for (const [entry, name] of SURE) assert.deepEqual({ entry, ...near(entry, all) }, { entry, name, sure: true, typo: near(entry, all)?.typo });
});

test("a guess is never sure", () => {
  for (const [entry, name, typo] of GUESS) {
    const found = near(entry, all);
    assert.equal(found?.sure, false, entry);
    assert.equal(found.typo, !!typo, entry);
    if (name) assert.equal(found.name, name, entry);
  }
});

test("plain words and sentences are left alone", () => {
  for (const entry of NOTHING) assert.equal(near(entry, all), null, entry);
});

test("a held command is never a name to mend to", () => {
  assert.ok(!all.some((name) => HELD.has(name)));
  for (const entry of ["logou", "handl", "delet", "screem", "wipee"]) assert.ok(!HELD.has(near(entry, all)?.name), entry);
});

test("two neighbours swapped are one edit", () => {
  assert.equal(edits("notepta", "notepat"), 1);
  assert.equal(edits("dragon", "crayon"), 2);
});

test("the rules, on a small list", () => {
  const few = ["notepat", "notepat-tv", "notenom", "sundo", "bluesky", "catch", "caterpillar", "light", "night", "fight"];
  assert.deepEqual(near("notep", few), { name: "notepat", sure: true, typo: false }); // one family
  assert.equal(near("note", few).sure, false); // notenom too
  assert.equal(near("sun", few), null);
  assert.equal(near("sund", few, { often: ["sundo"] }).sure, true);
  assert.equal(near("ight", few).sure, false);
  assert.equal(near("notepats", few).sure, false); // a plural is a word
});
