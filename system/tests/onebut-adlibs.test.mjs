// The ad-libs of the one-button games (lib/onebut-adlibs.mjs): each reel is
// the file its address names, both voices say the same lines, and a game's
// words have a line to be called out with.
import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import { readFileSync } from "node:fs";
import { test } from "node:test";
import { held } from "../public/aesthetic.computer/lib/games.mjs";
import { adlibs } from "../public/aesthetic.computer/lib/onebut-adlibs.mjs";

const pub = new URL("../public/", import.meta.url);
const voices = Object.keys(adlibs), sets = Object.keys(adlibs[voices[0]]);

test("a reel is asked for by the hash of its file, and its lines lie inside it", () => {
  for (const voice of voices) for (const set of sets) {
    const reel = adlibs[voice][set], [path, v] = reel.file.split("?v=");
    const hash = createHash("sha256").update(readFileSync(new URL(path, pub))).digest("hex");
    assert.equal(v, hash.slice(0, 12), `${path} is not the file its address names`);
    for (const [words, [from, to]] of Object.entries(reel.lines)) {
      assert.ok(from >= 0 && to > from && to <= reel.length + 0.1, `${voice}/${set} "${words}" is outside the reel`);
    }
  }
});

test("the voices say the same lines, so either can take a set", () => {
  for (const set of sets) for (const voice of voices) {
    assert.deepEqual(Object.keys(adlibs[voice][set].lines), Object.keys(adlibs[voices[0]][set].lines), `${voice}/${set}`);
  }
});

// The words a game hands to `frame` as plain strings. Words built as they
// are said (a count, a sum) are not read here.
test("the words a game puts on the screen have a line", () => {
  for (const set of sets) for (const game of held(set)) {
    const source = readFileSync(new URL(`aesthetic.computer/disks/${game}.mjs`, pub), "utf8");
    const call = /^\s*frame\(st, r, (.*)\);$/m.exec(source)?.[1] ?? "";
    for (const found of call.matchAll(/"([^"]*)"/g)) {
      const words = found[1];
      if (!words || /[=!]==\s*$/.test(call.slice(0, found.index))) continue; // Nothing, or a word it is compared with.
      assert.ok(adlibs[voices[0]][set].lines[words], `${game} says "${words}", and the ${set} reel has no such line (pop/bin/onebut-adlibs.mjs)`);
    }
  }
});
