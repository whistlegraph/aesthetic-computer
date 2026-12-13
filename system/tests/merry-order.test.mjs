import test from "node:test";
import assert from "node:assert/strict";
import { shuffledMerry, merryHudLine } from "../public/aesthetic.computer/lib/merry-order.mjs";
import { parse } from "../public/aesthetic.computer/lib/parse.mjs";
import { boot } from "../public/aesthetic.computer/disks/mo.mjs";

test("timed shuffle survives both direct addresses and hosted dotted URLs", () => {
  const loc = new URL("https://aesthetic.computer/");
  const command = args => { let jump; boot({...args, jump: value => jump = value}); return jump; };
  for (const time of ["1", ".5", "1*", ".5*"]) {
    const input = "mo" + time;
    const expected = "prompt~" + input + " ^cuts~!autorun";
    assert.equal(command(parse(input + ":^cuts", loc)), expected);
    assert.equal(command(parse(input + "~^cuts", loc)), expected);
    assert.equal(command({params: [time + ":^cuts"], colon: []}), expected);
    assert.equal(command(parse(input + ":bpm144:^cuts",loc)), "prompt~"+input+":bpm144 ^cuts~!autorun");
  }
});

test("a starred loop pins its ends, preserves timing, and separates repeated pieces", () => {
  const entries = ["a", "b", "c", "a", "d", "b", "e"].map((piece, i) => ({piece, duration: i + 1}));
  let order = entries;
  for (let run = 0; run < 20; run++) {
    const next = shuffledMerry(order, () => (run % 7) / 7);
    assert.equal(next[0], entries[0]);
    assert.equal(next.at(-1), entries.at(-1));
    assert.deepEqual(new Set(next), new Set(entries));
    next.forEach((entry, i) => assert.notEqual(entry.piece, next[(i+1)%next.length].piece));
    assert.notDeepEqual(next, order);
    order = next;
  }
  for (const names of [["a"], ["a","b","a"], ["a","b","b","b","c"]]) {
    assert.equal(shuffledMerry(names.map(piece => ({piece}))), null);
  }
});

test("the native shuffle label keeps timing and the active ink through the rearrangement", () => {
  const original = ["a", "b", "c", "d", "e"].map(piece => ({piece, duration: 1}));
  const tour = {pipeline: [original[0],original[3],original[1],original[2],original[4]],
    previousOrder: original, loop: true, currentIndex: 0, shuffle: true};
  assert.equal(merryHudLine(tour, 300, 0).plain, "mo1* a b c d e");
  const final = merryHudLine(tour, 300, 5);
  assert.equal(final.plain, "mo1* a d b c e");
  assert.ok(final.rich.includes("\\yellow\\a"));
  tour.bpm=20;
  assert.equal(merryHudLine(tour,300,5).plain, "mo1*:bpm20 a d b c e");
  tour.tempoHover=true;
  assert.ok(merryHudLine(tour,300,5).rich.includes("\\yellow\\:bpm20"));
});

test("bag HUD shows the catalog name and preserves a posted tape address", () => {
  const pipeline = [{piece:"video~scrub~break~2", duration:8, label:"one-bar-break"},
    {piece:"!abc", duration:8, label:"!abc"}];
  const tour = {pipeline, currentIndex:0, shuffle:true, loop:true};
  const line = merryHudLine(tour,300,2);
  assert.equal(line.plain, "mo8* one-bar-break !abc");
  assert.ok(line.rich.includes("\\yellow\\one-bar-break"));
});

test("bare mo retains native tape timing in links and the corner label", () => {
  for (const command of ["mo", "mo*"]) {
    const parsed = parse(command + ":^slices", new URL("https://aesthetic.computer/"));
    let target;
    boot({...parsed, jump: value => { target = value; }});
    assert.equal(target, "prompt~" + command + " ^slices~!autorun");
    const tour = {loop: true, shuffle: command.endsWith("*"), naturalTiming: true, currentIndex: 0,
      pipeline: [{piece: "nick", duration: 1}, {piece: "pip", duration: 2}]};
    assert.equal(merryHudLine(tour, 300, 0).plain, command + " nick pip");
  }
});
