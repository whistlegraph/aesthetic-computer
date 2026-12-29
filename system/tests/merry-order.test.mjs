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

test("a judged slot names where a win and a loss lead", async () => {
  const { merryOutcome, merryTarget, merrySlot } = await import("../public/aesthetic.computer/lib/merry-order.mjs");
  assert.deepEqual(merryOutcome("7-hop"), {token: "7-hop"});
  assert.deepEqual(merryOutcome("7-hop=duck,tally"), {token: "7-hop", win: "duck", lose: "tally"});
  assert.deepEqual(merryOutcome("hop:3=,again"), {token: "hop:3", win: undefined, lose: "again"});
  assert.deepEqual(merrySlot(merryOutcome("7-hop=duck").token), {piece: "hop", duration: 7});
  const run = ["hop", "duck~fast", "tally"].map(piece => ({piece}));
  assert.equal(merryTarget(run, 0), 1);
  assert.equal(merryTarget(run, 0, "next"), 1);
  assert.equal(merryTarget(run, 1, "again"), 1);
  assert.equal(merryTarget(run, 0, "end"), Infinity);
  assert.equal(merryTarget(run, 0, "3"), 2);
  assert.equal(merryTarget(run, 2, "duck"), 1);
  assert.equal(merryTarget(run, 1, "nowhere"), 2);
});

test("the judged flag travels through the merry routers and the label", async () => {
  const { boot: merry } = await import("../public/aesthetic.computer/disks/merry.mjs");
  const { boot: merryo } = await import("../public/aesthetic.computer/disks/merryo.mjs");
  const { merryPrefix } = await import("../public/aesthetic.computer/lib/merry-order.mjs");
  const loc = new URL("https://aesthetic.computer/");
  const run = (boot, input) => { let to; boot({...parse(input, loc), jump: value => to = value}); return to; };
  assert.equal(run(merry, "merry:wins:7-ringer:brim=tally,ringer"), "prompt~merry:wins 7-ringer brim=tally,ringer~!autorun");
  assert.equal(run(merryo, "merryo:wins:ringer:brim"), "prompt~merryo:wins ringer brim");
  assert.equal(merryPrefix({loop: true, judged: true, pipeline: [{duration: 7}, {duration: 5}]}).prefix, "merryo:wins");
  assert.equal(run(merryo, "merryo:wins:tune:8-ringer"), "prompt~merryo:wins:tune 8-ringer");
  assert.equal(merryPrefix({loop: true, judged: true, tune: true, pipeline: [{duration: 7}, {duration: 5}]}).prefix, "merryo:wins:tune");
  assert.equal(run(merryo, "merryo:wins:tune-sea:8-pearl"), "prompt~merryo:wins:tune-sea 8-pearl");
  assert.equal(merryPrefix({loop: true, judged: true, tune: "sea", pipeline: [{duration: 7}, {duration: 5}]}).prefix, "merryo:wins:tune-sea");
  // A judged run is a game: its corner label is the run's timeline, with the piece now playing spelled out.
  const game = {loop: true, judged: true, tune: "sea", currentIndex: 1, marks: ["win"], pipeline: [{piece: "pearl", duration: 8}, {piece: "tally:space", duration: 5}]};
  assert.equal(merryHudLine(game, 300, 0).plain, "+ tally");
  const lap = {judged: true, currentIndex: 2, marks: ["win", "lose"], hud: {index: 2, colors: ["gold", "white"], beat: 1},
    pipeline: ["ringer", "brim", "puff:prutti", "dont", "tally"].map(piece => ({piece, duration: 8}))};
  assert.equal(merryHudLine(lap, 300, 0).plain, "+ - puff . *");
  assert.equal(merryHudLine(lap, 60, 0).plain, "+-puff.*"); // Shoulder to shoulder on a narrow screen.
  // The piece now playing wears its own colors, marching a letter a beat, until it is won or lost.
  assert.equal(merryHudLine(lap, 300, 0).rich, "\\lime\\+ \\red\\- \\white\\p\\gold\\u\\white\\f\\gold\\f \\white\\. \\yellow\\*");
  lap.marks[2] = "lose";
  assert.match(merryHudLine(lap, 300, 0).rich, /\\red\\puff /);
  lap.hud.index = 1; // Colors left behind by the piece before are not this one's.
  lap.marks.length = 2;
  assert.match(merryHudLine(lap, 300, 0).rich, /\\yellow\\p\\yellow\\u/);
});
