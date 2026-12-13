// KidLisp: the short spellings — screen fractions, a colour in front of a
// shape, and arithmetic over lists.

import { KidLisp } from "../system/public/aesthetic.computer/lib/kidlisp.mjs";

// Runs a program against an api that only writes down what it was asked to draw.
function run(source, screen = { width: 200, height: 100 }) {
  const calls = [];
  const note = (name) => (...args) => { calls.push([name, ...args]); };
  const api = { screen, wipe: note("wipe"), ink: note("ink"), box: note("box"), circle: note("circle"), line: note("line"), point: note("point") };
  const lisp = new KidLisp();
  const value = lisp.evaluate(lisp.parse(source), api);
  return { value, calls };
}

describe("KidLisp short spellings", () => {
  beforeAll(() => { spyOn(console, "log"); spyOn(console, "error"); });

  it("reads a number with a w or h on the end as a share of the screen", () => {
    expect(run("(def a .5w)").value).toEqual(100);
    expect(run("(def a 0.25h)").value).toEqual(25);
    expect(run("(def a (+ .5w .5h))").value).toEqual(150);
    const box = run("(box .1w .2h .5w .5h)").calls.find((c) => c[0] === "box");
    expect(box.slice(0, 5)).toEqual(["box", 20, 20, 100, 50]);
  });

  it("asks for a buffer of its own with res or resolution, and leaves the screen alone", () => {
    for (const word of ["res", "resolution"]) {
      const asked = [];
      const api = { screen: { width: 200, height: 100 }, res: (...a) => asked.push(["res", ...a]), resolution: (...a) => asked.push(["screen", ...a]) };
      const lisp = new KidLisp();
      lisp.evaluate(lisp.parse(`(${word} 32)`), api);
      lisp.evaluate(lisp.parse(`(${word} 32 16)`), api);
      expect(asked).toEqual([["res", 32], ["res", 32, 16]]);
    }
  });

  it("leaves plain numbers and timing words alone", () => {
    const lisp = new KidLisp();
    expect(lisp.parse("(box .5 10 2.5)")).toEqual([["box", 0.5, 10, 2.5]]);
    expect(JSON.stringify(lisp.parse("1.5s (box 1 2 3)"))).toContain('"1.5s"');
  });

  it("inks a shape from the colour written in front of it", () => {
    const { calls } = run("red box 1 2 3\ntan circle 4 5 6");
    expect(calls.map((c) => c[0])).toEqual(["ink", "box", "ink", "circle"]);
    expect(calls[0]).toEqual(["ink", 255, 0, 0]);
    expect(calls[1]).toEqual(["box", 1, 2, 3]);
  });

  it("does the same in the comma form, and matches the long way", () => {
    const short = run("ink gray, box 0 0 1 1, red box 1 2 3, blue line 0 0 9 9").calls;
    const long = run("(ink gray) (box 0 0 1 1) (ink red) (box 1 2 3) (ink blue) (line 0 0 9 9)").calls;
    expect(short).toEqual(long);
  });

  it("keeps a colour on its own, or in front of something that is not a shape, as it was", () => {
    const lisp = new KidLisp();
    expect(lisp.parse("cyan, ink red")).toEqual([["cyan"], ["ink", "red"]]);
    expect(lisp.parse("cyan, red 128")).toEqual([["cyan"], ["red", 128]]);
  });

  it("does arithmetic on numbers exactly as before", () => {
    expect(run("(def a (+ 1 2 3))").value).toEqual(6);
    expect(run("(def a (- 10 4 3))").value).toEqual(3);
    expect(run("(def a (- 5))").value).toEqual(-5);
    expect(run("(def a (* 2 3 4))").value).toEqual(24);
    expect(run("(def a (/ 12 3 2))").value).toEqual(2);
  });

  it("spreads a number across a list, and meets two lists element by element", () => {
    expect(run("(def a (* red 0.5))").value).toEqual([127.5, 0, 0]);
    expect(run("(def a (/ white 2))").value).toEqual([127.5, 127.5, 127.5]);
    expect(run("(def a (+ red blue))").value).toEqual([255, 0, 255]);
    expect(run("(def a (- white red))").value).toEqual([0, 255, 255]);
    expect(run("(ink (* red 0.5))").calls).toEqual([["ink", 127.5, 0, 0]]);
  });

  it("says so when two lists do not line up, and uses what both have", () => {
    console.error.calls.reset();
    expect(run("(def a (+ red (+ red blue)))").value).toEqual([510, 0, 255]);
    expect(console.error).not.toHaveBeenCalled();
    const lisp = new KidLisp();
    lisp.globalDef.b = [1, 2, 3, 4];
    const value = lisp.evaluate(lisp.parse("(def a (+ red b))"), { screen: { width: 8, height: 8 } });
    expect(value).toEqual([256, 2, 3]);
    expect(console.error.calls.allArgs().flat().some((m) => /different lengths \(3 and 4\)/.test(m))).toBe(true);
  });

  it("carries a defined list through arithmetic", () => {
    expect(run("(def c (+ red blue))\n(def d (* c 0.5))").value).toEqual([127.5, 0, 127.5]);
  });
});
