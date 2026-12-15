import test from "node:test";
import assert from "node:assert/strict";
import { execFileSync, spawnSync } from "node:child_process";
import { createHash } from "node:crypto";
import { copyFileSync, mkdirSync, mkdtempSync, readFileSync, rmSync, symlinkSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import JSZip from "jszip";
import { renderKidLisp } from "../kidlisp-figure.mjs";
import { createSourceBundle } from "../source-bundle.mjs";

const ROZ_SOURCE = readFileSync(new URL("../arxiv-many-places/figures/roz.lisp", import.meta.url), "utf8");

function fixture(t, source = ROZ_SOURCE) {
  const root = mkdtempSync(join(tmpdir(), "ac-kidlisp-"));
  t.after(() => rmSync(root, {recursive:true, force:true}));
  const paperDir = join(root, "example");
  mkdirSync(join(paperDir, "figures"), {recursive:true});
  for (const name of ["ac-paper-table.sty", "ac-paper-kidlisp.sty"]) {
    copyFileSync(new URL("../" + name, import.meta.url), join(root, name));
  }
  const write = (name, body) => writeFileSync(join(paperDir, name), body);
  write("example.tex", String.raw`\documentclass[10pt,twocolumn]{article}
\usepackage[margin=.75in]{geometry}
\usepackage{fontspec}
\setmonofont{lmmono10-regular.otf}[Scale=0.85]
\usepackage{../ac-paper-kidlisp}
\begin{document}
% \ackidlisp{unpublished}
\begin{figure}[t]
\ackidlisp{piece}
\caption{A program}
\end{figure}
\end{document}`);
  write("source-bundle.json", JSON.stringify({include:["figures/piece.lisp"]}));
  write("figures/piece.lisp", source);
  const prepare = () => createSourceBundle({paperDir, texBase:"example"});
  return {paperDir, write, prepare};
}

test("the paper prints the eight lines from Keep 2 in legible colors", () => {
  // SHA-256 of the program in the archived HTML, including its original line breaks.
  assert.equal(createHash("sha256").update(ROZ_SOURCE).digest("hex"),
    "7f15157c6fd3351411aecd40801539d5af142e965dfced52618f06649d693709");
  const tex = renderKidLisp(ROZ_SOURCE);
  assert.equal(tex.match(/\\acKLline/g).length, 8);
  const colors = new Map([...tex.matchAll(/\\textcolor\[HTML\]\{(\w+)\}\{([^{}]+)\}/g)]
    .map(([, color, text]) => [text, color]));
  assert.equal(new Set(["ink", "2s...", "-1.125", "?", "w/2", "red", "blue", "white"].map(token => {
    assert.ok(colors.has(token), token);
    return colors.get(token);
  })).size, 8);
  assert.equal(colors.get("0.5s"), colors.get("2s..."));
  assert.equal(colors.get("-0.1"), colors.get("1.125"));
  const luminance = hex => hex.match(/../g).reduce((total, pair, i) => {
    const v = parseInt(pair,16) / 255;
    return total + [0.2126,0.7152,0.0722][i] * (v <= 0.04045 ? v/12.92 : ((v+.055)/1.055)**2.4);
  }, 0);
  for (const color of colors.values()) {
    assert.ok((luminance("FBF4E8")+.05)/(luminance(color)+.05) >= 4.5, color);
  }
});

test("plain source and print copy travel together, only when explicitly included", async t => {
  const {paperDir, write, prepare} = fixture(t);
  write("figures/private.lisp", "unlisted");
  const {zipName} = await prepare();
  const bytes = readFileSync(join(paperDir, zipName));
  const zip = await JSZip.loadAsync(bytes);
  assert.equal(await zip.file("figures/piece.lisp").async("string"), ROZ_SOURCE);
  assert.match(await zip.file("figures/piece.lisp.tex").async("string"), /\\acKLline/);
  assert.equal(zip.file("figures/private.lisp"), null);
  await prepare();
  assert.deepEqual(readFileSync(join(paperDir, zipName)), bytes);
  write("figures/piece.lisp", "(wipe blue)");
  await prepare();
  assert.doesNotMatch(readFileSync(join(paperDir,"figures/piece.lisp.tex"),"utf8"), /spin/);
  write("source-bundle.json", '{"include":[]}');
  await assert.rejects(prepare, /Include figures\/piece.lisp/);
});

test("preparation neither reads a linked program nor replaces a handwritten file", async t => {
  const {paperDir, write, prepare} = fixture(t);
  write("figures/piece.lisp.tex", "% manual");
  await assert.rejects(prepare, /hand-authored/);
  const src = join(paperDir,"figures/piece.lisp");
  rmSync(src);
  symlinkSync(join(paperDir,"example.tex"), src);
  await assert.rejects(prepare, /local file/);
});

const hasTeX = ["xelatex","pdftotext"].every(bin => !spawnSync(bin,["-version"]).error);
test("XeLaTeX prints copyable source and keeps TeX syntax literal", {skip:!hasTeX}, async t => {
  const special = String.raw`; $roz #ugv !abc
(def x 2)
(write "\input{secret} % & ^ _ ~")
(ink fade:neat:red-blue:90)`;
  const source = ROZ_SOURCE + "\n" + special;
  const {paperDir, write, prepare} = fixture(t, source);
  const build = () => execFileSync("xelatex",
    ["-no-shell-escape","-interaction=nonstopmode","-halt-on-error","example.tex"],{cwd:paperDir});
  await prepare();
  build();
  const copy = execFileSync("pdftotext", ["-raw","example.pdf","-"],{cwd:paperDir, encoding:"utf8"});
  assert.ok(copy.includes(source), copy);
  write("figures/piece.lisp", "(write \"" + "x".repeat(66) + "\")");
  await prepare();
  assert.throws(build, e => /exceeds the figure width/.test(e.stdout.toString()));
  const tex = readFileSync(join(paperDir, "example.tex"),"utf8");
  write("example.tex", tex.replaceAll("{figure}","{figure*}"));
  build();
});
