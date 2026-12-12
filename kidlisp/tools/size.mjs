#!/usr/bin/env node
// size.mjs — where do the characters in a KidLisp program go?
//
// Reads one or more .lisp files and reports, for each and in total:
//   - how many characters each kind of thing costs (parentheses, whitespace,
//     numbers, command words, colour names, `w`/`h` scaling, comments);
//   - which commands cost the most;
//   - how small the same program gets using only syntax KidLisp already has
//     (see `minify` below) — and writes that version out with --write.
//
//   node kidlisp/tools/size.mjs piece.lisp [more.lisp …]
//   node kidlisp/tools/size.mjs --min piece.lisp      print only the minified source
//   node kidlisp/tools/size.mjs --next …              also use the short spellings:
//                                                     `.3w` for (* w 0.3), `red box …`
//                                                     for (ink red) (box …)
//   node kidlisp/tools/size.mjs --json …              machine-readable totals
//
// The minifier changes spelling, never meaning. It relies on four things the
// parser does today: statements may drop their outer parentheses when they
// are separated by commas on one line; a single token may hold simple infix
// math (`w*0.5`); whitespace next to a parenthesis is optional; and
// parentheses left open at the very end are closed for you.

import fs from "node:fs";

const COLORS = new Set(("red orange yellow lime green cyan blue navy purple magenta pink brown tan white gray grey black " +
  "teal maroon olive silver gold violet indigo coral salmon khaki beige ivory crimson turquoise orchid plum").split(" "));
const OPS = new Set(["+", "-", "*", "/", "%"]);

// ── reading ─────────────────────────────────────────────────────────────
// Each token keeps the kind of thing it is, so characters can be counted by
// kind before anything is rearranged.
export function scan(source) {
  const tokens = [];
  const pattern = /(\s+)|(;[^\n]*)|([()])|(,)|("(?:[^"\\]|\\.)*"|'(?:[^'\\]|\\.)*')|([^\s()";',]+)/g;
  let match;
  while ((match = pattern.exec(source))) {
    const [text, space, comment, paren, comma, string, word] = match;
    const kind = space ? "whitespace" : comment ? "comment" : paren ? "paren" : comma ? "comma" : string ? "string" : "word";
    tokens.push({ kind, text });
  }
  return tokens;
}

function read(tokens) {
  const meaningful = tokens.filter((t) => t.kind !== "whitespace" && t.kind !== "comment" && t.kind !== "comma");
  let at = 0;
  const form = () => {
    const token = meaningful[at++];
    if (token.text === "(" && token.kind === "paren") {
      const list = [];
      while (at < meaningful.length && !(meaningful[at].kind === "paren" && meaningful[at].text === ")")) list.push(form());
      at++; // the closer, or the end of input
      return list;
    }
    return token.kind === "string" ? { string: token.text } : token.text;
  };
  const program = [];
  while (at < meaningful.length) {
    if (meaningful[at].kind === "paren" && meaningful[at].text === ")") { at++; continue; }
    program.push(form());
  }
  return program;
}

// A source whose lines drop their outer parentheses reads as bare words in a
// row; gather each line back into the call it stands for.
function statements(source) {
  const out = [];
  for (const line of source.split("\n")) {
    const code = line.replace(/;.*$/, "").trim();
    if (!code) continue;
    for (const piece of code.includes(",") && !/["']/.test(code) ? code.split(",") : [code]) {
      const forms = read(scan(piece.trim()));
      if (!forms.length) continue;
      if (forms.every((f) => Array.isArray(f))) out.push(...forms);
      else out.push(forms.length === 1 ? forms[0] : forms);
    }
  }
  return out;
}

// ── measuring ───────────────────────────────────────────────────────────
const isNumber = (text) => /^-?(\d+\.?\d*|\.\d+)$/.test(text);

export function measure(source) {
  const kinds = { paren: 0, whitespace: 0, comma: 0, comment: 0, string: 0, number: 0, operator: 0, command: 0, color: 0, screen: 0, name: 0 };
  const commands = {};
  const tokens = scan(source);
  let previous = null;
  let lineStart = true;
  for (const token of tokens) {
    let kind = token.kind;
    if (kind === "word") {
      const head = (previous?.kind === "paren" && previous.text === "(") || lineStart || previous?.kind === "comma";
      if (isNumber(token.text)) kind = "number";
      else if (OPS.has(token.text)) kind = "operator";
      else if (token.text === "w" || token.text === "h" || token.text === "width" || token.text === "height") kind = "screen";
      else if (COLORS.has(token.text)) kind = "color";
      else if (head) { kind = "command"; commands[token.text] = (commands[token.text] || 0) + 1; }
      else kind = "name";
    }
    kinds[kind] += token.text.length;
    if (token.kind === "whitespace") { if (token.text.includes("\n")) lineStart = true; }
    else { lineStart = false; previous = token; }
  }
  return { chars: source.length, kinds, commands };
}

// ── shrinking, in today's syntax ────────────────────────────────────────
const isWord = (form) => typeof form === "string" && /^[A-Za-z_]\w*$/.test(form);
const isPlainNumber = (form) => typeof form === "string" && /^\d+(\.\d+)?$/.test(form);
const trim = (number) => number.replace(/^0+(?=\d)/, "").replace(/(\.\d*?)0+$/, "$1").replace(/\.$/, "");

const SHAPES = new Set(["box", "circle", "line", "point", "shape", "poly", "tri", "oval", "write", "flood"]);
let short = false; // --next: the short spellings

function print(form) {
  if (typeof form === "string") return isPlainNumber(form) ? trim(form) : form;
  if (form.string) return form.string;
  // (* w 0.3) → .3w: a share of the screen as one short token.
  if (short && form.length === 3 && form[0] === "*") {
    const [, a, b] = form;
    const [side, share] = a === "w" || a === "h" ? [a, b] : [b, a];
    if ((side === "w" || side === "h") && isPlainNumber(share)) {
      const n = trim(share).replace(/^0(?=\.)/, "");
      return n === "0" ? "0" : n === "1" ? side : `${n}${side}`;
    }
  }
  // (* w 0.5) → w*0.5, and (* 0.5 w) → w*0.5: one token of infix math.
  if (form.length === 3 && OPS.has(form[0])) {
    let [op, left, right] = form;
    if ((op === "*" || op === "+") && isPlainNumber(left) && isWord(right)) [left, right] = [right, left];
    if (isWord(left) && (isWord(right) || isPlainNumber(right))) return `${left}${op}${print(right)}`;
  }
  return `(${inside(form)})`;
}

// Arguments in a row, with a space only where two bare tokens would fuse.
function inside(form) {
  let out = "";
  for (const part of form.map(print)) {
    const fuse = out && !out.endsWith(")") && !part.startsWith("(");
    out += (fuse ? " " : "") + part;
  }
  return out;
}

export function minify(source, { next = false } = {}) {
  short = next;
  let program = statements(source);
  // An ink that repeats the one already set changes nothing.
  let current = null;
  program = program.filter((form) => {
    if (!Array.isArray(form) || form[0] !== "ink") return true;
    const key = JSON.stringify(form);
    if (key === current) return false;
    current = key;
    return true;
  });
  // (ink red) (box …) → red box …: the colour goes in front of its shape.
  if (next) {
    const merged = [];
    for (let i = 0; i < program.length; i++) {
      const [form, after] = [program[i], program[i + 1]];
      const plain = Array.isArray(form) && form[0] === "ink" && form.length === 2 && COLORS.has(form[1]);
      if (plain && Array.isArray(after) && SHAPES.has(after[0])) { merged.push([form[1], ...after]); i++; }
      else merged.push(form);
    }
    program = merged;
  }
  const hasCommaInString = program.some(function seek(form) {
    return Array.isArray(form) ? form.some(seek) : Boolean(form?.string?.includes(","));
  });
  // Statement by statement: a call drops its outer parentheses; anything
  // else (a bare word, a number) is written as it is.
  const parts = program.map((form) => (Array.isArray(form) && isWord(form[0]) && !hasCommaInString ? inside(form) : print(form)));
  if (hasCommaInString || parts.length < 2) {
    // The comma form needs at least one comma and none inside strings.
    return program.map(print).join("").replace(/\)+$/, "");
  }
  return parts.join(",");
}

// ── reporting ───────────────────────────────────────────────────────────
const flags = new Set(process.argv.slice(2).filter((a) => a.startsWith("--")));
const files = process.argv.slice(2).filter((a) => !a.startsWith("--"));

if (import.meta.url === `file://${process.argv[1]}`) {
  if (!files.length) {
    console.error("usage: size.mjs [--min] [--json] piece.lisp [more.lisp …]");
    process.exit(1);
  }
  if (flags.has("--min")) {
    for (const file of files) console.log(minify(fs.readFileSync(file, "utf8"), { next: flags.has("--next") }));
    process.exit(0);
  }

  const total = { chars: 0, min: 0, kinds: {}, commands: {} };
  const rows = [];
  for (const file of files) {
    const source = fs.readFileSync(file, "utf8").trim();
    const report = measure(source);
    const small = minify(source);
    const smaller = minify(source, { next: true });
    rows.push({ file, chars: report.chars, min: small.length, next: smaller.length });
    total.chars += report.chars;
    total.min += small.length;
    total.next = (total.next || 0) + smaller.length;
    for (const [kind, count] of Object.entries(report.kinds)) total.kinds[kind] = (total.kinds[kind] || 0) + count;
    for (const [name, count] of Object.entries(report.commands)) total.commands[name] = (total.commands[name] || 0) + count;
  }

  if (flags.has("--json")) {
    console.log(JSON.stringify({ files: rows, total }, null, 2));
    process.exit(0);
  }

  const percent = (part, whole) => `${((100 * part) / whole).toFixed(0).padStart(3)}%`;
  console.log(`${files.length} program(s), ${total.chars} characters`);
  console.log(`  minified, long-standing syntax: ${total.min} (${percent(total.min, total.chars).trim()})`);
  console.log(`  minified, short spellings:      ${total.next} (${percent(total.next, total.chars).trim()})\n`);
  console.log("characters by kind:");
  for (const [kind, count] of Object.entries(total.kinds).sort((a, b) => b[1] - a[1])) {
    if (count) console.log(`  ${kind.padEnd(11)} ${String(count).padStart(6)}  ${percent(count, total.chars)}`);
  }
  console.log("\nmost used commands (count · characters spent on the word itself):");
  for (const [name, count] of Object.entries(total.commands).sort((a, b) => b[1] * b[0].length - a[1] * a[0].length).slice(0, 12)) {
    console.log(`  ${name.padEnd(11)} ${String(count).padStart(5)} · ${String(count * name.length).padStart(5)}`);
  }
  if (files.length <= 12) {
    console.log("\nper program (original → minified → short spellings):");
    for (const row of rows) console.log(`  ${String(row.chars).padStart(5)} → ${String(row.min).padStart(5)} → ${String(row.next).padStart(5)}  ${row.file}`);
  }
}
