// Piece Factory, 2026.12.06
// Runs a piece's module body as a function that is compiled once and called
// again on each visit.
//
// Why: a piece is imported from a fresh blob URL every time it loads, and a
// browser never frees a module it has imported. So each visit to `prompt`
// kept another copy of its code, and of whatever its top-level variables
// still reached. Here the same source becomes one module whose default
// export is the piece's body; calling it gives a new set of top-level
// variables (the state a piece author writes and expects to start fresh) and
// the old set is ordinary garbage once the piece is left.
//
// On for every piece since 2026.12.06; `localStorage["ac-piece-factory"] = "off"`
// and a reload loads pieces the old way.
//
// A piece is written exactly as before. Anything this cannot rewrite with
// certainty (see `factorySource`) returns null and loads the old way.

import { parse } from "./es-module-lexer.asm.mjs";

const NAME = "__ac_piece__";
const identifier = /[A-Za-z0-9_$]/;

// Blank a range, keeping its line breaks so error line numbers hold.
function blank(chars, from, to) {
  for (let i = from; i < to; i += 1) if (chars[i] !== "\n") chars[i] = " ";
}

// The `export` keyword that governs the name at `at`, or -1.
function exportKeywordBefore(code, at) {
  let p = at;
  for (;;) {
    p = code.lastIndexOf("export", p - 1);
    if (p < 0) return -1;
    const before = p === 0 ? "" : code[p - 1];
    const after = code[p + 6] || "";
    if (!identifier.test(before) && before !== "." && !identifier.test(after)) return p;
  }
}

// Is `const name = …` at `at` a single plain declarator? The lexer names only
// the first of `export const a = 1, b = 2`, and none of a destructured one,
// so anything else is declined rather than lose an export.
function oneDeclarator(code, at) {
  let i = code.indexOf(" ", at);
  while (/\s/.test(code[i])) i += 1;
  if (code[i] === "{" || code[i] === "[") return false;
  let depth = 0, quote = "";
  for (; i < code.length; i += 1) {
    const c = code[i];
    if (quote) {
      if (c === "\\") i += 1;
      else if (c === quote) quote = "";
      continue;
    }
    if (c === '"' || c === "'" || c === "`") quote = c;
    else if (c === "(" || c === "[" || c === "{") depth += 1;
    else if (c === ")" || c === "]" || c === "}") depth -= 1;
    else if (depth === 0 && c === ",") return false;
    else if (depth === 0 && (c === ";" || c === "\n")) return true;
    if (depth < 0) return true;
  }
  return true;
}

// Rewrite module source into `import …; export default async function () { body; return exports }`.
// Returns null when the source uses something not handled here.
export function factorySource(code) {
  let imports, exports;
  try {
    [imports, exports] = parse(code);
  } catch {
    return null;
  }

  const chars = code.split("");
  const hoisted = [];

  for (const im of imports) {
    if (im.d === -2) return null; // import.meta
    if (im.d !== -1) continue; // A dynamic import() stays where it is.
    const statement = code.slice(im.ss, im.se);
    if (!statement.startsWith("import")) return null; // `export … from`
    if (statement.includes("//") && !/["'][^"']*\/\/[^"']*["']\s*$/.test(statement)) return null; // A comment inside.
    if (statement.includes("/*")) return null;
    hoisted.push(statement.replace(/\s*\n\s*/g, " ") + ";");
    blank(chars, im.ss, im.se);
  }

  const names = new Map(); // exported name → local name
  const handled = new Set(); // `export` keywords already rewritten
  for (const ex of exports) {
    if (ex.n === "default" || ex.ln === undefined) return null;
    if (names.has(ex.n)) return null;
    names.set(ex.n, ex.ln);
    const p = exportKeywordBefore(code, ex.s);
    if (p < 0) return null;
    if (handled.has(p)) continue;
    handled.add(p);
    let q = p + 6;
    while (/\s/.test(code[q])) q += 1;
    if (code[q] === "{") {
      const close = code.indexOf("}", q);
      if (close < 0) return null;
      let end = close + 1;
      if (/^\s*from\b/.test(code.slice(end, end + 40))) return null;
      blank(chars, p, end);
    } else if (/^(const|let|var)\b/.test(code.slice(q, q + 6))) {
      if (!oneDeclarator(code, q)) return null;
      blank(chars, p, p + 6); // The declaration stays; only the keyword goes.
    } else if (/^(function|async|class)\b/.test(code.slice(q, q + 9))) {
      blank(chars, p, p + 6);
    } else {
      return null; // `export *`, `export default`, …
    }
  }
  for (const [, local] of names) if (!/^[A-Za-z_$][A-Za-z0-9_$]*$/.test(local)) return null;

  // Getters keep an export live, as a module's are (`export let` reassigned later).
  const out = [...names].map(([name, local]) => `get ${JSON.stringify(name)}(){return ${local}}`).join(",");
  return `${hoisted.join("")}export default async function ${NAME}(){${chars.join("")}\nreturn {__proto__:null,${out}};}`;
}

const factories = new Map(); // source → Promise<function | null>

// A fresh instance of the piece in `code`, or null to load it the old way.
export async function pieceFromFactory(code) {
  let made = factories.get(code);
  if (made === undefined) {
    const source = factorySource(code);
    made = !source
      ? Promise.resolve(null)
      : (async () => {
          const url = URL.createObjectURL(new Blob([source], { type: "application/javascript" }));
          try {
            return (await import(url)).default;
          } catch (err) {
            console.warn("🏭 Piece factory did not compile; loading as a module.", err);
            return null;
          } finally {
            URL.revokeObjectURL(url);
          }
        })();
    factories.set(code, made);
  }
  const factory = await made;
  if (!factory) return null;
  try {
    return await factory();
  } catch (err) {
    console.warn("🏭 Piece factory threw at the top level; loading as a module.", err);
    return null;
  }
}
