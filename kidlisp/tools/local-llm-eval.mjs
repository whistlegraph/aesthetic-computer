#!/usr/bin/env node
// local-llm-eval.mjs — how well does a local model write KidLisp?
//
// Sends a fixed set of requests through the real `make` prompt to an
// OpenAI-compatible server on this machine (Ollama by default), then reads
// each answer with the real KidLisp parser. It reports whether the code
// parses, and any head word that is neither a KidLisp function nor a color.
// It does not evaluate or render anything: "parsed" is not "looks right".
//
//   node kidlisp/tools/local-llm-eval.mjs [model]      (default qwen2.5-coder:7b)
//   KIDLISP_LLM_URL=http://127.0.0.1:11434/v1 to point elsewhere
import fs from "node:fs/promises";
const ROOT = new URL("../../system/public/aesthetic.computer", import.meta.url).pathname;
const URL_BASE = (process.env.KIDLISP_LLM_URL || "http://127.0.0.1:11434/v1").replace(/\/+$/, "");
const { parse, KIDLISP_FUNCTIONS, KIDLISP_COLORS } = await import(`${ROOT}/lib/kidlisp.mjs`);
const template = await fs.readFile(`${ROOT}/prompts/kidlisp-make.prompt`, "utf8");
const model = process.argv[2] || "qwen2.5-coder:7b";
const prompts = ["a sunset over the ocean", "bouncing rainbow squares", "a smiley face", "rain falling on a city", "spinning star field", "say hello in big letters"];
const known = new Set([...(KIDLISP_FUNCTIONS || []), ...(KIDLISP_COLORS || [])]);
const heads = (ast, out = []) => { if (Array.isArray(ast)) { if (typeof ast[0] === "string") out.push(ast[0]); ast.forEach((n) => heads(n, out)); } return out; };
for (const p of prompts) {
  const t0 = Date.now();
  const res = await fetch(`${URL_BASE}/chat/completions`, {
    method: "POST", headers: { "Content-Type": "application/json" },
    body: JSON.stringify({ model, temperature: 0.8, max_tokens: 600,
      messages: [{ role: "system", content: template.replace(/{{USER_PROMPT}}/g, p) }, { role: "user", content: p }] }),
  });
  const json = await res.json();
  const code = (json.choices?.[0]?.message?.content || JSON.stringify(json)).replace(/^```\w*\n?|```$/gm, "").trim();
  const secs = (Date.now() - t0) / 1000;
  let verdict, unknown = [];
  const open = (code.match(/\(/g) || []).length, close = (code.match(/\)/g) || []).length;
  try { const ast = parse(code); unknown = [...new Set(heads(ast).filter((h) => /^[a-z]/i.test(h) && !known.has(h)))]; verdict = open === close ? "parsed" : "UNBALANCED PARENS"; } // parse() repairs rather than throws
  catch (e) { verdict = "PARSE ERROR: " + e.message; }
  console.log(`\n=== ${p}  [${secs.toFixed(1)}s, ${json.usage?.completion_tokens} tok, parens ${open}/${close}, ${verdict}${unknown.length ? ", unknown heads: " + unknown.join(" ") : ""}]`);
  console.log(code);
}
