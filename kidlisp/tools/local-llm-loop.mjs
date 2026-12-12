#!/usr/bin/env node
// local-llm-loop.mjs — a local model writes KidLisp, looks at what it drew,
// and tries again.
//
// Each round: the coder model writes a program, the program runs in a real
// Aesthetic Computer window, a vision model is shown the screenshot and says
// what it sees, how well that matches the request, and what to change. Its
// notes — and any KidLisp errors the runtime printed — go back to the coder,
// which rewrites the whole program. The best-scoring round is kept.
//
// Everything runs on this machine except the page itself, which is served by
// `--base` (aesthetic.computer by default; a dev server works too).
//
//   node kidlisp/tools/local-llm-loop.mjs "a campfire at night" [flags]
//
//   --rounds N     how many attempts (default 4)
//   --coder NAME   model that writes the code (default qwen2.5-coder:7b)
//   --critic NAME  vision model that looks at it (default gemma3:4b)
//   --cdp URL      a running browser to draw in, e.g. the AC app started with
//                  --remote-debugging-port=9333 (default: launch headless)
//   --base URL     where pieces are served (default https://aesthetic.computer)
//   --settle MS    how long a piece runs before the screenshot (default 5000)
//   --out DIR      where rounds are saved (default ./kidlisp-loop)
//   --good N       stop early at this score out of 10 (default 8)
//   --mode M       "parts" (default): the model fills in a list of named parts
//                  with positions as percentages, and this script writes the
//                  KidLisp from it. "code": the model writes KidLisp itself.
//   --planner NAME model that lays out the parts (default qwen3:8b)
//
// The planner or coder may also be a hosted model, reached through the same
// two CLIs aesel drives and their sign-ins — a ceiling to measure the local
// models against, not part of the local loop:
//   --planner claude:claude-opus-5-5     (the `claude` CLI)
//   --planner codex:gpt-6.2-astra        (the `codex` CLI)
// The critic stays local either way, so every run is judged by the same eyes.

import fs from "node:fs";
import path from "node:path";
import readline from "node:readline/promises";
import os from "node:os";
import { spawn } from "node:child_process";
import puppeteer from "puppeteer";
import sharp from "sharp";

const ROOT = new URL("../../system/public/aesthetic.computer", import.meta.url).pathname;
const { encodeKidlispForUrl } = await import(`${ROOT}/lib/kidlisp.mjs`);

const argv = process.argv.slice(2);
const request = argv[0] && !argv[0].startsWith("--") ? argv.shift() : "";
const flag = (name, fallback) => {
  const i = argv.indexOf(`--${name}`);
  return i >= 0 && argv[i + 1] !== undefined ? argv[i + 1] : fallback;
};
if (!request) {
  console.error('usage: local-llm-loop.mjs "<what to draw>" [--rounds N] [--cdp URL] …');
  process.exit(1);
}

const OLLAMA = (process.env.OLLAMA_URL || "http://127.0.0.1:11434").replace(/\/+$/, "");
const rounds = Number(flag("rounds", 4));
const coder = flag("coder", "qwen2.5-coder:7b");
const critic = flag("critic", "gemma3:4b");
const base = flag("base", "https://aesthetic.computer").replace(/\/+$/, "");
const settle = Number(flag("settle", 5000));
const good = Number(flag("good", 8));
const out = path.resolve(flag("out", "kidlisp-loop"));
const cdp = flag("cdp", "");
const ask = argv.includes("--ask");
const standing = flag("note", "");
const mode = flag("mode", "parts");
const planner = flag("planner", "qwen3:8b");
fs.mkdirSync(out, { recursive: true });

// Not the `make` prompt. That one asks for scroll, blur and wiggle everywhere,
// which is right for abstract motion and smears a drawing *of something* into
// streaks. This one asks for a subject built from named parts that hold still.
const GUIDE = `You write KidLisp, a tiny Lisp that draws on a screen every frame.
You are drawing a picture of a subject, built from simple parts.

The only things you may use:
(wipe color)                 clear the screen — ALWAYS the first line
(ink color)                  set the color for what follows
(box x y width height)       filled rectangle, x y is its top-left corner
(circle x y radius)          filled circle centered at x y
(line x1 y1 x2 y2)           a line
(shape x1 y1 x2 y2 x3 y3)    filled polygon through the points
(def name value)             a variable; names are short, letters only
(+ a b) (- a b) (* a b) (/ a b)
(wiggle n)                   a small random number, for a little life
w h                          screen width and height
; text                       a comment

Colors: red orange yellow lime green cyan blue navy purple magenta pink
brown tan white gray black

Rules:
- Start with (wipe color). Nothing else clears the screen.
- Put a comment naming each part before you draw it: ; head  ; body  ; wheels
- Every coordinate is a fraction of w or h, like (* w 0.5) or (* h 0.7).
  Never a bare number for a position. x grows right, y grows DOWN.
- Make the subject big: it should fill about half the screen, centered.
- Parts must touch where they would in real life (a head sits on a body).
- At most 30 lines. Never repeat a line.
- Do NOT use scroll, blur, spin, zoom, repeat, write, flood or any word not
  listed above.
- Output only the KidLisp program. No explanation, no markdown.

Example — a house:
(wipe cyan)
; ground
(ink green)
(box 0 (* h 0.8) w (* h 0.2))
; walls
(ink tan)
(box (* w 0.3) (* h 0.45) (* w 0.4) (* h 0.35))
; roof
(ink red)
(shape (* w 0.25) (* h 0.45) (* w 0.75) (* h 0.45) (* w 0.5) (* h 0.2))
; door
(ink brown)
(box (* w 0.46) (* h 0.62) (* w 0.08) (* h 0.18))
; sun
(ink yellow)
(circle (* w 0.85) (+ (* h 0.15) (wiggle 2)) (* w 0.06))`;

// ── parts mode ──────────────────────────────────────────────────────────
// A small model writes valid KidLisp and has almost no idea where its
// coordinates land. Asked instead for a list of parts on a 0–100 grid — a
// form it can only fill in one way — it has much less to get wrong, and the
// KidLisp is written here, where it cannot come out malformed.
const COLORS = ["red", "orange", "yellow", "lime", "green", "cyan", "blue", "navy", "purple", "magenta", "pink", "brown", "tan", "white", "gray", "black"];
const PLAN = {
  type: "object",
  properties: {
    layout: { type: "string" },
    background: { type: "string", enum: COLORS },
    parts: {
      type: "array",
      items: {
        type: "object",
        properties: {
          name: { type: "string" },
          shape: { type: "string", enum: ["circle", "box", "line", "triangle"] },
          color: { type: "string", enum: COLORS },
          x: { type: "number" }, y: { type: "number" },
          w: { type: "number" }, h: { type: "number" },
          x2: { type: "number" }, y2: { type: "number" },
        },
        required: ["name", "shape", "color", "x", "y", "w", "h", "x2", "y2"],
        additionalProperties: false,
      },
    },
  },
  required: ["layout", "background", "parts"],
  additionalProperties: false,
};

const PLAN_GUIDE = `You lay out simple drawings as a list of flat colored parts on a grid.

The grid is 100 wide and 100 tall. x=0 is the left edge, x=100 the right.
y=0 is the TOP, y=100 the BOTTOM. So "above" means a SMALLER y.

Each part is one shape:
- circle:   centered at x,y. w is its diameter. (h, x2, y2 = 0)
- box:      centered at x,y. w wide, h tall. (x2, y2 = 0)
- triangle: fits the box centered at x,y, w wide, h tall, point up. (x2, y2 = 0)
- line:     from x,y to x2,y2. (w, h = 0)

Rules:
- First write "layout": two or three sentences saying where each part sits
  relative to the others, top to bottom, before choosing any numbers.
- Parts are drawn in order, later ones on top. Put the background things first.
- The subject is big and centered: it spans about y=15 to y=85.
- Parts that touch in real life must touch here. Check with arithmetic: a box
  centered at y=50 with h=20 has its top at y=40 and its bottom at y=60, so a
  head circle of diameter 14 sitting on it is centered at y=33.
- 6 to 14 parts. Give each a plain name (head, body, left leg, board, wheel).
- Use colors that differ from the background.

Example for "a house":
{"layout":"Green ground across the bottom. A tan square wall block sits on the ground in the center. A red triangle roof sits on top of the walls, a little wider. A brown door is at the bottom middle of the walls. A yellow sun is in the top right.",
"background":"cyan",
"parts":[
{"name":"ground","shape":"box","color":"green","x":50,"y":90,"w":100,"h":20,"x2":0,"y2":0},
{"name":"walls","shape":"box","color":"tan","x":50,"y":62,"w":40,"h":36,"x2":0,"y2":0},
{"name":"roof","shape":"triangle","color":"red","x":50,"y":32,"w":50,"h":24,"x2":0,"y2":0},
{"name":"door","shape":"box","color":"brown","x":50,"y":71,"w":8,"h":18,"x2":0,"y2":0},
{"name":"sun","shape":"circle","color":"yellow","x":85,"y":15,"w":12,"h":0,"x2":0,"y2":0}]}`;

const pct = (n) => `${(Math.max(-20, Math.min(120, Number(n) || 0)) / 100).toFixed(3).replace(/0+$/, "").replace(/\.$/, "")}`;
const X = (n) => `(* w ${pct(n)})`;
const Y = (n) => `(* h ${pct(n)})`;

function compile(plan) {
  const lines = [`(wipe ${COLORS.includes(plan.background) ? plan.background : "black"})`];
  for (const part of (plan.parts || []).slice(0, 20)) {
    lines.push(`; ${String(part.name).replace(/[^a-z0-9 ]/gi, "").slice(0, 24)}`, `(ink ${COLORS.includes(part.color) ? part.color : "white"})`);
    const { x, y, w, h } = part;
    if (part.shape === "circle") lines.push(`(circle ${X(x)} ${Y(y)} ${Y((w || h) / 2)})`);
    else if (part.shape === "line") lines.push(`(line ${X(x)} ${Y(y)} ${X(part.x2)} ${Y(part.y2)})`);
    else if (part.shape === "triangle") lines.push(`(shape ${X(x - w / 2)} ${Y(y + h / 2)} ${X(x + w / 2)} ${Y(y + h / 2)} ${X(x)} ${Y(y - h / 2)})`);
    else lines.push(`(box ${X(x - w / 2)} ${Y(y - h / 2)} ${X(w)} ${Y(h)})`);
  }
  return lines.join("\n");
}

async function plan() {
  const messages = [
    { role: "system", content: PLAN_GUIDE },
    { role: "user", content: `Lay out: ${request}${standing ? `\n${standing}` : ""}` },
  ];
  if (last) messages.push({ role: "assistant", content: last.plan }, { role: "user", content: last.feedback });
  const reply = await chat({ model: planner, messages, format: PLAN, think: false, options: { temperature: 0.5, num_ctx: 8192, num_predict: 1500 } });
  const parsed = JSON.parse(reply);
  return { plan: JSON.stringify(parsed), layout: parsed.layout, code: compile(parsed) };
}

// ── hosted models, as a benchmark ───────────────────────────────────────
// One-shot calls to the vendor CLIs, each in an empty directory with its
// tools and project settings switched off: only the model is wanted, not an
// agent that goes reading the repo.
function run(command, args, { input = "", cwd }) {
  return new Promise((resolve, reject) => {
    const child = spawn(command, args, { cwd, stdio: ["pipe", "pipe", "pipe"] });
    let stdout = "", stderr = "";
    const timer = setTimeout(() => child.kill("SIGKILL"), 300000);
    child.stdout.on("data", (chunk) => (stdout += chunk));
    child.stderr.on("data", (chunk) => (stderr += chunk));
    child.on("error", (error) => { clearTimeout(timer); reject(error); });
    child.on("close", (code) => {
      clearTimeout(timer);
      if (code === 0) resolve(stdout);
      else reject(new Error(`${command} exited ${code}: ${(stderr || stdout).trim().slice(-400)}`));
    });
    child.stdin.end(input);
  });
}

// The conversation as one piece of text, for CLIs that take a single prompt.
function flatten(messages) {
  const turns = messages.filter((m) => m.role !== "system");
  if (turns.length === 1) return turns[0].content;
  return turns.map((m) => (m.role === "assistant" ? `YOUR PREVIOUS ANSWER:\n${m.content}` : m.content)).join("\n\n");
}

async function hosted(cli, model, body) {
  if (body.messages.some((m) => m.images?.length)) throw new Error(`${cli}: models are wired for planning and coding only — keep the critic local.`);
  const system = body.messages.filter((m) => m.role === "system").map((m) => m.content).join("\n\n");
  const prompt = flatten(body.messages);
  const cwd = fs.mkdtempSync(path.join(os.tmpdir(), "kidlisp-loop-"));
  try {
    if (cli === "claude") {
      const args = ["--print", "--model", model, "--output-format", "json", "--tools", "",
        "--setting-sources", "", "--strict-mcp-config", "--no-session-persistence", "--system-prompt", system || "Answer directly."];
      if (body.format) args.push("--json-schema", JSON.stringify(body.format));
      const reply = JSON.parse(await run("claude", args, { input: prompt, cwd }));
      if (reply.is_error) throw new Error(`claude: ${String(reply.result).slice(0, 300)}`);
      return body.format && reply.structured_output ? JSON.stringify(reply.structured_output) : String(reply.result ?? "");
    }
    const last = path.join(cwd, "last.txt");
    const args = ["exec", "--model", model, "--skip-git-repo-check", "--ephemeral", "--sandbox", "read-only", "--output-last-message", last];
    if (body.format) {
      fs.writeFileSync(path.join(cwd, "schema.json"), JSON.stringify(body.format));
      args.push("--output-schema", path.join(cwd, "schema.json"));
    }
    args.push("-");
    await run("codex", args, { input: `${system}\n\n${prompt}`, cwd });
    return fs.readFileSync(last, "utf8");
  } finally {
    fs.rmSync(cwd, { recursive: true, force: true });
  }
}

async function chat(body) {
  const route = /^(claude|codex):(.+)$/.exec(body.model);
  if (route) return hosted(route[1], route[2], body);
  const response = await fetch(`${OLLAMA}/api/chat`, {
    method: "POST",
    headers: { "Content-Type": "application/json" },
    body: JSON.stringify({ stream: false, ...body }),
    // A model that starts repeating itself never finishes on its own.
    signal: AbortSignal.timeout(180000),
  });
  if (!response.ok) throw new Error(`${body.model}: HTTP ${response.status} ${await response.text()}`);
  return (await response.json()).message.content;
}

const bare = (text) => text.replace(/^```\w*\n?|```$/gm, "").trim();

// Each rewrite sees the request, the last program and what was said about it
// — not the whole pile of earlier attempts. A small model handed its own
// failures in bulk starts copying them.
let last = null; // { code, feedback }

async function write() {
  if (mode === "parts") return plan();
  const messages = [
    { role: "system", content: GUIDE },
    { role: "user", content: `Draw: ${request}${standing ? `\n${standing}` : ""}` },
  ];
  if (last) messages.push({ role: "assistant", content: last.code }, { role: "user", content: last.feedback });
  return { code: bare(await chat({
    model: coder,
    messages,
    options: { temperature: 0.7, num_ctx: 8192, num_predict: 700, repeat_penalty: 1.15 },
  })) };
}

// What a round looked like, and what the runtime complained about.
async function draw(page, code, file) {
  const complaints = new Set();
  const listen = (message) => {
    const text = message.text();
    if (text.includes("❌")) complaints.add(text.replace(/%c/g, "").trim().slice(0, 160));
  };
  page.on("console", listen);
  const url = `${base}/${encodeURI(encodeKidlispForUrl(code))}?nogap=true&nolabel=true`;
  await page.goto(url, { waitUntil: "domcontentloaded", timeout: 30000 });
  await new Promise((resolve) => setTimeout(resolve, settle));
  await page.screenshot({ path: file });
  page.off("console", listen);
  return [...complaints];
}

const VERDICT = {
  type: "object",
  properties: {
    sees: { type: "string" },
    score: { type: "integer" },
    missing: { type: "array", items: { type: "string" } },
    fixes: { type: "array", items: { type: "string" } },
  },
  required: ["sees", "score", "missing", "fixes"],
  additionalProperties: false,
};

async function look(file) {
  const image = (await sharp(file).resize(640, 640, { fit: "inside" }).png().toBuffer()).toString("base64");
  const reply = await chat({
    model: critic,
    format: VERDICT,
    options: { temperature: 0.2 },
    messages: [{
      role: "user",
      images: [image],
      content:
        `This image is one frame of a small animated computer drawing. It was meant to show: "${request}".\n` +
        `Answer in JSON. "sees": one plain sentence describing what is actually in the image — shapes, colors, where they are. ` +
        `Do not assume it shows what was meant. "score": 1 to 10 for how well it shows "${request}" (1 = unrelated or blank, 10 = unmistakable). ` +
        `"missing": the parts of "${request}" you cannot find in the image, as single nouns (for example head, arms, wheels). ` +
        `"fixes": up to three instructions, each naming ONE part, the basic shape to draw it with (circle, rectangle, line or triangle), its color, ` +
        `and where it goes in the picture (for example "draw the head as a tan circle near the top center, touching the body").`,
    }],
  });
  try {
    const verdict = JSON.parse(reply);
    return { sees: String(verdict.sees || ""), score: Math.max(1, Math.min(10, Number(verdict.score) || 1)), missing: (verdict.missing || []).slice(0, 6).map(String), fixes: (verdict.fixes || []).slice(0, 3).map(String) };
  } catch {
    return { sees: reply.slice(0, 200), score: 1, missing: [], fixes: [] };
  }
}

function notes(verdict, complaints, human) {
  const lines = [`Your program was run. It was meant to show: "${request}".`];
  lines.push(`What a viewer actually saw: ${verdict.sees} (match ${verdict.score}/10)`);
  if (verdict.missing.length) lines.push(`Missing parts: ${verdict.missing.join(", ")}. Add each one, with a comment naming it.`);
  if (complaints.length) lines.push(`KidLisp errors — these words do not exist, do not use them:\n${complaints.map((c) => `- ${c}`).join("\n")}`);
  // The critic's own "fixes" are printed for the person but not passed on:
  // a small vision model sees well and advises badly ("draw the skateboard as
  // an orange circle"), and the coder does exactly what it is told.
  if (human) lines.push(`MOST IMPORTANT — the person you are drawing for says: ${human}`);
  lines.push(mode === "parts"
    ? "Write the COMPLETE list again. Keep parts that were right. Move, resize or recolor the ones that were not, and add what is missing. Re-check that touching parts touch."
    : "Rewrite the COMPLETE program. Keep the parts that were right, fix the rest. Output only KidLisp.");
  return lines.join("\n");
}

const prompter = ask ? readline.createInterface({ input: process.stdin, output: process.stderr }) : null;

// In a borrowed browser, touch only a page that is already showing a piece
// from `base`. Other windows in it are somebody's, and are not attached to.
const ours = (target) => target.type() !== "page" || target.url().startsWith(base + "/");
const browser = cdp
  ? await puppeteer.connect({ browserURL: cdp, defaultViewport: null, targetFilter: ours, protocolTimeout: 60000 })
  : await puppeteer.launch({ headless: "new", args: ["--no-sandbox", "--mute-audio"], defaultViewport: { width: 512, height: 512 } });
const page = cdp ? (await browser.pages())[0] : await browser.newPage();
if (!page) {
  console.error(`No window showing ${base} in that browser — open one first (the AC app with --preview ${base}/prompt).`);
  process.exit(1);
}

const history = [];
try {
  for (let round = 1; round <= rounds; round++) {
    const started = Date.now();
    const written = await write();
    const code = written.code;
    const file = path.join(out, `round-${round}.png`);
    fs.writeFileSync(path.join(out, `round-${round}.lisp`), code + "\n");
    const complaints = await draw(page, code, file);
    const verdict = await look(file);
    history.push({ round, code, file, verdict, complaints });
    console.log(`\n── round ${round} · ${verdict.score}/10 · ${((Date.now() - started) / 1000).toFixed(0)}s`);
    if (written.layout) console.log(`   plan:  ${written.layout}`);
    console.log(code);
    console.log(`   sees:  ${verdict.sees}`);
    for (const complaint of complaints) console.log(`   error: ${complaint}`);
    if (verdict.missing.length) console.log(`   missing: ${verdict.missing.join(", ")}`);
    for (const fix of verdict.fixes) console.log(`   fix:   ${fix}`);
    if (round === rounds) break;
    let human = "";
    if (prompter) {
      human = (await prompter.question("\nyour note (enter to let it carry on, q to stop): ")).trim();
      if (human === "q") break;
      if (human) console.log(`   you:   ${human}`);
    } else if (verdict.score >= good) break;
    last = { code, plan: written.plan, feedback: notes(verdict, complaints, human) };
  }

  const best = history.reduce((a, b) => (b.verdict.score > a.verdict.score ? b : a));
  fs.writeFileSync(path.join(out, "best.lisp"), best.code + "\n");

  // One strip, left to right, so the rounds can be compared at a glance.
  const W = 400, H = 320;
  const tiles = await Promise.all(history.map((h) => sharp(h.file).resize(W, H, { fit: "fill" }).toBuffer()));
  await sharp({ create: { width: W * tiles.length, height: H, channels: 3, background: "#222" } })
    .composite(tiles.map((input, i) => ({ input, left: i * W, top: 0 })))
    .png().toFile(path.join(out, "rounds.png"));

  console.log(`\nscores by round: ${history.map((h) => h.verdict.score).join(" → ")}`);
  console.log(`best: round ${best.round} (${best.verdict.score}/10) → ${path.join(out, "best.lisp")}`);
  console.log(`strip: ${path.join(out, "rounds.png")}`);
  if (cdp) await draw(page, best.code, path.join(out, "best.png")); // leave the best one on screen
} finally {
  prompter?.close();
  if (cdp) browser.disconnect();
  else await browser.close();
}
