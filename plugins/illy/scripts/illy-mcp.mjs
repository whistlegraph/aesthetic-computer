#!/usr/bin/env node
// illy-mcp.mjs — provider-neutral illustration broker for AC marketing + pop.
// Node builtins only; JSON-RPC/MCP over newline-delimited stdio.

import { execFileSync } from "node:child_process";
import { createHash, randomUUID } from "node:crypto";
import {
  copyFileSync, existsSync, mkdirSync, readFileSync, readdirSync,
  renameSync, statSync, unlinkSync, writeFileSync,
} from "node:fs";
import { basename, dirname, extname, isAbsolute, join, resolve } from "node:path";
import { tmpdir } from "node:os";
import { fileURLToPath } from "node:url";
import * as readline from "node:readline";
import { OPENAI_ACCOUNTS, resolveCredentials } from "../../../toolchain/vault/credentials.mjs";

const ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "..");
const REPO = resolve(ROOT, "../..");
const PROVIDERS = JSON.parse(readFileSync(join(ROOT, "config/providers.json"), "utf8")).providers;
const PIPELINES = JSON.parse(readFileSync(join(ROOT, "config/pipelines.json"), "utf8")).pipelines;
const CONTRACTS = JSON.parse(readFileSync(join(ROOT, "config/contracts.json"), "utf8")).contracts;
const CHECKS = JSON.parse(readFileSync(join(ROOT, "config/checks.json"), "utf8")).passes;
const IMAGE_RE = /\.(png|jpe?g|webp|gif)$/i;

// `account` picks one of the extra OpenAI keys (OPENAI_ACCOUNTS, e.g. sosoft);
// "default" or empty is the ordinary OPENAI_API_KEY.
function envValue(name, account = "default") {
  if (name === "OPENAI_API_KEY" && account && account !== "default") {
    const suffix = OPENAI_ACCOUNTS[account];
    if (!suffix) throw new Error(`unknown OpenAI account: ${account} (try default, ${Object.keys(OPENAI_ACCOUNTS).join(", ")})`);
    return resolveCredentials(`openai:${account}`).values?.[`OPENAI_API_KEY_${suffix}`] || null;
  }
  const service = { OPENAI_API_KEY: "openai", FAL_KEY: "fal", OPENROUTER_API_KEY: "openrouter", FUSER_API_KEY: "fuser" }[name];
  return service ? resolveCredentials(service).values?.[name] || null : null;
}

function openaiAccount(args = {}) {
  const account = String(args.account || process.env.ILLY_OPENAI_ACCOUNT || "default").trim().toLowerCase();
  if (account !== "default" && !OPENAI_ACCOUNTS[account]) throw new Error(`unknown OpenAI account: ${account} (try default, ${Object.keys(OPENAI_ACCOUNTS).join(", ")})`);
  return account;
}

function slugify(value) {
  return String(value || "illy").toLowerCase().replace(/[^a-z0-9]+/g, "-").replace(/^-|-$/g, "") || "illy";
}

function mime(path) {
  const ext = extname(path).toLowerCase();
  return ext === ".jpg" || ext === ".jpeg" ? "image/jpeg" : ext === ".webp" ? "image/webp" : ext === ".gif" ? "image/gif" : "image/png";
}

function dataUri(path) {
  return `data:${mime(path)};base64,${readFileSync(path).toString("base64")}`;
}

function nested(obj, dotted) {
  return dotted.split(".").reduce((value, key) => value?.[/^\d+$/.test(key) ? Number(key) : key], obj);
}

function resolvePath(base, path) {
  return isAbsolute(path) ? resolve(path) : resolve(base, path);
}

function firstPromptFile(targetDir, pipeline) {
  if (pipeline.promptFile) {
    const path = join(targetDir, pipeline.promptFile);
    if (existsSync(path)) return path;
  }
  for (const pattern of pipeline.promptGlobs || []) {
    if (!pattern.includes("*")) {
      const path = join(targetDir, pattern);
      if (existsSync(path)) return path;
      continue;
    }
    const [prefix, suffix] = pattern.split("*");
    const match = readdirSync(targetDir).sort().find((name) => name.startsWith(prefix) && name.endsWith(suffix));
    if (match) return join(targetDir, match);
  }
  return null;
}

function collectRefs(targetDir, pipeline, requested = []) {
  const refs = requested.map((path) => resolvePath(targetDir, path));
  if (pipeline.refsDir) {
    const dir = join(targetDir, pipeline.refsDir);
    if (existsSync(dir)) {
      refs.push(...readdirSync(dir).filter((name) => IMAGE_RE.test(name)).sort().map((name) => join(dir, name)));
    }
  }
  return [...new Set(refs)].map((path) => resolve(path));
}

function supports(provider, model, mode, refCount) {
  const spec = PROVIDERS[provider]?.models?.[model];
  if (!spec || !spec.modes.includes(mode)) return false;
  return spec.maxReferences === undefined || refCount <= spec.maxReferences;
}

function selectProvider(pipeline, requested, modelRequested, mode, refCount, account = "default") {
  const credentialFor = (provider) => envValue(PROVIDERS[provider]?.credential, provider === "openai" ? account : "default");
  const candidates = requested && requested !== "auto" ? [requested] : pipeline.providerOrder;
  for (const provider of candidates) {
    const spec = PROVIDERS[provider];
    if (!spec) throw new Error(`unknown provider: ${provider}`);
    const preferred = modelRequested || pipeline.modelByProvider[provider];
    const model = supports(provider, preferred, mode, refCount)
      ? preferred
      : Object.keys(spec.models).find((candidate) => supports(provider, candidate, mode, refCount));
    if (!supports(provider, model, mode, refCount)) continue;
    if (credentialFor(provider)) return { provider, model };
  }
  const detail = candidates.map((p) => `${p}:${credentialFor(p) ? "credentialed" : "no credential"}`).join(", ");
  throw new Error(`no configured backend supports ${mode} with ${refCount} reference(s) (${detail})`);
}

function resolveContracts(pipeline, requested = []) {
  const extra = Array.isArray(requested) ? requested : String(requested || "").split(",").filter(Boolean);
  const ids = [...new Set(["physical-accuracy", ...(pipeline.contracts || []), ...extra])];
  for (const id of ids) if (!CONTRACTS[id]) throw new Error(`unknown contract: ${id}`);
  return {
    ids,
    prompt: ids.map((id) => (CONTRACTS[id].prompt || []).join("\n")).join("\n\n"),
  };
}

function validateRecordedContracts(requested = []) {
  const ids = Array.isArray(requested) ? requested : String(requested || "").split(",").filter(Boolean);
  for (const id of ids) if (!CONTRACTS[id]) throw new Error(`unknown contract: ${id}`);
  return [...new Set(ids)];
}

function buildPlan(args = {}) {
  const pipelineName = args.pipeline || "marketing";
  const pipelineFile = args.pipelineFile ? resolve(args.pipelineFile) : null;
  const custom = pipelineFile ? JSON.parse(readFileSync(pipelineFile, "utf8")) : null;
  const pipeline = custom?.pipeline || custom?.pipelines?.[pipelineName] || PIPELINES[pipelineName];
  if (!pipeline) throw new Error(`unknown pipeline: ${pipelineName}`);
  const targetDir = resolve(args.targetDir || process.cwd());
  if (!existsSync(targetDir) || !statSync(targetDir).isDirectory()) throw new Error(`targetDir not found: ${targetDir}`);
  const promptPath = args.promptFile ? resolvePath(targetDir, args.promptFile) : firstPromptFile(targetDir, pipeline);
  const briefPrompt = String(args.prompt || (promptPath && readFileSync(promptPath, "utf8")) || "").trim();
  // Optional research brief (e.g. fashion research.md) rides ahead of the prompt.
  const researchPath = pipeline.researchFile && existsSync(join(targetDir, pipeline.researchFile)) ? join(targetDir, pipeline.researchFile) : null;
  const creativePrompt = researchPath && briefPrompt ? `${readFileSync(researchPath, "utf8").trim()}\n\n${briefPrompt}` : briefPrompt;
  if (!creativePrompt) throw new Error("provide prompt or a target directory containing the pipeline prompt file");
  const contracts = resolveContracts(pipeline, args.contracts || []);
  const prompt = contracts.prompt ? `${creativePrompt}\n\n${contracts.prompt}` : creativePrompt;
  const refs = collectRefs(targetDir, pipeline, args.references || []);
  for (const ref of refs) if (!existsSync(ref)) throw new Error(`reference not found: ${ref}`);
  const mode = refs.length ? "edit" : "generate";
  const account = openaiAccount(args);
  const picked = selectProvider(pipeline, args.provider || "auto", args.model, mode, refs.length, account);
  const slug = slugify(args.slug || basename(targetDir));
  const variant = slugify(args.variant || pipeline.defaults?.variant || "v1");
  const outputTemplate = args.output || pipeline.outputTemplate;
  const output = resolvePath(targetDir, outputTemplate.replaceAll("{slug}", slug).replaceAll("{variant}", variant));
  const size = args.size || pipeline.defaults?.size || "1024x1024";
  const quality = args.quality || pipeline.defaults?.quality || "high";
  return {
    pipeline: pipelineName, pipelineFile, description: pipeline.description, targetDir,
    creativePrompt, prompt, promptPath, researchPath, contracts: contracts.ids,
    promptHash: createHash("sha256").update(prompt).digest("hex"), refs, mode,
    provider: picked.provider, model: picked.model, ...(picked.provider === "openai" ? { account } : {}),
    size, quality, slug, variant, output,
    stages: pipeline.stages, frame: pipeline.frame || null, force: args.force === true,
  };
}

async function fetchRetry(url, options, attempts = 4) {
  let error;
  for (let attempt = 1; attempt <= attempts; attempt++) {
    try {
      const res = await fetch(url, options);
      if (res.ok || (res.status < 500 && res.status !== 429)) return res;
      error = new Error(`HTTP ${res.status}: ${(await res.text()).slice(0, 400)}`);
    } catch (caught) { error = caught; }
    if (attempt < attempts) await new Promise((done) => setTimeout(done, 1500 * attempt));
  }
  throw error;
}

async function openaiGenerate(plan, destination) {
  const key = envValue("OPENAI_API_KEY", plan.account || "default");
  let res;
  if (plan.mode === "edit") {
    const form = new FormData();
    for (const [name, value] of Object.entries({ model: plan.model, prompt: plan.prompt, size: plan.size, quality: plan.quality, n: "1" })) form.append(name, value);
    for (const ref of plan.refs) form.append("image[]", new Blob([readFileSync(ref)], { type: mime(ref) }), basename(ref));
    res = await fetchRetry("https://api.openai.com/v1/images/edits", { method: "POST", headers: { Authorization: `Bearer ${key}` }, body: form, signal: AbortSignal.timeout(600000) });
  } else {
    res = await fetchRetry("https://api.openai.com/v1/images/generations", {
      method: "POST", headers: { Authorization: `Bearer ${key}`, "Content-Type": "application/json" },
      body: JSON.stringify({ model: plan.model, prompt: plan.prompt, size: plan.size, quality: plan.quality, n: 1 }), signal: AbortSignal.timeout(600000),
    });
  }
  if (!res.ok) throw new Error(`OpenAI ${res.status}: ${(await res.text()).slice(0, 600)}`);
  const result = await res.json();
  const image = result.data?.[0];
  if (image?.b64_json) writeFileSync(destination, Buffer.from(image.b64_json, "base64"));
  else if (image?.url) writeFileSync(destination, Buffer.from(await (await fetch(image.url)).arrayBuffer()));
  else throw new Error("OpenAI returned no image");
  return { requestId: result.id || null, usage: result.usage || null };
}

// Nearest declared ratio to a WxH size, for endpoints that take aspect_ratio.
function nearestRatio(width, height, ratios) {
  const want = Math.log(width / height);
  const gap = (ratio) => { const [w, h] = ratio.split(":").map(Number); return Math.abs(Math.log(w / h) - want); };
  return ratios.reduce((best, ratio) => (gap(ratio) < gap(best) ? ratio : best));
}

// A fal request body, built from the model's declared field mapping:
// `size` sends {width,height}, `aspectRatio` the nearest declared ratio,
// `reference` the first ref and `references` every ref as data URIs.
function falInput(plan, model) {
  const fields = model.input || {};
  const [width, height] = plan.size.split("x").map(Number);
  const input = { ...(model.defaults || { num_images: 1 }), [fields.prompt || "prompt"]: plan.prompt };
  if (fields.size) input[fields.size] = { width, height };
  if (fields.quality && plan.quality) input[fields.quality] = plan.quality;
  if (fields.aspectRatio) input[fields.aspectRatio] = nearestRatio(width, height, model.aspectRatios || ["1:1"]);
  if (fields.reference && plan.refs[0]) input[fields.reference] = dataUri(plan.refs[0]);
  if (fields.references && plan.refs.length) input[fields.references] = plan.refs.map(dataUri);
  return input;
}

async function falGenerate(plan, destination) {
  const key = envValue("FAL_KEY");
  const model = PROVIDERS.fal.models[plan.model];
  const input = falInput(plan, model);
  const auth = { Authorization: `Key ${key}`, "Content-Type": "application/json" };
  const queuePath = `${plan.output}.queue.json`;
  let queued = existsSync(queuePath) ? JSON.parse(readFileSync(queuePath, "utf8")) : null;
  if (!queued) {
    const submit = await fetchRetry(`https://queue.fal.run/${plan.model}`, { method: "POST", headers: auth, body: JSON.stringify(input), signal: AbortSignal.timeout(180000) });
    if (!submit.ok) throw new Error(`fal submit ${submit.status}: ${(await submit.text()).slice(0, 600)}`);
    queued = await submit.json();
    writeFileSync(queuePath, JSON.stringify(queued, null, 2));
  }
  let status = "";
  while (status !== "COMPLETED") {
    await new Promise((done) => setTimeout(done, 3000));
    const response = await fetch(queued.status_url, { headers: auth });
    const body = await response.json();
    status = body.status;
    if (status === "FAILED" || body.error) {
      if (existsSync(queuePath)) unlinkSync(queuePath);
      throw new Error(`fal generation failed: ${JSON.stringify(body).slice(0, 600)}`);
    }
  }
  const result = await (await fetch(queued.response_url, { headers: auth })).json();
  const url = nested(result, model.output);
  if (!url) throw new Error(`fal returned no image at ${model.output}`);
  const image = await fetch(url);
  if (!image.ok) throw new Error(`fal image download ${image.status}`);
  writeFileSync(destination, Buffer.from(await image.arrayBuffer()));
  unlinkSync(queuePath);
  return { requestId: queued.request_id || null, seed: result.seed ?? null };
}

async function openrouterGenerate(plan, destination) {
  const key = envValue("OPENROUTER_API_KEY");
  const [width, height] = plan.size.split("x").map(Number);
  const content = [
    { type: "text", text: `${plan.prompt}\n\nOutput one image, ${width}x${height} (${width > height ? "landscape" : width < height ? "portrait" : "square"}).` },
    ...plan.refs.map((ref) => ({ type: "image_url", image_url: { url: dataUri(ref) } })),
  ];
  const res = await fetchRetry("https://openrouter.ai/api/v1/chat/completions", {
    method: "POST", headers: { Authorization: `Bearer ${key}`, "Content-Type": "application/json" },
    body: JSON.stringify({ model: plan.model, modalities: ["image", "text"], messages: [{ role: "user", content }] }),
    signal: AbortSignal.timeout(600000),
  });
  if (!res.ok) throw new Error(`OpenRouter ${res.status}: ${(await res.text()).slice(0, 600)}`);
  const result = await res.json();
  const url = result.choices?.[0]?.message?.images?.[0]?.image_url?.url;
  if (!url) throw new Error(`OpenRouter returned no image: ${JSON.stringify(result).slice(0, 600)}`);
  const data = url.startsWith("data:") ? Buffer.from(url.split(",")[1], "base64") : Buffer.from(await (await fetch(url)).arrayBuffer());
  writeFileSync(destination, data);
  return { requestId: result.id || null, usage: result.usage || null };
}

// One call to the Fuser API: the tool name is the path, the key is a header.
// A refusal (no credits, plan, staff-only preview) comes back as its own words.
async function fuserCall(tool, args, method = "POST") {
  const query = method === "GET" ? `?${new URLSearchParams(args)}` : "";
  const res = await fetchRetry(`https://api.fuser.studio/v1/${tool}${query}`, {
    method, headers: { "x-api-key": envValue("FUSER_API_KEY"), "Content-Type": "application/json" },
    ...(method === "GET" ? {} : { body: JSON.stringify(args) }), signal: AbortSignal.timeout(120000),
  });
  if (!res.ok) throw new Error(`Fuser ${tool} ${res.status}: ${(await res.text()).slice(0, 600)}`);
  return res.json();
}

// The first media link anywhere in a node's outputs, whatever shape they take.
function firstUrl(value) {
  if (typeof value === "string") return /^https?:\/\//.test(value) ? value : null;
  if (value && typeof value === "object") for (const inner of Object.values(value)) { const url = firstUrl(inner); if (url) return url; }
  return null;
}

// Fuser is a node canvas, so one illy is one new canvas holding one generator
// node, run once. The canvas and run ids are kept beside the output until the
// image is down, with the idempotency keys that made them, so a retry after a
// dropped connection picks the same run up and is not charged twice.
async function fuserGenerate(plan, destination) {
  const model = PROVIDERS.fuser.models[plan.model];
  const fields = model.input || {};
  const queuePath = `${plan.output}.queue.json`;
  const save = (state) => { writeFileSync(queuePath, JSON.stringify(state, null, 2)); return state; };
  let queued = existsSync(queuePath) ? JSON.parse(readFileSync(queuePath, "utf8")) : null;
  if (queued?.promptHash !== plan.promptHash) queued = save({ promptHash: plan.promptHash, key: randomUUID() });
  if (!queued.canvasId) {
    const inputs = [{ id: fields.prompt || "prompt", value: plan.prompt }];
    if (fields.size) inputs.push({ id: fields.size, value: plan.size });
    const edit = await fuserCall("canvas_edit", {
      newCanvas: { name: `illy: ${basename(plan.output, extname(plan.output))}` }, idempotencyKey: `${queued.key}-edit`,
      diff: { nodes: [{ ref: "image", type: plan.model, label: "illy", inputs }], edges: [] },
    });
    if (!edit.canvasId) throw new Error(`Fuser canvas_edit returned no canvas: ${JSON.stringify(edit).slice(0, 400)}`);
    queued = save({ ...queued, canvasId: edit.canvasId });
  }
  if (!queued.runId) {
    const maxCredits = Number(process.env.ILLY_FUSER_MAX_CREDITS) || model.maxCredits || 50;
    const start = await fuserCall("run_start", { canvasId: queued.canvasId, maxCredits, idempotencyKey: `${queued.key}-run` });
    if (!start.runId) throw new Error(`Fuser refused the run (cap ${maxCredits} credits): ${JSON.stringify(start).slice(0, 600)}`);
    queued = save({ ...queued, runId: start.runId });
  }
  let run = { status: "running" };
  while (run.status === "running") run = await fuserCall("run_get", { canvasId: queued.canvasId, runId: queued.runId, waitSeconds: 10 }, "GET");
  if (run.status !== "completed") {
    unlinkSync(queuePath);
    throw new Error(`Fuser run ${run.status}: ${JSON.stringify(run).slice(0, 600)}`);
  }
  const url = firstUrl((run.nodes || []).map((node) => node.outputs));
  if (!url) throw new Error(`Fuser run finished with no image link: ${JSON.stringify(run.nodes).slice(0, 600)}`);
  const image = await fetch(url);
  if (!image.ok) throw new Error(`Fuser image download ${image.status}`);
  writeFileSync(destination, Buffer.from(await image.arrayBuffer()));
  unlinkSync(queuePath);
  return { requestId: queued.runId, canvasId: queued.canvasId, chargedCredits: run.chargedCredits ?? null };
}

const ADAPTERS = { openai: openaiGenerate, fal: falGenerate, openrouter: openrouterGenerate, fuser: fuserGenerate };

// Deterministic post stage: cover-crop the render to the pipeline's frame
// (e.g. 1080x1350 for an Instagram 4:5 post) beside the master.
function frameOutput(output, frame) {
  const framed = join(dirname(output), `${basename(output, extname(output))}-${frame.suffix || `${frame.width}x${frame.height}`}.jpg`);
  const { width: w, height: h } = frame;
  execFileSync("ffmpeg", ["-y", "-loglevel", "error", "-i", output,
    "-vf", `scale=${w}:${h}:force_original_aspect_ratio=increase:flags=lanczos,crop=${w}:${h}`,
    "-q:v", "2", framed]);
  return framed;
}

function archiveExisting(output) {
  if (!existsSync(output)) return null;
  const dir = join(dirname(output), "archive");
  mkdirSync(dir, { recursive: true });
  const stem = basename(output, extname(output));
  const stamp = new Date().toISOString().replace(/[:.]/g, "-");
  const archived = join(dir, `${stem}-${stamp}${extname(output)}`);
  renameSync(output, archived);
  const meta = `${output}.illy.json`;
  if (existsSync(meta)) renameSync(meta, `${archived}.illy.json`);
  return archived;
}

function writeProvenance(plan, extra = {}) {
  const meta = {
    schema: "illy/v1", createdAt: new Date().toISOString(), pipeline: plan.pipeline,
    provider: plan.provider, ...(plan.account ? { account: plan.account } : {}), model: plan.model, mode: plan.mode, size: plan.size,
    quality: plan.quality, output: plan.output, promptPath: plan.promptPath, researchPath: plan.researchPath || null,
    promptHash: plan.promptHash, references: plan.refs, contracts: plan.contracts || [],
    stages: plan.stages, ...extra,
  };
  writeFileSync(`${plan.output}.illy.json`, JSON.stringify(meta, null, 2) + "\n");
  return meta;
}

async function generate(args) {
  const plan = buildPlan(args);
  if (existsSync(plan.output) && !plan.force) return { status: "cached", plan, provenance: existsSync(`${plan.output}.illy.json`) ? `${plan.output}.illy.json` : null };
  mkdirSync(dirname(plan.output), { recursive: true });
  const pending = `${plan.output}.pending${extname(plan.output) || ".png"}`;
  if (existsSync(pending)) unlinkSync(pending);
  const started = Date.now();
  const result = await ADAPTERS[plan.provider](plan, pending);
  const archived = archiveExisting(plan.output);
  renameSync(pending, plan.output);
  const framed = plan.frame ? frameOutput(plan.output, plan.frame) : null;
  const meta = writeProvenance(plan, { durationSeconds: (Date.now() - started) / 1000, archived, framed, ...result, check: unverified(plan.output) });
  return { status: "generated", check: "UNVERIFIED: call illy_check on the output, inspect all three passes, then record them with illy_verdict before using the image.", plan, meta };
}

function record(args) {
  const output = resolve(args.output || "");
  if (!args.output || !existsSync(output)) throw new Error("output must name an existing image");
  const prompt = String(args.prompt || "").trim();
  if (!prompt) throw new Error("prompt is required");
  const contracts = validateRecordedContracts(args.contracts || []);
  const plan = {
    pipeline: args.pipeline || "custom", provider: args.provider || "codex-built-in",
    model: args.model || "undisclosed", mode: (args.references || []).length ? "edit" : "generate",
    size: args.size || null, quality: args.quality || null, output,
    promptPath: args.promptFile ? resolve(args.promptFile) : null,
    promptHash: createHash("sha256").update(prompt).digest("hex"),
    refs: (args.references || []).map((path) => resolve(path)), contracts,
    stages: ["external-generate", "provenance"],
  };
  return writeProvenance(plan, { note: args.note || "Recorded external/interactively generated illy.", check: unverified(output) });
}

// ── The baseline inference check ─────────────────────────────────────────
// A render is unverified until someone looks at it three times, once per pass
// in config/checks.json, and records a verdict for each. The server prepares
// the evidence (the render, four quadrant crops at native size, the prompt and
// the questions); it never certifies a pass itself. A verdict is bound to the
// image by its SHA-256, so a reroll is unverified again.
const sha256 = (path) => createHash("sha256").update(readFileSync(path)).digest("hex");
const unverified = (output) => ({ status: "unverified", imageSha256: sha256(output) });

function readMeta(output) {
  const path = `${output}.illy.json`;
  return existsSync(path) ? JSON.parse(readFileSync(path, "utf8")) : { schema: "illy/v1", output, note: "No provenance on file; checked as found." };
}

function checkState(output) {
  const check = readMeta(output).check;
  if (!check || check.imageSha256 !== sha256(output)) return "unverified";
  return check.status;
}

// The render at inspection size, then its four quadrants enlarged two times so
// small objects at the edges can be read. Falls back to the file as it is when
// ffmpeg is missing.
function evidence(output) {
  const dir = join(tmpdir(), `illy-check-${sha256(output).slice(0, 12)}`);
  mkdirSync(dir, { recursive: true });
  const shot = (name, filter) => {
    const path = join(dir, `${name}.jpg`);
    execFileSync("ffmpeg", ["-y", "-loglevel", "error", "-i", output, "-vf", filter, "-frames:v", "1", "-q:v", "3", path]);
    return { name, path };
  };
  try {
    const half = (x, y) => `crop=iw/2:ih/2:${x}:${y},scale=1024:-2:flags=lanczos`;
    return [
      shot("whole", "scale='min(1536,iw)':-2:flags=lanczos"),
      shot("top-left", half("0", "0")), shot("top-right", half("iw/2", "0")),
      shot("bottom-left", half("0", "ih/2")), shot("bottom-right", half("iw/2", "ih/2")),
    ];
  } catch { return [{ name: "whole", path: output }]; }
}

function check(args) {
  const output = resolve(args.output || "");
  if (!args.output || !existsSync(output)) throw new Error("output must name an existing image");
  const meta = readMeta(output);
  const prompt = args.prompt || (meta.promptPath && existsSync(meta.promptPath) ? readFileSync(meta.promptPath, "utf8").trim() : null);
  const shots = evidence(output);
  const rubric = Object.entries(CHECKS).map(([id, pass]) => `${pass.title}  (id: ${id})\n${pass.ask.map((line) => `  - ${line}`).join("\n")}`).join("\n\n");
  const text = [
    `ILLY CHECK: ${output}`,
    `STATUS: ${checkState(output).toUpperCase()}. Visual inference required; this tool does not certify a pass.`,
    `Images below, in order: ${shots.map((shot) => shot.name).join(", ")}.`,
    `Contracts: ${(meta.contracts || []).join(", ") || "none recorded"}`,
    prompt ? `PROMPT THE RENDER MUST SATISFY:\n${prompt}` : "No prompt on file: pass `prompt` so the render can be checked against what was asked.",
    `Look once per pass. Do not merge them.\n\n${rubric}`,
    "Then call illy_verdict with a verdict (pass or fail) and notes for every pass. Notes name what was looked at: each device and the face it shows, each count. Any fail means a reroll with one targeted prompt change, then a new check.",
  ].join("\n\n");
  return { _content: [{ type: "text", text }, ...shots.map((shot) => ({ type: "image", data: readFileSync(shot.path).toString("base64"), mimeType: mime(shot.path) }))] };
}

function verdict(args) {
  const output = resolve(args.output || "");
  if (!args.output || !existsSync(output)) throw new Error("output must name an existing image");
  const passes = {};
  for (const id of Object.keys(CHECKS)) {
    const given = args.passes?.[id];
    if (!given || !["pass", "fail"].includes(given.verdict)) throw new Error(`pass "${id}" needs verdict "pass" or "fail"`);
    if (!String(given.notes || "").trim()) throw new Error(`pass "${id}" needs notes saying what was inspected`);
    passes[id] = { verdict: given.verdict, notes: String(given.notes).trim() };
  }
  const failed = Object.keys(passes).filter((id) => passes[id].verdict === "fail");
  const meta = readMeta(output);
  meta.check = {
    status: failed.length ? "failed" : "passed", imageSha256: sha256(output), checkedAt: new Date().toISOString(),
    reviewer: args.reviewer || "visual-inference", passes,
  };
  writeFileSync(`${output}.illy.json`, JSON.stringify(meta, null, 2) + "\n");
  return { output, status: meta.check.status, failed, next: failed.length ? "Reroll with one targeted prompt change (force: true), then illy_check again." : "Verified for this exact file." };
}

const commonProperties = {
  pipeline: { type: "string", description: `Built-ins: ${Object.keys(PIPELINES).join(", ")}; custom names are allowed with pipelineFile.` },
  pipelineFile: { type: "string", description: "Optional JSON file containing {pipeline:{...}} or {pipelines:{name:{...}}}." }, targetDir: { type: "string" },
  prompt: { type: "string" }, promptFile: { type: "string" }, references: { type: "array", items: { type: "string" } },
  contracts: { type: "array", items: { type: "string" }, description: `Additional prompt contracts: ${Object.keys(CONTRACTS).join(", ")}. Pipeline contracts always apply.` },
  provider: { type: "string", description: "auto, openai, fal, openrouter, or fuser" },
  account: { type: "string", description: `OpenAI billing account: default or ${Object.keys(OPENAI_ACCOUNTS).join(", ")}. Defaults to ILLY_OPENAI_ACCOUNT, else default.` },
  model: { type: "string" }, output: { type: "string" },
  slug: { type: "string" }, variant: { type: "string" }, size: { type: "string" }, quality: { type: "string" }, force: { type: "boolean" },
};

const TOOLS = [
  { name: "illy_backends", description: "List configured illy providers/models, capabilities, and credential availability without exposing secrets.", inputSchema: { type: "object", properties: {} } },
  { name: "illy_pipelines", description: "List the marketing/pop illy pipeline presets and their stages.", inputSchema: { type: "object", properties: {} } },
  { name: "illy_contracts", description: "List shared prompt contracts enforced by Illy pipelines, including physical and extreme motion-ready requirements.", inputSchema: { type: "object", properties: {} } },
  { name: "illy_plan", description: "Resolve an illy request into a non-billing execution plan: creative prompt, applied contracts, effective prompt, refs, provider/model, stages, and output.", inputSchema: { type: "object", properties: commonProperties } },
  { name: "illy_generate", description: "Run a paid OpenAI, fal.ai, OpenRouter, or Fuser illy pipeline. Existing outputs are cached unless force=true; successful rerolls archive the prior take and write provenance.", inputSchema: { type: "object", properties: commonProperties } },
  { name: "illy_check", description: "Prepare the baseline inference check for a render: returns the image, four enlarged quadrant crops, the prompt it must satisfy and the three passes (inventory, orientation and facing, bodies and contact). Read-only apart from temp crops; never certifies a pass. Every illy_generate output is unverified until illy_verdict records all three.", inputSchema: { type: "object", properties: { output: { type: "string" }, prompt: { type: "string", description: "Only needed when the render has no prompt file on record." } }, required: ["output"] } },
  { name: "illy_verdict", description: "Record the three inspection verdicts for a render after illy_check, bound to the image's SHA-256 in its .illy.json. Each pass needs verdict pass|fail and notes naming what was inspected. Any fail marks the render failed.", inputSchema: { type: "object", properties: { output: { type: "string" }, reviewer: { type: "string" }, passes: { type: "object", description: `Keys: ${Object.keys(CHECKS).join(", ")}; each {verdict, notes}.` } }, required: ["output", "passes"] } },
  { name: "illy_record", description: "Write illy provenance for an image generated outside the MCP, including a Codex built-in image-tool render.", inputSchema: { type: "object", properties: { output: { type: "string" }, prompt: { type: "string" }, pipeline: { type: "string" }, provider: { type: "string" }, model: { type: "string" }, promptFile: { type: "string" }, references: { type: "array", items: { type: "string" } }, contracts: { type: "array", items: { type: "string" } }, size: { type: "string" }, quality: { type: "string" }, note: { type: "string" } }, required: ["output", "prompt"] } },
];

async function callTool(name, args = {}) {
  if (name === "illy_backends") return Object.fromEntries(Object.entries(PROVIDERS).map(([id, provider]) => [id, {
    label: provider.label, credential: provider.credential, available: !!envValue(provider.credential),
    ...(id === "openai" ? { accounts: Object.fromEntries(["default", ...Object.keys(OPENAI_ACCOUNTS)].map((a) => [a, !!envValue(provider.credential, a)])) } : {}),
    models: provider.models,
  }]));
  if (name === "illy_pipelines") return PIPELINES;
  if (name === "illy_contracts") return CONTRACTS;
  if (name === "illy_plan") return buildPlan(args);
  if (name === "illy_generate") return generate(args);
  if (name === "illy_record") return record(args);
  if (name === "illy_check") return check(args);
  if (name === "illy_verdict") return verdict(args);
  throw new Error(`unknown tool: ${name}`);
}

async function handle(message) {
  const { id, method, params } = message;
  try {
    if (method === "initialize") return { jsonrpc: "2.0", id, result: { protocolVersion: "2024-11-05", capabilities: { tools: {} }, serverInfo: { name: "illy", version: "0.4.0" } } };
    if (method === "initialized" || method === "notifications/initialized") return null;
    if (method === "ping") return { jsonrpc: "2.0", id, result: {} };
    if (method === "tools/list") return { jsonrpc: "2.0", id, result: { tools: TOOLS } };
    if (method === "tools/call") {
      const value = await callTool(params?.name, params?.arguments || {});
      return { jsonrpc: "2.0", id, result: { content: value?._content || [{ type: "text", text: JSON.stringify(value, null, 2) }] } };
    }
    return { jsonrpc: "2.0", id, error: { code: -32601, message: `method not found: ${method}` } };
  } catch (error) {
    return { jsonrpc: "2.0", id, result: { isError: true, content: [{ type: "text", text: String(error.message || error) }] } };
  }
}

const rl = readline.createInterface({ input: process.stdin, terminal: false });
rl.on("line", async (line) => {
  if (!line.trim()) return;
  try { const response = await handle(JSON.parse(line)); if (response) process.stdout.write(JSON.stringify(response) + "\n"); }
  catch (error) { process.stdout.write(JSON.stringify({ jsonrpc: "2.0", id: null, error: { code: -32700, message: error.message } }) + "\n"); }
});
console.error("🎨 illy MCP ready");
