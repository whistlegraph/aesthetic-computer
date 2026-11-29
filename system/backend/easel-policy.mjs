// Explicit hosted selections. Every model is billed in braincells: at twice
// what OpenRouter reports it cost, or at the model's fixed rate when the
// provider reports no cost (easel-paid-credits.mjs). The older entries stay
// because installed clients still ask for them by name.
import {imageInputBound} from './easel-input-images.mjs';
export const EASEL_MODELS = {
  "deepseek/deepseek-v4.1-flash-1017": { label: "DeepSeek V4.1 Flash 1017" },
  "deepseek/deepseek-v4.1-flash": { label: "DeepSeek V4.1 Flash" },
  "deepseek/deepseek-v4-pro": { label: "DeepSeek V4 Pro" },
  "moonshotai/kimi-k3": { label: "Kimi K3" },
  "qwen/qwen3.7-plus": { label: "Qwen 3.7 Plus" },
  "minimax/minimax-m3": { label: "MiniMax M3" },
  "z-ai/glm-5.3-flash": { label: "GLM 5.3 Flash" },
  "openai/gpt-5.6-luna": { label: "Luna" },
  "anthropic/claude-opus-5": { label: "Opus (premium)" },
  "anthropic/claude-sonnet-5.5": { label: "Claude Sonnet 5.5" },
  "anthropic/claude-opus-5.5": { label: "Claude Opus 5.5" },
  // On trial (aesel/bin/route-trial.mjs, 2026-11-27): priced under Sonnet,
  // offered by no picker until a trial says what they deliver.
  "anthropic/claude-haiku-5.5": { label: "Claude Haiku 5.5 (trial)" },
  "openai/gpt-6.1-terra": { label: "GPT 6.1 Terra (trial)" },
  "qwen/qwen4-max": { label: "Qwen4 Max (trial)" },
  // On trial, 2026-11-29: Google's open weights, a tenth of Flash's price.
  "google/gemma-4-31b-it": { label: "Gemma 4 31B (trial)" },
  "google/gemma-4-26b-a4b-it": { label: "Gemma 4 26B (trial)" },
  "z-ai/glm-4.6": { label: "glm" },
  "qwen/qwen3-coder": { label: "qwen" },
  "deepseek/deepseek-chat-v3.1": { label: "deepseek" },
  "anthropic/claude-sonnet-4.6": { label: "sonnet (premium)" },
  "openai/gpt-5.4": { label: "gpt (premium)" },
};
// Claude models bought straight from Anthropic, on AC's API credits, whenever
// ANTHROPIC_CREDITS_KEY is set; OpenRouter serves them otherwise. Only models
// with list prices in easel-paid-credits.mjs, because the bill is computed
// from tokens: Anthropic reports no cost.
export const ANTHROPIC_DIRECT = {
  "anthropic/claude-sonnet-5.5": "claude-sonnet-5-5",
  "anthropic/claude-opus-5.5": "claude-opus-5-5",
};
// Anthropic's own thinking controls, measured 2026-10-26: these models refuse
// {type:"enabled"} (adaptive replaces it) and {type:"disabled"}. Sonnet turns
// thinking off with "between_tools"; Opus has no off, so the lowest effort
// stands in. OpenRouter's `reasoning.effort` becomes output_config.effort.
const DIRECT_EFFORT = { none: "low", minimal: "low", low: "low", medium: "medium", high: "high" };
export function anthropicThinking(model, { thinking, reasoning } = {}) {
  const out = {};
  const effort = DIRECT_EFFORT[reasoning?.effort];
  if (effort) out.output_config = { effort };
  if (thinking?.type === "enabled") out.thinking = { type: "adaptive" };
  if (thinking?.type === "disabled") {
    if (model === "anthropic/claude-sonnet-5.5") out.thinking = { type: "between_tools" };
    else out.output_config = { effort: "low" };
  }
  return out;
}
// October 17 update to the Flash family selected in the September trials.
export const DEFAULT_EASEL_MODEL = "deepseek/deepseek-v4.1-flash-1017";
// What a request gets when it does not say, and the most it may ask for. A
// workspace turn writes whole files, so the ceiling is the client's 32,000;
// the braincell hold grows with it, so a long answer is paid for up front.
export const DEFAULT_MAX_TOKENS = 8192;
export const HOSTED_MAX_TOKENS = 32000;

export function inferenceRequest(body) {
  if (!body || typeof body !== "object" || Array.isArray(body)) throw new Error("Expected an inference request object.");
  const model = body.model === undefined ? DEFAULT_EASEL_MODEL : body.model;
  if (typeof model !== "string" || !Object.hasOwn(EASEL_MODELS, model)) throw new Error("Unsupported model. Select a model from /model.");
  const wanted = body.max_tokens === undefined ? DEFAULT_MAX_TOKENS : body.max_tokens;
  if (!Number.isSafeInteger(wanted) || wanted < 1) throw new Error("max_tokens must be a positive integer.");
  if (!Array.isArray(body.messages) || body.messages.length === 0) throw new Error("At least one message is required.");
  imageInputBound(body);
  return { model, maxTokens: Math.min(wanted, HOSTED_MAX_TOKENS), reasoning: reasoningRequest(body.reasoning), thinking: thinkingRequest(body.thinking) };
}

// Anthropic's own `thinking` field. Measured 2026-10-01: on OpenRouter's
// messages endpoint this is the one shape DeepSeek v4.1 flash honors —
// {type:"disabled"} drops its thinking to zero where every `reasoning`
// form above left thousands of hidden tokens.
export function thinkingRequest(thinking) {
  if (thinking === undefined || thinking === null) return null;
  if (typeof thinking !== "object" || Array.isArray(thinking)) throw new Error("thinking must be an object.");
  if (thinking.type === "disabled") return { type: "disabled" };
  if (thinking.type === "enabled") {
    const budget = thinking.budget_tokens;
    if (!Number.isSafeInteger(budget) || budget < 1024 || budget > HOSTED_MAX_TOKENS) throw new Error("thinking.budget_tokens must be an integer from 1024 up to the hosted ceiling.");
    return { type: "enabled", budget_tokens: budget };
  }
  throw new Error("thinking.type must be enabled or disabled.");
}

// OpenRouter's `reasoning` object, forwarded only in the shapes its docs name.
// A surface that paints the piece as it streams asks for {effort:"none"}:
// hidden thinking is paid for, counts against max_tokens, and shows nothing.
const REASONING_EFFORTS = new Set(["none", "minimal", "low", "medium", "high"]);
export function reasoningRequest(reasoning) {
  if (reasoning === undefined || reasoning === null) return null;
  if (typeof reasoning !== "object" || Array.isArray(reasoning)) throw new Error("reasoning must be an object.");
  const out = {};
  if (reasoning.effort !== undefined) {
    if (!REASONING_EFFORTS.has(reasoning.effort)) throw new Error("reasoning.effort must be none, minimal, low, medium or high.");
    out.effort = reasoning.effort;
  }
  if (reasoning.max_tokens !== undefined) {
    if (!Number.isSafeInteger(reasoning.max_tokens) || reasoning.max_tokens < 0 || reasoning.max_tokens > HOSTED_MAX_TOKENS) throw new Error("reasoning.max_tokens must be a non-negative integer.");
    out.max_tokens = reasoning.max_tokens;
  }
  for (const flag of ["enabled", "exclude"]) {
    if (reasoning[flag] === undefined) continue;
    if (typeof reasoning[flag] !== "boolean") throw new Error(`reasoning.${flag} must be a boolean.`);
    out[flag] = reasoning[flag];
  }
  return Object.keys(out).length ? out : null;
}

export function inferenceBudgetFailure(budget, handle) {
  if (!budget || budget.unknown || !Number.isFinite(budget.remaining) || !Number.isFinite(budget.budget) || budget.budget <= 0) {
    return { statusCode: 503, message: "Hosted inference cannot verify your remaining allowance. Try again shortly." };
  }
  if (budget.exhausted || budget.remaining <= 0) {
    return { statusCode: 429, message: `@${handle} has used today's free braincells (${budget.used}/${budget.budget}). They reset at midnight UTC.` };
  }
  return null;
}
