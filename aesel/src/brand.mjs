// brand.mjs — each engine and model family in its maker's own colours, with a
// mark, for wherever Aesel names one: the status line, the provider menu, the
// door's table of engines. A brand is {mark, ink} or {mark, chip}: ink is the
// maker's colour for the word; chip is OpenAI's black and white, the word in
// white on black, which reads on a light page and a dark one alike.

export const BRANDS = Object.freeze({
  ac: { mark: "🧠", ink: [216, 92, 158] }, // Aesthetic.Computer's pink; it pays in braincells
  claude: { mark: "🦀", ink: [217, 119, 87] }, // Claude's orange
  openai: { mark: "🔳", chip: true }, // OpenAI's black and white
  open: { mark: "🔀", ink: [100, 103, 242] }, // OpenRouter's indigo
  ollama: { mark: "🦙", chip: true }, // Ollama's black and white llama
  lmstudio: { mark: "🧪", ink: [130, 110, 245] },
  llamacpp: { mark: "🦙", ink: [255, 135, 50] },
  local: { mark: "🦙", ink: [214, 214, 214] },
  keys: { mark: "🔑", ink: [230, 190, 90] },
  deepseek: { ink: [77, 107, 254] },
  google: { ink: [66, 133, 244] },
  qwen: { ink: [97, 92, 237] },
  meta: { ink: [6, 104, 225] },
  mistral: { ink: [250, 82, 15] },
  xai: { chip: true },
});

// Engines by id: Codex is OpenAI's.
const ENGINE_BRAND = { ac: "ac", claude: "claude", codex: "openai", openai: "openai", open: "open", ollama: "ollama", lmstudio: "lmstudio", llamacpp: "llamacpp", local: "local", keys: "keys" };
export const engineBrand = (id) => BRANDS[ENGINE_BRAND[id]] || null;

// A model's maker, from its name or id (OpenRouter's "vendor/model" included).
const FAMILIES = [
  [/claude|fable|opus|sonnet|haiku|anthropic/i, "claude"],
  [/\bgpt|\bo[1-9]\b|codex|openai/i, "openai"],
  [/deepseek/i, "deepseek"],
  [/gemini|gemma|google/i, "google"],
  [/qwen/i, "qwen"],
  [/llama|meta-/i, "meta"],
  [/mistral|devstral|codestral|magistral/i, "mistral"],
  [/grok|x-ai|xai/i, "xai"],
];
export function modelBrand(name) {
  const text = String(name || "");
  const found = FAMILIES.find(([pattern]) => pattern.test(text));
  return found ? BRANDS[found[1]] : null;
}
