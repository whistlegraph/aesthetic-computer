// openai-server.mjs — Aesel's own agent loop on OpenAI, with the person's own
// OpenAI key. The same loop as `open` (AcServer, its workspace tools and
// approvals); only the wire differs, translated in openai-wire.mjs.
import { AcServer } from "./ac-server.mjs";
import { OPENAI_KEY_MISSING, openAIKey } from "./open-key.mjs";
import { proLoop } from "./open-server.mjs";
import { DEFAULT_OPENAI_MODEL, OPENAI_MODELS } from "./open-models.mjs";
import { OPENAI_RESPONSES, openaiFetch } from "./openai-wire.mjs";

export class OpenAIServer extends AcServer {
  constructor({ pro = false, apiKey = openAIKey(), model = DEFAULT_OPENAI_MODEL, fetch = globalThis.fetch.bind(globalThis), maxOutputTokens = 0, ...options } = {}) {
    if (!apiKey) throw new Error(OPENAI_KEY_MISSING);
    super({
      ...options,
      model: model || DEFAULT_OPENAI_MODEL,
      provider: "openai",
      endpoint: OPENAI_RESPONSES,
      apiKey,
      fetch: openaiFetch(fetch, { maxOutputTokens }),
      models: OPENAI_MODELS,
      fallbackModel: DEFAULT_OPENAI_MODEL,
      ...proLoop({ pro, cwd: options.cwd }),
      jev: null,
    });
  }
}
