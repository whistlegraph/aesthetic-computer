// local-server.mjs — Aesel's own loop on a model running on this computer.
//
// Ollama, LM Studio and llama.cpp's llama-server each answer the Anthropic
// Messages API at /v1/messages, which is what AcServer speaks, so this is the
// same loop as `open` pointed at localhost: no key, no account, and nothing
// leaves the machine but what the tools themselves send. Each server lists
// what it has loaded at /v1/models (the OpenAI shape, {data: [{id}]}).
import { AcServer } from "./ac-server.mjs";
import { proLoop } from "./open-server.mjs";
import { LOCAL_SERVERS, localBase, localModels } from "./local-models.mjs";
export { LOCAL_IDS, LOCAL_SERVERS, localBase, localModels } from "./local-models.mjs";

export class LocalServer extends AcServer {
  constructor({ server = "ollama", pro = false, model = "", env = process.env, ...options } = {}) {
    const { name } = LOCAL_SERVERS[server];
    if (!model) throw new Error(`${name} has no model to run: pull one (ollama pull qwen3), or load one in ${name}, then pick it from the provider menu.`);
    super({
      ...options,
      model,
      provider: server,
      endpoint: `${localBase(server, env)}/v1/messages`,
      // The servers ask for no key; the header is there because the loop always sends one.
      apiKey: "local",
      models: {},
      fallbackModel: model,
      ...proLoop({ pro, cwd: options.cwd }),
      jev: null,
    });
    this.server = server;
  }
}

// The engine class for one server. With no model named, the first one the
// server lists, so `/backend ollama` works with whatever is pulled.
export async function localEngine(server) {
  const first = (await localModels(server).catch(() => []))[0]?.model || "";
  return class extends LocalServer {
    constructor(options = {}) { super({ ...options, server, model: options.model || first }); }
  };
}
