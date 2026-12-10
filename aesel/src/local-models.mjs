// local-models.mjs — the model servers Aesel can find on this computer, where
// each answers, and what it has loaded. Kept apart from local-server.mjs so
// the provider menu can ask without loading the agent loop.
export const LOCAL_SERVERS = Object.freeze({
  ollama: { name: "Ollama", base: "http://127.0.0.1:11434", env: "AESEL_OLLAMA_URL", get: "ollama.com" },
  lmstudio: { name: "LM Studio", base: "http://127.0.0.1:1234", env: "AESEL_LMSTUDIO_URL", get: "lmstudio.ai" },
  llamacpp: { name: "llama.cpp", base: "http://127.0.0.1:8080", env: "AESEL_LLAMACPP_URL", get: "llama-server" },
});
export const LOCAL_IDS = Object.keys(LOCAL_SERVERS);

// Where a server answers: its AESEL_*_URL, Ollama's own OLLAMA_HOST (which
// may be a bare host:port, or 0.0.0.0, the address it listens on rather than
// one to call), or the port it uses out of the box.
export function localBase(id, env = process.env) {
  const server = LOCAL_SERVERS[id];
  if (!server) throw new Error(`Not a local model server: ${id}`);
  let base = env[server.env] || (id === "ollama" && env.OLLAMA_HOST) || server.base;
  if (!/^https?:\/\//.test(base)) base = `http://${base}`;
  return base.replace("://0.0.0.0", "://127.0.0.1").replace(/\/+$/, "").replace(/\/v1$/, "");
}

// The models a server has, as catalog rows ({model, displayName}); throws
// when nothing answers, which is how Aesel knows the server is not running.
export async function localModels(id, { env = process.env, fetch = globalThis.fetch, timeout = 1200 } = {}) {
  const response = await fetch(`${localBase(id, env)}/v1/models`, { signal: AbortSignal.timeout(timeout) });
  if (!response.ok) throw new Error(`${LOCAL_SERVERS[id].name} answered ${response.status}`);
  const body = await response.json();
  return (body.data || body.models || []).map((row) => String(row.id || row.name || row.model || "")).filter(Boolean)
    .map((model) => ({ model, displayName: model }));
}
