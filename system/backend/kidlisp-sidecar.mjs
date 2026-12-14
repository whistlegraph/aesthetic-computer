// Thin HTTP client for the kidlisp Datomic sidecar.
// Used by system/netlify/functions/store-kidlisp.mjs behind the
// KIDLISP_DATOMIC feature flag (default off — see that file).
//
// The sidecar exposes a clean Datomic-native API; this module does not
// reshape responses. The caller is responsible for mapping sidecar
// shapes to the external Mongo-era response shape that existing clients
// depend on.
//
// Env:
//   DATOMIC_SIDECAR_URL            default http://127.0.0.1:8891
//   DATOMIC_SIDECAR_CLIENT_SECRET  required when KIDLISP_DATOMIC=on

const URL_BASE = () =>
  process.env.DATOMIC_SIDECAR_URL || "http://127.0.0.1:8891";

function headers() {
  const s = process.env.DATOMIC_SIDECAR_CLIENT_SECRET;
  if (!s) throw new Error("DATOMIC_SIDECAR_CLIENT_SECRET not set");
  return { "content-type": "application/json", "x-sidecar-secret": s };
}

// A single-piece read that has not answered in this long is a hung sidecar,
// not a slow one (lists and stats may legitimately take longer; unbounded).
// Without a bound, the caller waits out silo's own 15 s proxy timeout — long
// enough for a piece load (and an oven thumbnail) to give up on a blank frame.
const READ_TIMEOUT_MS = Number(process.env.DATOMIC_SIDECAR_READ_TIMEOUT_MS) || 4000;

async function req(method, path, body, { timeoutMs } = {}) {
  const res = await fetch(`${URL_BASE()}${path}`, {
    method,
    headers: headers(),
    body: body != null ? JSON.stringify(body) : undefined,
    signal: timeoutMs ? AbortSignal.timeout(timeoutMs) : undefined,
  });
  const text = await res.text();
  let json = null;
  try { json = text ? JSON.parse(text) : null; } catch { /* not JSON */ }
  return { ok: res.ok, status: res.status, body: json ?? text };
}

export const sidecar = {
  // ── public API surface used by store-kidlisp.mjs ──

  async lookupByHash(hash) {
    const r = await req("GET", `/kidlisp/hash/${encodeURIComponent(hash)}`);
    if (r.status === 404) return null;
    if (!r.ok) throw new Error(`sidecar lookupByHash failed: ${r.status}`);
    return r.body;
  },

  async lookupByCode(code) {
    const r = await req("GET", `/kidlisp/${encodeURIComponent(code)}`, null, { timeoutMs: READ_TIMEOUT_MS });
    if (r.status === 404) return null;
    if (!r.ok) throw new Error(`sidecar lookupByCode failed: ${r.status}`);
    return r.body;
  },

  async batchLookup(codes) {
    const r = await req("POST", `/kidlisp/lookup`, { codes });
    if (!r.ok) throw new Error(`sidecar batchLookup failed: ${r.status}`);
    return r.body;
  },

  async listCodes({ limit, sort, since, author } = {}) {
    const qs = new URLSearchParams();
    if (author) qs.set("author", author);
    if (limit) qs.set("limit", String(limit));
    if (sort)  qs.set("sort", sort);
    if (since) qs.set("since", since);
    const r = await req("GET", `/kidlisp?${qs.toString()}`);
    if (!r.ok) throw new Error(`sidecar listCodes failed: ${r.status}`);
    return r.body;
  },

  async statsFunctions({ limit } = {}) {
    const qs = new URLSearchParams();
    if (limit) qs.set("limit", String(limit));
    const r = await req("GET", `/kidlisp/stats/functions?${qs.toString()}`);
    if (!r.ok) throw new Error(`sidecar statsFunctions failed: ${r.status}`);
    return r.body;
  },

  // Create-or-find. Body fields:
  //   source, hash, code, user_sub?, forked_from?, when?, hits?
  // Returns { code, cached }.
  async create(piece) {
    const r = await req("POST", "/kidlisp", piece);
    if (!r.ok) throw new Error(`sidecar create failed: ${r.status} ${r.body}`);
    return r.body;
  },

  async recordMint(code, keep) {
    const r = await req("POST", `/kidlisp/${encodeURIComponent(code)}/mint`, keep);
    if (!r.ok) throw new Error(`sidecar recordMint failed: ${r.status}`);
    return r.body;
  },

  async setTezosState(code, state) {
    const r = await req("POST", `/kidlisp/${encodeURIComponent(code)}/tezos-state`, state);
    if (!r.ok) throw new Error(`sidecar setTezosState failed: ${r.status}`);
    return r.body;
  },

  async setPendingRebake(code, rebake) {
    const r = await req("POST", `/kidlisp/${encodeURIComponent(code)}/pending-rebake`, rebake);
    if (!r.ok) throw new Error(`sidecar setPendingRebake failed: ${r.status}`);
    return r.body;
  },

  async setIpfsMedia(code, media) {
    const r = await req("POST", `/kidlisp/${encodeURIComponent(code)}/ipfs-media`, media);
    if (!r.ok) throw new Error(`sidecar setIpfsMedia failed: ${r.status}`);
    return r.body;
  },

  async setAtprotoRkey(code, rkey) {
    const r = await req("POST", `/kidlisp/${encodeURIComponent(code)}/atproto-rkey`, { rkey });
    if (!r.ok) throw new Error(`sidecar setAtprotoRkey failed: ${r.status}`);
    return r.body;
  },

  async lineage(code) {
    const r = await req("GET", `/kidlisp/${encodeURIComponent(code)}/lineage`);
    if (r.status === 404) return null;
    if (!r.ok) throw new Error(`sidecar lineage failed: ${r.status}`);
    return r.body;
  },

  // AST (v2): replace-all. `nodes` is the flat list from
  // system/backend/kidlisp-ast.mjs extractAst(). Atomic retract + assert
  // on the sidecar side.
  async setAst(code, nodes) {
    const r = await req("POST", `/kidlisp/${encodeURIComponent(code)}/ast`, { nodes });
    if (!r.ok) throw new Error(`sidecar setAst failed: ${r.status}`);
    return r.body;
  },

  async getAst(code) {
    const r = await req("GET", `/kidlisp/${encodeURIComponent(code)}/ast`);
    if (r.status === 404) return null;
    if (!r.ok) throw new Error(`sidecar getAst failed: ${r.status}`);
    return r.body;
  },

  async piecesUsingOp(op, limit = 50) {
    const qs = new URLSearchParams({ op, limit: String(limit) });
    const r = await req("GET", `/kidlisp/structural/pieces-using?${qs.toString()}`);
    if (!r.ok) throw new Error(`sidecar piecesUsingOp failed: ${r.status}`);
    return r.body;
  },

  // Account deletion (backend/account-deletion.mjs): deletes and excises
  // the listed pieces, strips the author from the rest, and excises the
  // user entity so its history is gone too.
  async eraseUser({ sub, deleteCodes = [], anonymizeCodes = [] }) {
    const r = await req("POST", "/kidlisp/user/erase", {
      sub,
      delete_codes: deleteCodes,
      anonymize_codes: anonymizeCodes,
    });
    if (!r.ok) throw new Error(`sidecar eraseUser failed: ${r.status}`);
    return r.body;
  },

  // Retracts anonymous pieces nothing depends on (no author, keeps, Tezos
  // state, parent or children). Returns {erased: [codes], skipped: {code: why}}.
  async eraseOrphans(codes) {
    const r = await req("POST", "/kidlisp/orphans/erase", { codes });
    if (!r.ok) throw new Error(`sidecar eraseOrphans failed: ${r.status}`);
    return r.body;
  },
};

// Feature flag helper — read once per request since Netlify functions
// reuse the module across invocations.
export function kidlispDatomicEnabled() {
  return process.env.KIDLISP_DATOMIC === "on";
}
