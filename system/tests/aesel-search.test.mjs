import test from "node:test";
import assert from "node:assert/strict";
import { createHandler } from "../netlify/functions/aesel-search.mjs";
import { createHandler as createSearch } from "../../toolchain/mcp/ac-web-search/server.mjs";

const KEY = "exa-secret-key";
const signedIn = { httpMethod: "GET", headers: { authorization: "Bearer x" } };
const post = (tool, args) => ({ httpMethod: "POST", headers: { authorization: "Bearer x" }, body: JSON.stringify({ tool, arguments: args }) });
// The real search handler over a provider that records what it was asked.
function setup({ admin, fail = null }) {
  const asked = [];
  const backend = ({ apiKey }) => ({
    search: async (args) => { asked.push({ apiKey, args }); if (fail) throw new Error(fail); return { content: [{ type: "text", text: "example.com — a result" }] }; },
    fetch: async (args) => { asked.push({ apiKey, args }); return { content: [{ type: "text", text: "page text" }] }; },
  });
  const handler = createHandler({ authorize: async () => ({ sub: "u" }), hasAdmin: async () => admin,
    search: createSearch({ getKey: () => KEY, backend }) });
  return { handler, asked };
}

test("an admin is offered search and gets results", async () => {
  const { handler, asked } = setup({ admin: true });
  assert.equal((await handler(signedIn)).statusCode, 200);
  const found = await handler(post("ac_web_search", { query: "kidlisp" }));
  assert.equal(found.statusCode, 200);
  assert.equal(JSON.parse(found.body).text, "example.com — a result");
  assert.equal(asked[0].args.query, "kidlisp");
  assert.equal(asked[0].apiKey, KEY);
});

test("anyone else is refused before any search is made", async () => {
  const { handler, asked } = setup({ admin: false });
  assert.equal((await handler(signedIn)).statusCode, 403);
  assert.equal((await handler(post("ac_web_search", { query: "kidlisp" }))).statusCode, 403);
  assert.equal((await handler({ httpMethod: "GET", headers: {} })).statusCode, 401);
  assert.equal(asked.length, 0);
});

test("a failing provider is an error reply, and the key appears nowhere", async () => {
  const { handler } = setup({ admin: true, fail: "Exa request timed out." });
  const failed = await handler(post("ac_web_search", { query: "kidlisp" }));
  assert.equal(failed.statusCode, 502);
  assert.equal(JSON.parse(failed.body).error, "Exa request timed out.");
  const all = [failed, await setup({ admin: true }).handler(post("ac_web_search", { query: "q" })), await setup({ admin: true }).handler(signedIn)];
  for (const reply of all) assert.equal(JSON.stringify(reply).includes(KEY), false);
});

test("only the two search tools, with the MCP's own input checks", async () => {
  const { handler, asked } = setup({ admin: true });
  assert.equal((await handler(post("ac_web_search_status", {}))).statusCode, 400);
  assert.equal((await handler(post("ac_web_fetch", { urls: ["http://127.0.0.1/secret"] }))).statusCode, 502);
  assert.equal((await handler(post("ac_web_fetch", { urls: ["https://example.com/"] }))).statusCode, 200);
  assert.equal(asked.length, 1);
});
