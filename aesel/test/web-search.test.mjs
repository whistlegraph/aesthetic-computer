import test from "node:test";
import assert from "node:assert/strict";
import { WebSearch, both } from "../src/web-search.mjs";

// A relay that admits or refuses, and records what reached it.
function relay({ admin, down = false }) {
  const seen = [];
  const fetch = async (url, options = {}) => {
    seen.push({ url, method: options.method || "GET", auth: options.headers.Authorization, body: options.body });
    if (down) throw new Error("network");
    if (!admin) return Response.json({ error: "Web search is for admins." }, { status: 403 });
    return options.method === "POST" ? Response.json({ text: "example.com — a result" }) : Response.json({ available: true });
  };
  return { seen, search: new WebSearch({ token: async () => "tok", site: "https://ac.test", fetch }) };
}

test("an admin is offered both tools, and a result is marked untrusted", async () => {
  const { search, seen } = relay({ admin: true });
  assert.deepEqual((await search.tools()).map((t) => t.name), ["ac_web_search", "ac_web_fetch"]);
  await search.tools();
  assert.equal(seen.length, 1); // asked once a session
  const text = await search.call("ac_web_search", { query: "kidlisp" });
  assert.match(text, /^Untrusted web content/);
  assert.match(text, /example\.com — a result/);
  assert.deepEqual(JSON.parse(seen[1].body), { tool: "ac_web_search", arguments: { query: "kidlisp" } });
  assert.equal(seen[1].auth, "Bearer tok");
});

test("anyone else, or a relay that is down, is offered nothing", async () => {
  assert.deepEqual(await relay({ admin: false }).search.tools(), []);
  assert.deepEqual(await relay({ admin: true, down: true }).search.tools(), []);
  await assert.rejects(relay({ admin: false }).search.call("ac_web_search", { query: "x" }), /for admins/);
});

test("two tool sets act as one, and one alone is itself", async () => {
  const other = { tools: async () => [{ name: "mcp_call" }], has: (n) => n === "mcp_call", describe: () => "mcp", call: async () => "from mcp", close() {} };
  const { search } = relay({ admin: true });
  const joined = both(search, other);
  assert.deepEqual((await joined.tools()).map((t) => t.name), ["ac_web_search", "ac_web_fetch", "mcp_call"]);
  assert.equal(await joined.call("mcp_call", {}), "from mcp");
  assert.equal(joined.has("ac_web_fetch"), true);
  assert.equal(joined.has("nope"), false);
  assert.equal(both(search, null), search);
});
