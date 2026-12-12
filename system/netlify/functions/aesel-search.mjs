// Web search for Aesel, for admins.
//
// The search itself is toolchain/mcp/ac-web-search: the same handler the fleet
// runs as a loopback MCP, with the same input checks and the same Exa adapter.
// This is that handler behind an AC sign-in, so an admin's Aesel can search
// from a machine that has no daemon and no key of its own. Nobody else is
// served: each call goes out on AC's Exa account.
//
//   GET  → 200 {available: true} for an admin, 403 for anyone else
//   POST {tool: "ac_web_search" | "ac_web_fetch", arguments} → {text}

import { createHandler as createSearch } from "../../../toolchain/mcp/ac-web-search/server.mjs";

const TOOLS = ["ac_web_search", "ac_web_fetch"];

export function createHandler({ authorize, hasAdmin, search = createSearch({ getKey: () => process.env.EXA_API_KEY || "" }) }) {
  const reply = (statusCode, value) => ({ statusCode, headers: {
    "Content-Type": "application/json", "Cache-Control": "private, no-store",
  }, body: JSON.stringify(value) });
  return async (event) => {
    if (!["GET", "POST"].includes(event.httpMethod)) return reply(405, { error: "GET or POST" });
    if (!event.headers?.authorization) return reply(401, { error: "Sign in first." });
    let admin;
    try {
      const user = await authorize(event.headers);
      if (!user?.sub) return reply(401, { error: "Invalid sign-in" });
      admin = await hasAdmin(user);
    } catch { return reply(503, { error: "Could not check that sign-in." }); }
    if (!admin) return reply(403, { error: "Web search is for admins." });
    if (event.httpMethod === "GET") return reply(200, { available: true, tools: TOOLS });

    let body;
    try { body = JSON.parse(event.body); } catch { return reply(400, { error: "Malformed request." }); }
    if (!TOOLS.includes(body?.tool)) return reply(400, { error: `tool must be one of ${TOOLS.join(", ")}` });
    // The handler never throws and never names the key: a failed search comes
    // back as an error result with its own plain message.
    const { result } = await search({ jsonrpc: "2.0", id: 1, method: "tools/call", params: { name: body.tool, arguments: body.arguments ?? {} } });
    const text = result.content.map((part) => part.text).join("\n");
    return result.isError ? reply(502, { error: text }) : reply(200, { text });
  };
}

export const handler = async (event) => {
  const { authorize, hasAdmin } = await import("../../backend/authorization.mjs");
  return createHandler({ authorize, hasAdmin })(event);
};
