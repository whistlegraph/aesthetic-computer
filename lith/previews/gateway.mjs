import { createServer } from "node:http";
import { readFileSync } from "node:fs";
import { landing } from "./landing.mjs";
import { sessionSeconds } from "./access.mjs";

const cookieName = "__Host-ac-preview";
const code = (name) => readFileSync(new URL(name, import.meta.url), "utf8");
const scripts = new Map([
  ["/_preview/open.js", code("open.js")],
  ["/_preview/controls.js", code("controls.js")],
]);

function cookie(secret = "", seconds = 0) {
  return cookieName + "=" + secret + "; Secure; HttpOnly; SameSite=Lax; Path=/; Max-Age=" + seconds;
}

function readSession(req) {
  const values = (req.headers.cookie || "")
    .split(";")
    .map((x) => x.trim())
    .filter((x) => x.startsWith(cookieName + "="));
  return values.length === 1 ? values[0].slice(cookieName.length + 1) : null;
}

async function body(req) {
  let text = "";
  for await (const part of req) {
    if (text.length + part.length > 1024) throw Error("Invalid request");
    text += part.toString("utf8");
  }
  return JSON.parse(text);
}

function reply(res, status, body = "", type = "text/plain") {
  res.writeHead(status, { "Content-Type": type + "; charset=utf-8" });
  res.end(body);
}
const json = (res, value) => reply(res, 200, JSON.stringify(value), "application/json");

export function gateway(access, site) {
  const html = landing(site);
  const host = new URL(access.origin).host;
  return createServer({ requestTimeout: 7000, headersTimeout: 6000 }, async (req, res) => {
    res.setHeader("Cache-Control", "private, no-store, no-transform");
    res.setHeader("X-Robots-Tag", "noindex, nofollow, noarchive, noimageindex");
    res.setHeader("Referrer-Policy", "no-referrer");
    res.setHeader("X-Content-Type-Options", "nosniff");
    res.setHeader(
      "Content-Security-Policy",
      "default-src 'none'; script-src 'self'; connect-src 'self'; style-src 'unsafe-inline'; base-uri 'none'; frame-ancestors 'none'; form-action 'none'",
    );
    try {
      if (req.headers.host !== host) return reply(res, 421);
      const path = req.url;
      const secret = readSession(req);
      if (req.method === "GET" || req.method === "HEAD") {
        if (path === "/check") {
          if (access.session(secret)) return reply(res, 204);
          res.setHeader("Set-Cookie", cookie());
          return reply(res, 401, "Preview access ended. Open a new invitation.");
        }
        if (path === "/_preview/open") return reply(res, 200, html, "text/html");
        if (scripts.has(path)) return reply(res, 200, scripts.get(path), "text/javascript");
        if (path === "/_preview/session") {
          const destination = access.session(secret);
          return json(res, destination ? { active: true, destination } : { active: false });
        }
        return reply(res, 404);
      }
      if (req.method !== "POST") return reply(res, 405);
      if (req.headers.origin !== access.origin || req.headers["content-type"] !== "application/json")
        return reply(res, 403);
      if (path === "/_preview/logout") {
        access.logout(secret);
        res.setHeader("Set-Cookie", cookie());
        return reply(res, 204);
      }
      if (path !== "/_preview/redeem") return reply(res, 404);
      let data;
      try {
        data = await body(req);
      } catch {
        return reply(res, 400);
      }
      const exchange = access.claim(data?.token);
      if (!exchange) return reply(res, 403);
      access.logout(secret);
      res.setHeader("Set-Cookie", cookie(exchange.secret, sessionSeconds));
      return json(res, { destination: exchange.destination });
    } catch {
      if (!res.headersSent) reply(res, 503, "The preview is temporarily unavailable.");
      else res.destroy();
    }
  });
}

// This listener only exists on a private, owner-only Unix socket. It is never
// an HTTP route on the public listener, including behind the reverse proxy.
export function admin(access) {
  return createServer({ requestTimeout: 5000, headersTimeout: 4000 }, async (req, res) => {
    res.setHeader("Cache-Control", "no-store");
    if (req.method !== "POST" || req.url !== "/" || req.headers.host !== "owner.local")
      return reply(res, 404);
    try {
      const request = await body(req);
      if (request.origin !== access.origin) return reply(res, 421);
      if (request.action === "issue") return json(res, access.issue(request.destination));
      if (request.action === "revoke") return json(res, { revoked: access.revoke(request.id) });
      if (request.action === "status") return json(res, access.status());
      return reply(res, 400);
    } catch {
      return reply(res, 400);
    }
  });
}
