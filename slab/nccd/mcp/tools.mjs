// The forge tools, shared by the local server (server.mjs) and the hosted one
// (hosted.mjs). Each call takes `forge(path, method)`, already bound to one
// member's login, so neither server's credentials leak into the other.
export const str = { type: "string", minLength: 1, maxLength: 256 };
export const hours = { type: "integer", minimum: 1, maximum: 720 };
const repo = { ...str, pattern: "^[A-Za-z0-9_-][A-Za-z0-9._-]*/[A-Za-z0-9_-][A-Za-z0-9._-]*$" };

export function tool(name, description, properties = {}, required = [], readOnlyHint = true) {
  return { name, description, inputSchema: { type: "object", properties, required, additionalProperties: false }, annotations: { readOnlyHint } };
}

export const forgeTools = [
  tool("forge_repos", "Search repositories visible to your NCC Forgejo account, most recently updated first.", { query: str }),
  tool("forge_issues", "List recent issues and pull requests in one NCC repository.", { repo }, ["repo"]),
  tool("forge_readme", "Read a repository README on the default branch.", { repo }, ["repo"]),
  tool("forge_set_star", "Star or unstar a repository on your own NCC Forgejo account.", { repo, starred: { type: "boolean" } }, ["repo", "starred"], false),
];

export function validate(schema, args) {
  if (!args || typeof args !== "object" || Array.isArray(args) ||
      schema.required.some(k => !(k in args))) throw new Error("Missing tool arguments.");
  for (const [k, v] of Object.entries(args)) {
    const p = Object.hasOwn(schema.properties, k) && schema.properties[k];
    if (!p || (p.type === "integer" ? !Number.isInteger(v) || v < p.minimum || v > p.maximum : typeof v !== p.type) ||
        (p.type === "string" && (!v.trim() || v.length > 256 || (p.enum && !p.enum.includes(v)) || (p.pattern && !new RegExp(p.pattern).test(v))))) {
      throw new Error("Invalid tool argument.");
    }
  }
}

export async function repos(forge, query = "") {
  const result = await forge("repos/search?" + new URLSearchParams({ q: query, private: "true", sort: "updated", order: "desc", limit: "50" }));
  return result.data.map(r => ({ repo: r.full_name, url: r.html_url, updated: r.updated_at, description: r.description }));
}

/** Repositories updated since `since` (ms), the newest five with their latest commit. */
export async function recent(forge, since) {
  const fresh = (await repos(forge)).filter(r => Date.parse(r.updated) >= since);
  await Promise.all(fresh.slice(0, 5).map(async r => {
    try {
      const [commit] = await forge("repos/" + r.repo + "/commits?limit=1");
      r.latestCommit = commit ? { subject: commit.commit.message.split("\n")[0].slice(0, 300),
        date: commit.commit.committer.date, url: commit.html_url } : null;
    } catch (e) { r.latestCommit = { unavailable: e.message }; }
  }));
  return fresh;
}

export async function callForge(forge, name, a) {
  switch (name) {
    case "forge_repos": return repos(forge, a.query);
    case "forge_issues": {
      const rows = await forge("repos/" + a.repo + "/issues?state=all&limit=30&sort=recentupdate").catch(error => {
        if (error.message.endsWith("HTTP 403")) throw new Error("Forgejo denied issue access. Check repository permissions and the token’s read:issue scope.");
        throw error;
      });
      return rows.map(issue => ({ number: issue.number, title: issue.title, state: issue.state,
        kind: issue.pull_request ? "pull request" : "issue", updated: issue.updated_at, url: issue.html_url }));
    }
    case "forge_readme": {
      const doc = await forge("repos/" + a.repo + "/contents/README.md");
      if (doc.encoding !== "base64") throw new Error("Unsupported README encoding.");
      return { url: doc.html_url, text: Buffer.from(doc.content, "base64").toString().slice(0, 32000) };
    }
    case "forge_set_star":
      await forge("user/starred/" + a.repo, a.starred ? "PUT" : "DELETE");
      return { repo: a.repo, starred: a.starred };
  }
  throw new Error("Unknown NCCd tool.");
}
