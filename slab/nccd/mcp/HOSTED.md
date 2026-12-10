# nccd-mcp, hosted

**Offline since 2026-12-10.** `ssc app disable nccd-mcp` took it down and kept
its data on bones; `ssc app enable nccd-mcp` brings it back. It builds from
`jeffrey/nccd`, which is archived now that NCCd lives in the `nccd/` folder of
`jeffrey/aesthetic`. An archived repository still clones, so enabling it works
as before.

The forge and wiki tools of nccd-mcp, as a remote MCP server at
**https://nccd-mcp.nela.computer/mcp**. A member adds that address to an MCP
client (Claude, Claude Code, Cursor and others) and signs in with their club
account. They need no Mac and no app.

The Signal tools (`new` for circles, `transcript`) are not here. They read the
chat history that the Mac app keeps on a member's own Mac, and no member's
chats come to a club server. Use `server.mjs` beside the app for those.

## Tools

`status`, `new` (recently updated repositories only), `wiki_search`,
`forge_repos`, `forge_issues`, `forge_readme`, `forge_set_star`. The forge
tools are the same code as the local server's (`tools.mjs`).

## Sign-in

1. The MCP client registers itself (RFC 7591) and starts an OAuth sign-in with
   PKCE.
2. This server shows its own approval page: which client, and where it returns
   to. A proxy with one upstream client id must ask, or any registered client
   could ride a member's earlier Forgejo approval. A cookie ties the rest of the
   sign-in to the browser that approved it.
3. Forgejo sign-in, as the "NCCd MCP" OAuth app.
4. Wiki sign-in. The wiki takes dynamic registration, so the server registers
   itself the first time. If the member refuses this step, the forge tools
   still work.
5. The client gets a code, then an access token (8 hours) and a refresh token
   (30 days, rotated on use).

Upstream tokens are kept in `$NCCD_MCP_DATA/store.json`, encrypted with
AES-256-GCM under a key made from `NCCD_MCP_SECRET`. Our own tokens are kept
only as hashes.

Forgejo 17 issues full-access OAuth tokens unless the instance turns on
additional grant scopes. The server asks for `read:user write:user
read:repository read:issue` either way, and it only calls what its tools need.

## Settings

| Variable | |
| --- | --- |
| `NCCD_MCP_URL` | the public address, `https://nccd-mcp.nela.computer` |
| `NCCD_FORGE_CLIENT_ID` | the Forgejo OAuth app's client id |
| `NCCD_FORGE_CLIENT_SECRET` | its secret (secret) |
| `NCCD_MCP_SECRET` | the store key (secret) |
| `NCCD_FORGE_URL`, `NCCD_WIKI_URL` | default to the club's forge and wiki |
| `NCCD_MCP_DATA`, `PORT` | `/app/data` and `3000` in the image |

## Test

```sh
node --test slab/nccd/mcp/hosted.test.mjs
```

The test runs the whole sign-in against a fake Forgejo and a fake wiki.

## Deploy

It is a Dust Deploy app on the Stone Soup Cluster. `docker-compose.yml` at
the top of the repository builds `mcp/Dockerfile`.

1. On git.nela.computer, open Settings, then Applications, and make an OAuth2
   application named `NCCd MCP`, with the redirect URI
   `https://nccd-mcp.nela.computer/callback/forge`. Keep "Confidential client"
   on.
2. On puff, as root, put the two secrets in
   `/opt/ssc-data/secrets/nccd-mcp.env` (never in git):

   ```sh
   NCCD_FORGE_CLIENT_SECRET=…
   NCCD_MCP_SECRET=…   # openssl rand -base64 32
   ```

3. Register the app: `ssc app new`. Name `nccd-mcp`, domain
   `nccd-mcp.nela.computer`, repository
   `ssh://git@git.nela.computer:2222/jeffrey/nccd.git`, container port `3000`,
   health path `/health`, data path `/app/data`.
4. Set the plain settings: `ssc app config nccd-mcp --env
   NCCD_MCP_URL=https://nccd-mcp.nela.computer --env NCCD_FORGE_CLIENT_ID=…`.
5. Ship a change: push to the repository, then `ssc app update nccd-mcp`.
