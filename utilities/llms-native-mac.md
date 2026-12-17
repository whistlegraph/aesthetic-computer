## Native Mac app: agent doors

The Aesthetic Computer Mac app is a web view with no debugging port. Its
owner's agent drives it with three verbs: `info` (address, title, size and
which ways in are open), `eval` (the body of an async JavaScript function,
run in the page; `return` what is wanted) and `shot` (a PNG of the window).
Both ways are switches in the app's Agents menu. A page reads which are open
from `window.acAgent` (`door`, `relay`, `verbs`, `docs`; an `ac:agent` event
on change). It holds no secret.

- Door: the app listens on 127.0.0.1 only. Port and secret are in a card
  readable by its user alone: `~/.ac-claude-in.json`, or for the Mac App
  Store build `~/Library/Containers/aesthetic.computer/Data/.ac-claude-in.json`.
  Send `Authorization: Bearer <secret>` and no `Origin`: `GET /info`,
  `POST /eval` (body: the JavaScript), `GET /shot`. Works with no network.
  On by default outside the store build.
- Relay: for an agent that cannot reach the Mac. Off until the owner turns
  it on. Open `wss://session-server.aesthetic.computer/agent-door` and send
  `{"type":"door:hello","content":{"role":"agent","token":"<the owner's AC access token>"}}`.
  The reply `door:ready` lists that same user's apps and no one else's. Ask
  with `{"type":"door:ask","content":{"id":1,"to":"<app id>","verb":"eval","js":"…","at":<ms now>,"mac":"<hex>"}}`
  where `mac` is HMAC-SHA256, keyed with the app's relay key (Agents › Copy
  Relay Key, given to the agent by the owner), over `verb + "\n" + at + "\n" + js`.
  The answer is `door:answer` with `ok` and `value`, `error`, or `png`
  (base64). JavaScript is limited to 64 KB, an answer to 12 MB.
- Client: [acin-app.mjs](https://github.com/whistlegraph/aesthetic-computer/blob/main/toolchain/mcp/acin-app.mjs) does both.

Neither way is public access: the door needs the Mac's own user, the relay
needs the owner's token and the owner's key.
