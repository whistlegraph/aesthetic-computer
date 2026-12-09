# Xbox: two doors

There are two ways to reach Xbox from here. They don't overlap.

## The console: Device Portal (`xbox/tools/live.mjs`)

The home Series X in Developer Mode, on the LAN. Credentials live in the vault
(`aesthetic-computer-vault/xbox/device-portal.env`) and never leave the tool.

```bash
node xbox/tools/live.mjs status           # what's installed and running
node xbox/tools/live.mjs hot-deploy F.js  # swap the live JS, no restart
node xbox/tools/live.mjs logs 40          # tail the app log
node xbox/tools/live.mjs screenshot out.png
node xbox/tools/ac-remote.mjs             # Mac keyboard + mouse → console
```

Oskiewar's canonical source does not go through here. Release it with
`npm run oskiewar:deploy` (see `OSKIEWAR-RELEASE.md`).

## The account: XBOX CLI (`xbox`, github.com/xbox/cli)

Partner Center, XBOX services and PlayFab: games, sandboxes, test accounts,
playtests, achievements. It does not touch the console.

- Install: `brew install xbox/tap/cli`. Sign in once with `xbox auth login`, in a
  browser, as the studio Microsoft account, then `xbox seller list` and
  `xbox context set seller-id <id>`.
- Before running `xbox`, run `xbox --skill` and follow it.
- Pass `--no-input --output json-compact` on every call except `xbox auth login`.
- Ask before any change that can't be undone: creating a game, sandbox or
  relying party, or publishing to RETAIL.
