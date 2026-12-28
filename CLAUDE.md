# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository. It is kept deliberately short (target: under 200 lines); domain detail lives in on-demand files noted throughout — read those when working in their area.

## Execution Environment

Read `ENVIRONMENT.md` and resolve the active environment before applying
editor-specific instructions from any score. Claude Terminal on macOS uses its
local shell directly; Emacs MCP/fishy instructions apply only when the active
environment is `emacs`.

## Project Overview

Aesthetic Computer (AC) is a mobile-first runtime and social network for creative computing. It's designed as a musical instrument-like interface where users discover memorizable paths through commands and published "pieces" (interactive programs). The system supports both JavaScript (.mjs) and KidLisp (.lisp) pieces.

## Agent Memory (Local-First)

When @jeffrey is working, Claude hook events are written to a local encrypted memory store first.

- **Hook**: `.claude/settings.json` → `UserPromptSubmit` → `node memory/hook.mjs`
- **Git hook**: `.githooks/post-commit` → commit log + Codex import + remote flush
- **Local store**: `~/.ac-agent-memory` (overridable via `AGENT_MEMORY_HOME`); AES-256-GCM; redacted before indexing/sync
- **CLI**: `node memory/cli.mjs` (`list`, `remember`, `checkpoint`, `doctor`, `profile`, `flush-remote`); Codex import via `node memory/codex-sync.mjs`
- Remote writes are optional and disabled by default (`AGENT_MEMORY_REMOTE_ENABLED=true` + `AGENT_MEMORY_REMOTE_URL=...` to enable). `remember` continuity is lineage (`remembered_from`), not session takeover.

## AestheticAnts & Score.md

Automated maintenance system ("AA"). Main score: `SCORE.md`; ant mindset/rules: `ants/mindset-and-rules.md`. Read both before contributing.

**Important:** Do not modify `ants/mindset-and-rules.md` unless you are the queen (@jeffrey).

## The Hand (Code Style)

`HAND.md` at the repo root is the code-style guide — companion to `papers/VOICE.md` (prose). Read it before writing or carving core code. Key idea: leaves (pieces) stay small and can be loop-generated; the foundational libs are the instrument and want knowability over raw terseness. The active "rehandify" campaign and its guardrails live at the bottom of that file.

## The Screen (Piece Layout)

`SCREEN.md` at the repo root governs how a piece *draws* — the corner-label zone the system reserves at `(6, 6)`, `reframed` layout, `ui.Button` + `pens()` multitouch, killing held voices in `leave`. Read it before drawing a piece. HAND covers how the code reads; this covers where the pixels go.

## The Game (Genre)

`GAMES.md` at the repo root is the games decree: a game is a genre of piece, a piece whose playing ends in a result. It names what every game keeps: `genre: "game"` in `meta()`, a line on the roll (`lib/games.mjs`), `result()` for a win or loss, and the tables plays and results are written to. Read it before writing a game; `games` lists the roll.

## STE (Procedure Docs)

`STE.md` holds the AC subset of ASD-STE100 Simplified Technical English. Use it for procedures, help and reference pages (`docs/ste/`). Essays and papers still follow `papers/VOICE.md`. Check with `npm run ste -- FILE.md` (`--strict` fails on findings).

## Development Commands

### Running the Development Environment

```bash
npm run aesthetic         # Run all servers (site, session, edge, stripe) — primary dev command (alias: npm run ac)
npm run site              # Main dev server (port 8888)
npm run server:session    # Session backend (port 8889)
npm run stripe            # Stripe webhook listener
```

### Testing

```bash
npm test                  # All tests
npm run test:kidlisp      # KidLisp tests (watch; :direct for no watch)
npm run test:perf         # Performance tests (:chrome, :lighthouse variants)
```

### Health Check (Doctor)

Stack-wide preflight before debugging — tells you *which* layer is sick:

```bash
npm run doctor            # full sweep; -- --local / -- --prod / -- --strict
```

Stopped dev servers read as ⚠️ (advisory); only prod site + CDN are critical. Add checks in the `CHECKS` array of `toolchain/doctor.mjs` (dependency-free).

### Pieces, Sessions, Assets

```bash
npm run new piece-name "Description"   # New piece from blank.mjs template
npm run session:alive                  # List active session backends
npm run server:session:logs ID         # Logs for a session (session:reset ID to terminate)
npm run session:publish                # Deploy session server
npm run assets:sync:down               # Sync assets from DO Spaces (:up to push)
```

### AC Native OS (fedac/native/)

**Routine OTA releases are built remotely on the oven, and you must ask for them.** Landing fedac/native/ changes on `origin/main` builds nothing — the oven's native git poller ships disabled (`NATIVE_POLL_INTERVAL_MS` defaults to 0), so pushing and waiting means the published OTA silently stays stale. Run `ac-os oven` to release.

```bash
ac-os oven          # Trigger remote OTA build for HEAD
ac-os oven status   # Show oven queue + recent builds
ac-os oven watch    # Tail active build logs (SSE)
ac-os oven cancel   # Cancel active oven job
```

**Use `ac-os oven` for OTA releases — not `ac-os upload`.** `ac-os upload` is a local-build-and-push fallback that requires a clean tree and has historically auto-stashed uncommitted work in ways that strand changes.

Local-only commands (rarely needed): `ac-os build` (binary → initramfs → kernel), `ac-os flash`, `ac-os upload`, `ac-os flash+upload`.

**Critical:** `ac-os upload` always does a full rebuild before uploading. The kernel embeds the git hash and build name at compile time (`AC_GIT_HASH`, `AC_BUILD_NAME` in the Makefile). Uploading without rebuilding would serve a stale kernel with the wrong version string.

### Notation

- **compushloy** - always commit, push, and deploy. Land the changes on the
  intended deployment branch, deploy from that branch, and verify production
  serves the pushed revision — by comparing bytes, not status codes.
  **A commit on `main` that touches `system/`, `lith/` or `shared/` already
  pushes and deploys itself** in the background (`.githooks/post-commit`);
  run `ac-deploy --wait` to follow that deploy and get its verdict.
  **Deploy lith with `ac-deploy`** (`slab/bin/ac-deploy`, on PATH): it
  refuses unless git says you are @jeffrey, or the machine is signed in to AC
  as @jeffrey (`ac-login`), and you can reach the knot, refuses
  if local `main` is unpushed, always deploys `main`, then checks the served
  `.commit-ref` against what it shipped.
  `ac-deploy --verify` does only the check. It is a maintainer command —
  never an Aesel or piece-publishing step.
  **A private-product change alone ships with `ac-deploy products`:** it
  packs the vault's pushed main onto the core lith already runs, restarts
  lith and purges the edge in under a minute, with no core reset or npm
  installs. Use the full `ac-deploy` when core changed too.
  **A change to rax's pages alone ships with `ac-deploy rax`** (add
  `--reload blueberry,here` to reload the Mac app there): it puts the changed
  `rax/` files on lith, purges their addresses and checks the served bytes in
  seconds, restarting nothing. It refuses when `system/`, `lith/`, `shared/`
  or a file of the rax process itself (`rax/server.mjs` and what it imports)
  changed; use the full `ac-deploy` then.
  **Aesel releases separately: `ac-deploy aesel`.** A lith deploy no longer
  packs Aesel. Bump `aesel/package.json`, push, then `ac-deploy aesel` packs
  `aesel/` from the knot's `main` in a scratch directory on lith, swaps in
  `aesel.tar.gz` and `aesel.json` (manifest last) without moving lith's
  checkout, and verifies the served version and tarball hash.
  **If the change touches oskiewar, the release is part of the word**, not a
  second errand. For the game itself (files under `xbox/live`, served as
  oskiewar.com) run `npm run oskiewar:web`: it stamps the build, ships
  `xbox/live` straight onto lith, purges the zone and verifies the served
  bytes in under a minute, touching no other product. Run
  `npm run oskiewar:deploy` only when native shells or shared public assets
  moved. The unified command carries the
  lot: it stamps `buildVersion` to match the commit count and reburns the
  hash-bound social preview (both used to be manual steps the release refused
  without), runs `fish lith/deploy.fish`, and then reconciles web, iOS and
  Xbox, verifying the production bytes against the source hash. Report the
  channel table. A devkit that is switched off comes back `offline` rather than
  `failed` and is not a problem — `blocked: []` is the line that says nothing
  went wrong. Catch a sleeping console up later with
  `npm run oskiewar:reconcile`.
  <br>*`oskieploy` was the old word for the oskiewar half. It is deprecated:
  one word covers the whole job, because splitting them is how a release ends
  up pushed but never stamped.*
  <br>Run `lith/deploy.fish` with `DEPLOY_BRANCH=main` from anywhere that is
  not itself on `main` — it takes its target from the *current* branch, so a
  worktree or feature branch makes it verify an `origin/<branch>` that does not
  exist and exit 1. `npm run oskiewar:deploy` reports that only as
  `"detail": "fish exited 1"`.
- **comswizzle** - compushloy for a checkout other sessions are editing too:
  `comswizzle -m "msg" path path:LINE path:FROM-TO` commits only those
  files, or only the hunks touching those lines, from a private index.
  It restamps `?v=` import hashes and rebuilds the disk worker from the
  committed sources, then lets the post-commit hook push and deploy in the
  background and returns. Add `--wait`, or run `ac-deploy --wait <sha>`
  later: it returns once production serves that commit or a later one, so
  stacked commits never wait on each other. `--dry` shows the commit.
- **sticky the X** - on a macOS host, run `node toolchain/macos/sticky.mjs` on X — translucent, larger-text Stickies note sized to fit and centered. See `toolchain/macos/README.md`.
- **Slack files** - attach screenshots and files with the Slack MCP `files_upload` tool (channel `#name` or ID, optional `thread_ts`), added by `toolchain/mcp/slack-proxy.mjs`. CLI: `node toolchain/mcp/slack-upload.mjs --channel C… --file F [--thread TS]`.

## Architecture

### Core Components

1. **Boot** (`system/public/aesthetic.computer/boot.mjs`) — entry point; loads BIOS, service-worker module caching, WebSocket module loader for hot reload, boot telemetry to `/api/boot-log`.
2. **BIOS** (`system/public/aesthetic.computer/bios.mjs`) — main runtime coordinator; piece lifecycle, API surface, routing/navigation.
3. **Disk** (`system/public/aesthetic.computer/lib/disk.mjs`) — large (~572KB) core API for pieces: graphics primitives, audio, input, UI. All pieces talk to AC through the Disk API.
4. **Module loader** (`system/public/aesthetic.computer/module-loader.mjs`) — WebSocket dynamic loading; hot reload in dev; prefetches common modules.

### Pieces

All pieces live in `system/public/aesthetic.computer/disks/` (`.mjs` and `.lisp`). **The authoring guide — lifecycle functions, API surface, event patterns, multiplayer dual-channel, UI components, publishing — is `system/public/aesthetic.computer/disks/CLAUDE.md`** (loads automatically when working there). Canonical multiplayer reference: `squash.mjs`.

### Servers and Services

1. **System Server** (`system/` + `lith/`) — production is **lith**: Express + Caddy monolith on a DigitalOcean VPS (`lith.aesthetic.computer`), deployed with `fish lith/deploy.fish`, pulling from the tangled knot `git@knot.aesthetic.computer:aesthetic.computer/core`. Netlify is no longer the host. Dev: `npm run site` (port 8888). Backend function handlers live in `system/netlify/functions/` — path is historical; lith's Express adapts each file as a route, so keep adding endpoints there.
2. **Session Server** (`session-server/`) — per-session backend via Jamsocket; Geckos.io WebSocket+UDP for chat, multiplayer, real-time state; Redis for sync.
3. **Feed Server** (`dp1-feed/`) — Cloudflare Worker for activity feeds, deployed separately.

### KidLisp

Minimal Lisp dialect for generative art (118 built-ins across 12 categories). **Comprehensive docs: `kidlisp/README.md`.** Evaluator: `system/public/aesthetic.computer/lib/kidlisp.mjs`; storage API: `system/netlify/functions/store-kidlisp.mjs`; tools in `kidlisp/tools/` (`./kidlisp/tools/source-tree.mjs $cow`, `get-source.mjs $piece-code`; dev server must be running).

### Data Storage

**MongoDB** (users, handles, chat, moods) · **Redis** (session state) · **Firebase** (auth, messaging) · **DO Spaces** (asset CDN).

### Routing and URLs

Pieces are URL-addressable: `aesthetic.computer/piece-name`, words `piece-name~a~b` (a `~` is a space: the prompt line `piece-name a b`), options `piece-name:opt`, user pieces `@handle/piece-name`, QR via `share piece-name`. Address features this way, not with `?query` strings; see `SCORE.md`.

## Development Workflow

- **Codespaces**: server at `https://{CODESPACE_NAME}-8888.app.github.dev` (`echo $CODESPACE_NAME`).
- **Hot reload**: piece changes reflect on save via the module loader; WebSocket status shows in the boot canvas; use `channel custom-name` for multi-device testing.

## Important Directories

- `system/public/aesthetic.computer/disks/` - All pieces (+ authoring guide CLAUDE.md)
- `system/public/aesthetic.computer/lib/` - Shared libraries
- `system/netlify/functions/` - Serverless backend functions (served by lith)
- `session-server/` - Real-time session backend
- `shared/` - Code shared between system and session servers
- `kidlisp/` - KidLisp docs and tools
- `spec/` - Jasmine tests for KidLisp
- `ants/` - AestheticAnts automated maintenance
- `aesel/` - Aesel, the terminal coding harness (`a`, `ac`); `cd aesel && ./install.sh`

## Notes

- `.mjs` ES modules throughout
- When making changes, consult `ants/mindset-and-rules.md` for the ant operating philosophy
