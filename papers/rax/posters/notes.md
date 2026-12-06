# Rax inputs and outputs: what was consulted

Poster source: `rax-io.tex` (XeLaTeX, 36 x 24 in landscape, one sheet).
Built 2026-12-06. Not committed, not published.

## Papers stack

- `papers/SCORE.md`: the `/papers` request contract, style files, Tables, Building.
- `papers/AESTHETIC-EYE.md`: the gate and the manifest.
- `papers/arxiv-plork/plork.tex`: fonts and the AC palette.
- `papers/ac-paper-layout.sty`, `papers/ac-paper-table.sty`: the house table (`actable`) is used for both tables, with a dark tint.

## Rax sources

All read with `git show refs/remotes/origin/main:rax/<file>` at `76325659c5`. The working tree's `rax/` was not used.

| File | Used for |
| --- | --- |
| `INPUT.md` (The Rax Input Decree '26) | pad, keys, glass tables; hold times; numbers; movement tricks; boards |
| `manual.mjs` | controls table, microphone, agents, wings, trampoline, spectator text |
| `view.mjs` | `LEGEND` rows, `ACTION_COLORS` (the colour of each action on the sheet) |
| `highlight.mjs` | `THEME` (code colours), `BUTTONS` (A, B, X, Y and grey badges), key-cap fill |
| `controller.mjs` | `HOLD_MS`, `TRIGGER_BREAK`, `TRIGGER_RESET`, stickless profiles |
| `net.mjs` | `command()` fields, `reconcile`, `interpolate` |
| `match.mjs` | `snapshot()` fields, `INPUT_BATCH = 12` |
| `world.mjs` | `HZ = 60`, `PROTOCOL = 'rax-6'`, `MAX_PLAYERS = 16` |
| `server.mjs` | HTTP routes, websocket paths, message types received and sent |
| `client.mjs` | message types sent and received, punch, Enter, headset entry |
| `agent.mjs`, `README.md` | `window.rax`, `#rax-mirror` |
| `footwork.mjs`, `trick-hud.mjs`, `wings.mjs` | what chains; `FOOTWORK` numbers; `hopChain: 1` |
| `skateboard.mjs`, `bike.mjs` | `TRICKS` names; `Side Dash`, `180`, `360` |
| `rumble.mjs`, `sfx.mjs`, `voice.mjs` | rumble kicks, sound |
| `tapes.mjs`, `reel-format.mjs`, `death-reel.mjs` | tapes and reels |
| `pairing.mjs`, `pair-view.mjs` | QR sign-in |
| `immersive.mjs`, `touch.mjs`, `gyro.mjs`, `mic-meter.mjs` | headset, glass, microphone |
| `lens-host.mjs`, `lens-host-gl.mjs`, `wrist.mjs`, `wrist-share.mjs` | picture, wrist |
| `spectate.mjs`, `native-live.mjs` | looking on |
| `rax-mark.mjs` | the raX.ac mark: `figures/rax-mark.tex` holds its pixels from `raxMark({ suffix: '.ac' })` |

## Illustration

`figures/out-body.png`: one illy, `gpt-image-2`, 1536 x 1024, three generations (the third, 2026-12-06, draws @jeffrey from three AV-shoot reference photos; the first showed the pad's face buttons under the left hand and failed the orientation pass; it is in `figures/archive/`). The second passed all three illy passes. It shows no screen content: the monitor is seen from behind.
