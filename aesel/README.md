# Aesel

Make and host MIMEs easily, for free, with Aesel.

Aesel also powers the Aesthetic.Computer prompt's automatic KidLisp sketches through
`/api/aesel-sketch`: an unknown drawable word becomes a shared drawing with a
tune. This bounded, server-funded path shares Aesel's provider transport while
keeping its own cache and generation limits. `/api/sketch` remains an alias for
installed clients. The separate `/api/ask` helper handles unresolved entries.

The prompt pipeline is: resolve a command or existing piece → recognize typed
KidLisp or ask Aesel to sketch an unknown word → save KidLisp → run its `$code`.
Sketch generation uses `anthropic/claude-opus-5.5`, low reasoning and a 4,000-token
output limit; it shares the provider transport with Aesel inference.

Typed source and generated sketches use the same handled-save step when signed
in with an @handle and KidLisp caching enabled. `/api/store-kidlisp` verifies the
bearer token and resolves the handle itself. `handled: true` reuses that user's
copy or creates a new public `$code`; it never transfers an anonymous or another
user's copy. Mongo and Datomic use the same ownership rule and profile event.
Their dedup key includes the stable user ID for handled copies; ordinary cache
requests retain the source hash. Existing codes need no migration. Opening a
saved code does not copy it. Failed saves show a notice and leave the source or
shared sketch runnable. These are KidLisp codes, without named-piece version history.

`aesel` opens the TUI, which is pro mode: the terminal harness, and it is the
name to give people. `aesel app` opens the native SwiftUI Mac GUI in
[`apple/aesel`](../apple/aesel/README.md). `aes`, `ac` and `aesel` are the same
command (macOS ships its own `/usr/sbin/ac`, which often answers first), and
the installers add `a` as a shortcut only where nothing else answers to it.
The GUI is the ordinary, piece-first Aesel; both run on the same engine bridges.
`aesel piece` (or `--piece FILE` / `--genre`) still opens the older piece TUI.
Install these commands with `cd aesel && ./install.sh`. Install the native Mac
beta from https://aesel.app, or build it with Xcode using `apple/aesel/run.sh mac`.

Both interfaces require a verified Aesthetic Computer login and an @handle,
including pro/private mode and Claude/Codex providers.

The Electron GUI is retired. Its shell, installers, updater and release scripts
have been removed; shared native notebook resources now live in `aesel/shared/`.
The native app uses its own saved threads and does not accept TUI workspace flags.

```sh
a ~/project
```

The interface owns the conversation, streaming, tool activity, interruption,
and approvals. It does not launch a managed provider client. Behind it sits an
engine bridge: a subprocess on stdio that the interface drives. A native
local-inference engine can replace the bridge without changing the interface.

Each live TUI publishes its own Slab marker, so the menubar and prox ledger can
name, focus, wake, close, and track it as `aesel`, including which
@handle it acts as. The marker also carries the piece and its address, which the
menubar draws as a scannable code on the session's prompt rock.

A signed-in session owns its code channel by name — `<handle>/<slug>` — and
`/run` accepts a push to it only from that handle's token. Ownership is the
token, not the secrecy of the name, so the channel's name can be the piece's
public address: `aesthetic.computer/@handle/slug` is what the rock shows, from the moment
the session opens until after it closes. Signed out there is nothing published
and no channel to own, so the code falls back to the opaque `~<channel>` route.

The interface uses the Aesthetic Computer prompt's palette (purple ground, pink
prompt, orange highlight, magenta handle) and shows the signed-in `@handle` and
the piece currently being worked on in the header.

Native Mac and iPhone open the Piece workflow. The terminal also exposes media
through `/medium` and `--medium`; its nopaint brush surface is selected with
`--genre nopaint`. Picture, Sound, Paper, and Game Boy toolkits remain
terminal-only. See the [current inventory](../apple/aesel/ROADMAP.md).

Use `/medium whistlegraph` for a drawing you sing: a `.whistlegraph` file of marks (the
drawing) and voices (syllables in one language, each drawing a mark), rendered as a film
in the `paper` or `sky` renderer. `/play score.whistlegraph` runs it in the terminal, where
left and right swap the renderer. See [media/whistlegraph](media/whistlegraph/README.md).

Inside the TUI: `/amail`, `/login`, `/logout`, `/whoami`, `/publish [file] [slug]`,
`/autopublish [on|off]`, `/piece [name]`, `/runtime [mjs|lisp|p5|l5]`,
`/backend [claude|codex]`,
`/model [name]`, `/energy`, `/qr`, `/live`, `/new`, `/clear`, `/reify`, `/help`, `/quit`. Press
`ctrl-c` to interrupt a running turn or exit while idle.

Click 📬 Mail beside Laer-Klokken, or use `aesel amail` or `/amail`.
Tab switches between Inbox and Sent. Use ↑ and ↓ to choose a letter and
Enter to read it. Press r to reply or c from the list to compose.
Enter reviews the message, y sends it, and Esc goes back.
Drafts and letters stay out of the agent transcript.
`/amail web` opens the web mailbox for HTML and attachments. The desktop
app opens webmail directly. `/inbox` remains the queue for other sessions.

Network interruptions keep the conversation and queued input. Aesel lets the provider reconnect first, then resumes an interrupted turn up to three times. A stuck provider retry is reopened after 90 seconds. Ctrl-C stops recovery; `/retry` resumes it. Authentication and billing failures require attention instead of automatic retries.

Installed terminals check for releases at startup and every ten seconds, and update themselves without being asked. When a newer version lands on disk, open terminals finish active turns, shell jobs and uploads, save their drafts and queues, and reload in place. This also works after a version bump in a checkout. Set `AESEL_AUTO_UPDATE=0` to use `/update` manually.

`/reify` (also `/restart`) loads local code edits in the same terminal without a
release or version bump. It waits for the current reply and uploads, checks the
source for syntax errors, and saves a private checkpoint for this session.
The conversation, draft and cursor, queued messages, provider settings, selected
artifact, preview and Slab identity survive. Queued messages continue after the
reload; the opening prompt is not replayed. Syntax or checkpoint failures leave
the current session running. Agents can request it through
`aesel_settings({action: "reify"})`; the response is `queued` until the turn ends.
`aesel_settings({action: "upgrade"})` does what `/update` does: it installs the newest
release after the reply and reifies onto it, or answers `current` when there is nothing newer
(`behind` in a checkout that needs a git pull).
`/reify watch` reifies on every save under `aesel/src/` (again to stop); the
watch survives the reifies it causes, and a save that fails the check leaves the
window running until the next one. `/preview <file>` pins a picture, sound,
paper or video to the Slab card and reloads the card each time the file is
written again, including by rename; a bare `/preview` lets go. Together with
`slab/menubar-swift/dev.sh --watch` for the card itself, both halves of the
preview reload on save.

Bun can host the terminal with `AESEL_JS_RUNTIME=bun a`. Node remains the default. In a checkout, `bun aesel/bin/build-bun.mjs` builds reusable bytecode; source edits or a different Bun version automatically fall back to current JavaScript until rebuilt. `/reify` keeps the selected runtime and launch options. This setting is separate from the piece’s `/runtime` language. The headless `/perf` command uses a permission-restricted Node helper under Bun; Node 24 or newer must be installed.

The optional [native terminal host](experiments/c-tui/README.md) accepts an opening draft in C while the complete Bun TUI starts. It retains the existing providers, tools, recovery and terminal features.

Compare both hosts with `python3 aesel/bin/bench-runtimes.py --entry launch --launcher --runs 7 --out /tmp/aesel-runtimes.json`. Both use the same local reply stream and isolated test accounts. Bun recovery checks: `AESEL_TEST_RUNTIME=bun AESEL_TEST_ENTRY=launch.mjs python3 aesel/test/network-tui.py` and `AESEL_TEST_RUNTIME=bun AESEL_TEST_ENTRY=launch.mjs python3 aesel/test/restart-tui.py`.

## Engine bridges

Three bridges can drive a session:

```sh
a                                   # AC hosted (the default), on your @handle's daily allowance
a --backend claude                  # claude, on claude-opus-5
a --backend codex                   # codex app-server
a --model claude-opus-5             # a different model on the same bridge
a --piece path/to/fogozo.mjs        # reopen an existing piece and its versions
```

`/backend` and `/model` switch mid-session, preserving the visible conversation,
piece, channel and QR. A new provider thread receives recent user/assistant
context (up to 24,000 characters) and the current piece; provider thread IDs and
tool history are not portable. A failed connection returns to the prior engine.
`/new` starts a clean thread on the current piece. `/handoff [next check]`
starts one with a short task record. It carries the goal, latest request,
local Git revision, recent edits, check outcomes, last Rax sample and a
bounded excerpt of the last reply when available. Aesel leaves interactive
threads open until you choose to switch. `/backend` lists account options.
`/model` accepts a model name for your own vendor CLI.

AC braincell inference uses an automatic model. Saved manual model choices are
normalized when a hosted thread resumes. Desktop version settings show braincells
and their USD equivalent, separating the daily free allowance from purchased
credit. The equivalent uses the server's pack rate ($5 per million braincells),
not the underlying provider's token price. Claude and Codex keep their model controls.

Desktop notebook text wraps beside the preview and returns to full width below it;
scrolling and preview resizing update the available space. The preview has one
manually resized footprint, with no hover zoom. Clicking it gives the piece its
keyboard; clicking the notebook returns to message input. The donkey's temporary
parenthetical thought bubble follows public activity and clears when the run ends.
New desktop windows show a themed notebook on first paint, before engine startup;
terminal initialization stays hidden. A thin waveform behind the title follows
actual speaker output and fades away in silence. The donkey and thought bubble
stay together and share a small bounce (still with reduced motion enabled).
Preview wrapping settles before paint so window-height changes do not rebound
through the conversation; new replies follow the bottom only when you are there.

`/about`, or clicking **AESEL**, opens the feature map. Click **@handle** to open
your profile in a browser. Header targets highlight on hover in terminals that
support mouse reporting. `/mouse off` restores terminal selection; `/mouse on`
enables interaction again. `AESEL_MOUSE=0` disables it at launch.

Button sounds follow the pointer across the stereo field. Typing follows the
prompt curtain’s musical key layout. A low pair of notes marks the start of a
model turn and a rising chime marks a completed reply. Use `/sound off` or
`/sound on` during a session, or set `AESEL_SOUND=0` before launch. SSH
sessions start muted. Playback uses Python 3 and the system OpenAL library.

Wheel and Page Up/Page Down scroll the transcript internally, keeping the input
and footer fixed. Incoming output preserves your reading position. End with an
empty input, or `/latest`, returns to the live end. The about map scrolls too;
Esc returns to the conversation.

`/performance [frames]` measures the current JavaScript piece's headless logic
with seeded randomness and drawing-call counts. The default is 600 measured
frames at 800×600 after warmup. It runs in a restricted child with a timeout;
Ctrl-C cancels it. Browser rendering, rasterization and display latency are
excluded. Unsupported APIs/imports report an error. It requires Node permission
support (Node 24 or newer recommended).

`/energy` estimates what the session cost in electricity. Every bridge reports
the tokens it spent — per round on AC hosted, per turn from the Claude CLI's own
`modelUsage` — and `src/energy.mjs` turns those counts into watt-hours: a fixed
cost per generated token plus a part that scales with the model's *active*
parameters, with prompt tokens at a tenth of a generated one and cached tokens
at a hundredth. The running total shares the footer's gauge row with the viewer
count, wearing a `~`.

It is an estimate and cannot be anything else — no provider publishes per-token
energy. The slope is anchored so a frontier-class answer lands near the only
published figures (Google's 0.24 Wh median text prompt; Epoch AI's ~0.3 Wh for a
GPT-4o query), and the open-weight hosted models carry their announced active
parameter counts, so the *relative* half of the readout — the same conversation
priced across every model, cheapest first — rests on published numbers rather
than on guessed hardware. Rows for closed models say that their size is a guess.
Serving only: no training, no water, and not your own machine.

The Claude bridge runs `claude --print --input-format stream-json
--output-format stream-json`, the same headless protocol the Claude Agent SDK
speaks, driven directly over a pipe. That is why Aesel still has no
dependencies: a subprocess on stdio is the same shape as `codex app-server
--stdio`, and it carries streaming, tool calls and approvals without a package
tree behind it. Each bridge signs in with the vendor CLI's own credentials
already on the machine.

Approvals come back to this terminal on both bridges: `y` once, `a` for the
session, `n` to deny. In piece mode, neither bridge inherits the user's own agent
configuration — Codex is pinned to `on-request` approvals and a
`workspace-write` sandbox, and Claude is launched with `--setting-sources ""`
and `--strict-mcp-config` — so nothing but the person watching can approve a
command in a session, and an `a` is never written to a settings file.

Codex runs commands inside an operating-system sandbox with the network off.
On the Claude bridge, command access depends on approval. See
[`docs/local-contract.md`](docs/local-contract.md).

### Local source

Use `/source rax/view.mjs paintClock` to find a literal, `/source rax/view.mjs #80-110`
to read lines, or `/source more` to continue. These terminal commands make
no model request. Quote a path that contains spaces. For declarations,
try `/source --symbol rax/view.mjs paintClock`. Use `--outline` with an
optional name filter or `--references` with an identifier. Ctrl+C stops
a streaming read.

Claude and Codex get `ac_source` from the built-in AC MCP server. Pass `file`
with `text` or inclusive `start` and `end` lines. Searches default to six
matching lines and two lines of context. Overlapping windows merge. For the
next page, repeat the arguments with the returned `cursor`. An edit invalidates
the cursor. Repeat reads of the same unfinished page trigger a short reminder
with its continuation. Line reads preserve long lines across pages by default.

Use `/source --width 240 rax/view.mjs #10-24,80-92` to preview several
ranges at once. A trailing ellipsis marks a clipped line. Omit `--width`
to read it in full. Both `ac_source` and `read_file` accept `width` and up to
three additional ranges in `also`. Each range inherits the first file and
width unless specified. All ranges share a single page budget and cursor.
For example, an `ac_source` call can compare lines from two files.

```json
{"file":"rax/view.mjs","start":10,"end":24,"width":240,"also":[{"file":"rax/client.mjs","start":80,"end":92}]}
```

For JavaScript, `ac_outline` accepts a name filter that includes nested
functions. `ac_symbol` reads a declaration. `ac_references` lists syntactic
identifier occurrences and excludes comments and strings. It does not resolve
scope. `ac_api` looks up the bundled API map and `ac_examples` finds call sites.
Hosted workspaces use `lookup_file` with mode `literal`, `outline`, `symbol` or
`references`, plus `read_file` for line ranges.

The tools index files on demand and recheck file identity and timestamps on
every read. The main cache holds up to 24 files and 24 MiB of text and line
offsets. Literal and line reads above 8 MiB stream from disk. The JS parser
loads only for structural queries. From the repository root, run
`node aesel/bin/bench-source.mjs` to measure first and warm lookups, or
`node aesel/bin/bench-workspace-lookup.mjs` to compare identical lines with
a shell lookup. Neither benchmark calls a model.

## The session's piece, live on a phone

A terminal Piece session opens a blank AC piece by default; `--genre nopaint`
selects a brush. Each gets a random pronounceable name, it is a real file in the workspace, and a QR code for it sits in the
bottom right of the interface. Scan the code and the piece runs on your phone;
every edit the agent makes reaches it a moment later.

The link works through the code channel Aesthetic Computer already uses for
live editing. The QR opens `prompt~channel%20<channel>~!autorun`, which runs the
prompt's own `channel` command, and the interface POSTs each save to `/run`,
which relays it over Redis and the session server to everything watching that
channel. It is the same path the VS Code extension has always used, so nothing
new runs on the server.

The encoded space is load-bearing. Aesthetic Computer routes anything beginning
`prompt~` by handing the whole remainder to the prompt as a single parameter,
and the prompt splits its own arguments on spaces: write the channel after a
tilde and it arrives glued to the command name, so `channel` runs with nothing
to join and the phone sits on an empty prompt.

A push reaches only whoever is already on the channel — nothing keeps a copy of
one — so the interface re-sends the current source every few seconds. That is
what lets the code be scanned at any moment rather than only just after a save;
a phone that arrives mid-session picks the piece up within a beat.

A blank that is never edited is deleted when the session ends, so opening and
closing the interface leaves the workspace exactly as it was. In the Aesthetic
Computer repository the piece is written to `system/public/aesthetic.computer/
disks/`; anywhere else it lands in the workspace root.

`/runtime` switches the language of the piece and rewrites the blank:

- `mjs` — an Aesthetic Computer piece in JavaScript.
- `lisp` — KidLisp.
- `p5` — a **`.p5`** sketch: real p5.js, the Processing most people already
  write. `processing` means this one.
- `l5` — an **`.l5`** piece: L5, Aesthetic Computer's own Processing, in Lua.

`--runtime` picks it at launch, and `processing`, `kidlisp`, `js` and `lua`
are accepted as names too. All four push live to the phone and publish to
`aesthetic.computer/@handle/<name>`.

`.p5` and `.l5` pieces are written in Processing's vocabulary — `setup` and
`draw`, `background`, `fill`, `circle` — not Aesthetic Computer's `paint`.
That is also what keeps them running: a live push carries no file extension,
so the client reads the source. A sketch with a top-level `setup` or `draw`
and no `export` is p5; one that also opens with a `--` comment is L5.

## Account and publishing

Aesel reads the shared Aesthetic Computer sign-in at `~/.ac-token`,
the same file `ac-login` and the AC desktop apps use. `/login` runs the
Authorization-Code + PKCE flow in your browser with a loopback callback and
writes that file; a sign-in or sign-out anywhere in the suite updates the
header live. Only the handle is shown.

- `oskie` — a **`.oskie.mjs`** game on the original Oskiewar 3D engine
  (see below).
`/publish <file> [slug]` puts a `.mjs` or `.lisp` piece live under your handle
at `https://aesthetic.computer/@handle/slug`, exactly like the web prompt's
`publish` command: it requests a presigned upload grant in your user bucket,
uploads the source, and reads the live file back before reporting the URL.
Writing a file under `disks/` does not publish it, and the engine is told so.

Auto-publish does that on every save, so the session's URL is live the whole
time the piece is being worked on and the last edit is still there after the
terminal closes. It is **on by default**: the address on the rock is the piece's
published address, so a session that never publishes has nothing to point a
camera at. It coalesces — a publish runs once the saves stop,
An `oskie` piece is one game module, `<name>.oskie.mjs`. It exports `boot`,
`sim` (run 60 times a second) and `paint`, written against the engine's API:
a camera, world triangles, objects, posed figures, a HUD and sound. On every
save Aesel packs the module into a `.oskie` bundle
(`application/vnd.aesthetic.oskie+json`) and pushes it to the session's
channel. `aesthetic.computer/oskie/?live=<channel>` plays each save; the QR
code and `/open` give that address. Saving never publishes: `/publish` stores
the game as a revision of a hosted project under your @handle and publishes
it at `aesthetic.computer/oskie/<id>`, with a `.oskie` file to download. The
service keeps 200 revisions per account. The example is
`media/oskie/bell-garden.oskie.mjs`; play it at
`aesthetic.computer/oskie~bell-garden`.

## Releasing from an install

A maintainer's Aesel can release its own edits from a machine that has no
checkout: `aesel deploy self "what changed"`. It compares the install with the
commit it was packed from (`install.json`), sends only the files that differ,
and the server commits them on main, bumps the version and packs the release
on lith. A file that main changed since the install is refused, not merged:
update Aesel, redo the edit, release again.

A release reaches every install, so signing in is not enough. Each request is
signed by a key made on the machine (`~/.local/share/aesel/device-key.json`),
and the server takes it only from a machine that was enrolled:

```
aesel device                 ask to enroll this machine, then wait
aesel device approve CODE    approve another machine, from an enrolled one
aesel device passkey         a one-time link that adds a passkey or YubiKey
aesel device list            enrolled machines and passkeys
aesel device revoke ID       take one away (a lost laptop, a lost stick)
ac-deploy device CODE        approve the first machine, from a maintainer checkout
```

A passkey approves a waiting machine at the link `aesel device` prints, with
no sign-in on that page: the passkey is the proof. The key file is as safe as
the disk it is on. On AC OS it rides the unencrypted stick, so revoke that
machine if the stick is lost.

## Remote engineering

From the AC prompt, type `aesel <request>` for AC or `aesel rax <request>`
for RAX. Enabled handles can follow parallel threads in the top-right HUD,
continue one by ID and download its tested patch. See [Aesel workers](FLEET.md)
for libaesel, Linux setup, two-slot rehearsal and DigitalOcean capacity.

## The RAX cockpit

In Aesel chat, ask “connect to my AC Pane” to link the agent badge for your signed-in handle. Ask “connect to Rax” to reach your signed-in Rax tab. If the tab asks for approval, press Enter there. You can then ask “what’s our FPS?” or “which renderer?” across turns. The tab supplies the measurement. Escape in Rax releases the connection.

`/sample rax 2s focused wait=5` measures two seconds in an approved tab
without calling a model. Substitute `prompt` or `prompt-over-rax` and add a
7–40 character commit prefix to require a particular loaded build. Ctrl+C cancels.
The model can use the same read-only operation with `ac_surface` action `sample`.
The result separates display callbacks from completed Rax draws, and reports
the p95 callback gap and stall count. The previous reading appears only for
the same tab, sampling duration, scene, focus, renderer, dimensions, pixel
ratio and resting state. A stale build or an interrupted window yields no rate.

Run `node aesel/test/rax-sample-browser.mjs 2 1 2` from the repository root
to compare two pixel ratios in disposable Chrome contexts on a local server.
The live tab keeps its own display settings.

`/fly`, or the pink RAX on the status line, gives the terminal to the RAX
cockpit: a screen for flying your own drone in rax. Aesel dials the rax
server's agent lane with your AC sign-in. The rax tab you have open as the
same @handle asks whether to let Aesel fly; Enter there says yes, and Escape
returns control to the app. Tell the pilot what you want, for example “find me
something to ride.” Each request uses hosted inference paid in braincells.
The pilot reads the live room, chooses actions, and reports the result.
Press Escape in the cockpit to return to Aesel. The cockpit runs
on its own as `node src/rax-cockpit.mjs`.

For @jeffrey in a development checkout, `/rax loop on` listens for Rax chat
requests beginning with `aesel `. Try `aesel check the frame rate`.
The Rax server checks both accounts and sends the request to one listening
session. A private ticket receipt confirms delivery to the inbox. Aesel
works through tickets in order with its usual approvals. Code changes call
for tests, a scoped Rax release and live verification. Outcomes appear here.

Use `/rax loop` for status and `/rax loop off` to stop listening.
Start Aesel with `AESEL_RAX_LOOP=1` to listen from launch, as on a
host started over ssh.

Each ticket turn also sees the last five tickets, so a short follow-up
("and dont make them so huge") is read with the request it amends.
In Rax, `aesel status` and `aesel stop` work while connected.
The signed-in keeper's addressed requests stay out of public chat even
when the loop is off. Missed messages are never replayed.
The loop survives a session reload and ends when the session closes.

never more than one at a time, and never twice for the same bytes — and it
flushes the pending save on exit. Disable it with `--no-autopublish`, `/autopublish off`, or
`AESEL_AUTOPUBLISH=0`. Native notebooks save their own per-thread publication
setting. Turning it off does not remove earlier public versions. With it on the engine is told the piece is
already live and told not to ask you to publish.

```sh
aesthetic login
aesthetic whoami
aesthetic publish system/public/aesthetic.computer/disks/smiley.mjs
a --runtime lisp
a --backend codex
a --autopublish
```

```sh
aesthetic doctor
npm test
```

`npm run test:ui` checks typing, streaming, scrolling, and animation in a
300-message conversation against a 16.7 ms frame budget. The donkey, breathing
handle, and message shimmer stay enabled. It also checks reflow from 100 to 32
columns against 100 ms, and the first code block in a fresh process against
16.7 ms. The JavaScript parser loads only when code needs highlighting or notebook
controls. `npm run test:input` checks real PTY bursts, cursor edits, Unicode
paste, and trimmed submission. Characters in one input chunk share a paint;
individual keystrokes still paint immediately. `npm run test:latency` adds that
input check, terminal observer tests, and
five real Aesel PTY sessions.
It fails if p95 exceeds 250 ms to an editable prompt, 16.7 ms to echo input
(idle or streaming), 100 ms from Enter to request, 250 ms to first reply, or
25 ms from a supplied token to terminal output. Timing tests run separately
from the parallel correctness suite to avoid measuring test-runner contention.

`npm run bench:tui` compares Aesel's direct loop and its Claude/Codex bridges
with the installed native TUIs. It interleaves five launches of each and saves
raw samples, versions, source hashes, p50/p95, and failed comparisons to
`tmp/tui-latency/latest.json` at the repository root. It exits nonzero unless
Aesel meets its budgets and matches or beats each peer at both percentiles.
Missing binaries or incomplete replies fail; they are never fast samples.

`npm run test:startup` checks an installed-style `ac` symlink against Codex over
20 interleaved trials, including shell and symlink resolution. Add `--launcher a`
or `--launcher aes` to check those aliases; `--launcher direct` measures the
launcher file without an installed symlink. It requires a strict win at both p50 and p95, complete
replies in every trial, and unchanged source hashes throughout the run.
`npm run test:startup -- --runtime bun` checks the optional Bun host. Build with
`npm run build:tui` (Node) or `npm run build:bun` before measuring; traces record
whether verified built code or source was loaded. Node's compile cache starts
empty, is reused across trials, and retains the first cold sample. Add
`--cold-cache` for an empty Node cache on every trial. Filesystem caches remain
warm; Bun bytecode is built ahead of time. Reports go to
`tmp/tui-latency/startup.json`. Bun resolves installed launcher symlinks inside
its own process. `AESEL_TEST_RUNTIME=bun AESEL_TEST_LAUNCHER=ac python3 test/restart-tui.py`
checks reify through that public launcher, including loading
edited source from a relocated installation.
Reports separate prompt visibility and first input echo, CLI setup, build
verification, terminal setup, first render, engine import, and worker timings.
They record terminal observer overhead without subtracting it.
They also record executable paths, host load, and PATH directory probe times. Slow or
unavailable automounts in PATH can delay shell launchers before JavaScript starts;
the benchmark preserves the inherited PATH so that cost stays visible.

The benchmark uses isolated settings, a fake AC account, and identical local
SSE replies: 100 ms to the first token, then one chunk every 40 ms. No paid
model calls or personal credentials are used. Account/network latency, personal
hooks/MCP configuration, GUI launchers, and physical pixel presentation are
outside the measurement. “Open” means process launch to confirmed editable
input; the first reply includes any remaining bridge startup. Filesystem caches
are not cleared. Claude uses `--bare`; Codex uses `--no-daemon`. The direct
Aesel target uses its real agent loop with only the inference endpoint replaced.
For a narrow run: `python3 bin/bench-tui.py --columns 40 --runs 5 --compare`.

To compare actual hosted inference, run from `aesel/`:

```sh
npm run bench:providers -- --live --task ping --runs 3 --out ../tmp/provider-speed/ping.json
npm run bench:providers -- --live --task sequence --runs 3 --out ../tmp/provider-speed/sequence.json
npm run bench:providers -- --live --task coding --runs 3 --out ../tmp/provider-speed/coding.json
```

`--live` spends the signed-in AC and Codex accounts' allowance. Each sample uses
a fresh temporary workspace and thread with a synthetic prompt; the report omits
reply text and credentials. Runs alternate provider order and record connection,
first text, completion, model, reasoning, usage, and validation. The coding task
checks an interval merger against seven cases, including input preservation.
Timeouts and incorrect answers fail instead of counting as fast responses.
`--targets ac` or `--targets codex` limits the comparison; `--ac-model` and
`--codex-model` override defaults. Different models, system prompts, tool
configuration, and cache histories make this a product comparison, not an
equal-quality model evaluation. With three samples, p95 is simply the maximum.
Engine events do not measure GUI paint latency. Native launch/control timing has
a separate [debug-app benchmark](../apple/aesel/README.md).

## Aesel pro modules

Three dependency-free modules under `src/` carry the pro (terminal harness)
mode; the TUI wires them in.

- `profile.mjs` — `resolveProfile({ cwd, flags, configPath, env })` decides
  `piece` or `pro`, and `private`, from `--pro`/`--private`, `AESEL_PRIVATE=1`
  and the globs in `~/.config/aesel/profiles.json` (`exampleConfig()` prints
  the shape). Pro publishes nothing and passes the engine through; private
  advertises state only, so the Slab marker carries no subject.
- `inbox.mjs` — `Inbox` listens on `$SLAB_HOME/inbox/<session>/inbox.sock`,
  drains `messages.jsonl`, acks each line and emits stamped messages.
- `transcript.mjs` — `Transcript` writes one `events.jsonl` + `meta.json`
  per session under `~/.local/share/aesel/transcripts`, whatever the engine.

## Designing the furniture

Aesel does not draw all of itself. The QR, the live card of the piece and the
status stone are Slab menubar overlays parked on the terminal, and `frame`
filters Slab's own windows out of every capture — its usual job is reading the
machine underneath them. So a screenshot taken to judge the card's padding
shows the terminal where the card is.

`frame <machine> --overlays` opts out of that exclusion and widens a window
shot to a padded crop, so the menu bar an overlay is said to be flush against
is in the same picture.

`aesel/bin/design-loop.mjs` is the whole cycle in one command: close the Aesel
session, open a fresh one, wait for its overlays to land, photograph them.
Fresh because overlays are placed once, when a window appears — editing the
placement and reinstalling the menubar does not move what is already on screen,
so the only honest check is a session that has never seen the old numbers.

```sh
node aesel/bin/design-loop.mjs            # restart Aesel, then shoot
node aesel/bin/design-loop.mjs --shot     # shoot what is already open
```

Edit an overlay, run `slab/menubar-swift/install.sh`, then run the loop.

Aesel is proprietary. See `LICENSE`.

On Fish installations with existing `ac` or `aesthetic` functions, the
installer preserves them as `ac-repo` and `aesthetic-platform`.

The current account, publishing, inference, transcript, and billing boundary is recorded in
[`docs/local-contract.md`](docs/local-contract.md).

Each complete piece update gets a local version (`v1`, `v2`, …). `/versions`
lists snapshots; `/rollback vN` restores one as a new version and sends it through
the usual live/publish path. Finish or interrupt the current turn and let uploads
finish first. History persists in `~/.local/share/aesel/history/`, keyed by the
piece's absolute file path; it is not yet shared between machines or accounts.

Aesel was called Aesel. Settings in `~/.config/aesel`, history in
`~/.local/share/aesel` and the model cache in `~/.cache/aesel` move to the aesel
names on first run, with a link left at each old path; a workspace's `.aesel/`
and `.aesel-media/` stay where they are and keep being used. Every `AESEL_*`
variable still works as its `AESEL_*` twin. `src/paths.mjs` and `src/env.mjs`
hold the rules.

The AC backend streams text and completed `write_piece` checkpoints as they
arrive. It shows connecting, waiting, generating, composing, and writing states;
received kilobytes count stream bytes, not billed tokens. JavaScript checkpoints
are syntax-checked without executing them, so unfinished fragments keep the last
working preview. Other runtimes retain their own loader validation. This uses
ordered HTTPS streaming (SSE); a socket or UDP transport is not required for each
token to arrive immediately. Disconnects cancel an active response upstream.

## Aesel pro

`a [dir]` (pro is the default) is the terminal pointed at ordinary work: no piece, no
QR, nothing published, and the Claude bridge runs with your own settings,
skills, hooks and MCP servers (`--setting-sources`, `--strict-mcp-config` and
the withheld tools are dropped; approvals still come back here, and `/ask` is
on until you say `/ask off`). `--private` keeps the session's subject out of
the Slab marker and the transcript index. Both can be set per directory in
`~/.config/aesel/profiles.json` — `/mode` prints the shape and says why the
current session resolved the way it did.

On Mac, [NCCd](https://aesthetic.computer/nccd/) can connect a local
`nccd-mcp` server. Choose **NCCd → nccd-mcp… → Link Aesel Pro** and start
a new Pro session with the open backend. It reads the app's entry in
`~/.config/aesel/nccd/.mcp.json` as a fallback. Explicit user and project
registrations win. The Claude and Codex backends use their own settings.
See [setup and data access](https://aesthetic.computer/nccd-mcp/).

Every session, pro or not, listens on an inbox: `$SLAB_HOME/inbox/<session>/
inbox.sock`, advertised as `inbox_socket` in its Slab marker, with
`messages.jsonl` beside it as the fallback a remote sender can append to. A
line from another session shows as `↓ host:name · text`, starts a turn if the
machine is free, queues if it is busy, and with `"urgency": "urgent"` interrupts
the running turn and goes first. `/inbox` shows the pending count and the last
few delivered. Nothing on this path types into the terminal.

Click 💬 Laer-Klokken beside Mail or enter `/laer` to open the
public rooms: Laer Klokken first, Tab for Aesthetic Network. Enter posts as the
signed-in account, Esc returns to the draft. `network-chat.mjs` speaks to
`wss://chat-{clock,system}.aesthetic.computer` with the web chat's frames.
`chat-media.mjs` reads a message the way the web chat does — @handles, URLs,
'prompts', #paintings, $kidlisp, *clocks, !tapes, r8dio — and gives each an
address: underlined as an OSC 8 hyperlink and opened by a click (`ac-link.mjs`
picks the app or the browser). A painting code or an image address is also a
picture: fetched once, decoded (PNG natively, anything else through sips,
ImageMagick or ffmpeg when the machine has one), shrunk to a few rows of half
blocks under its message and kept, so a frame pastes what was already drawn.

`/agents` (alias `/fleet`) is the small interface for other sessions. Aesel has
no subagent loop of its own; `agents.mjs` is a client for the Slab prox daemon
on `127.0.0.1:7773`, which already lists, launches, messages and closes Claude,
Codex and Aesel sessions across the fleet. `/agents` lists them, waiting ones
first and numbered; `/agents send N text`, `poke N`, `close N`, `show N` act on
a row; `/agents new [claude|codex|aesel] [@host] [prompt]` starts one. Not in
pro mode. The daemon keeps its own refusals.

One transcript per session, whichever engine wrote it, lands under
`~/.local/share/aesel/transcripts/<session>/` as `events.jsonl` + `meta.json`.

### Comparing local TUI tool usage

Local `response_receipt` events record fresh input, cache reads, cache writes,
output and any known price. Reasoning is part of output. Last input includes
both cache buckets and describes the last complete request. The shared
`usageCounts` and `sumUsage` helpers in `src/libaesel.mjs` keep these conventions
across providers. Harness runs store receipts and totals in `runs/<run>/run.json`.

Claude reports running USD estimates and model counters. Aesel takes the
change since the last reading and reconciles it with streamed response IDs.
Unseen work such as compaction appears separately if the counters cover it.
For a saved thread, a local numeric baseline lets Aesel check whether a
resume restored the counters. Private threads skip the disk cache. A missing
or stale baseline can leave a turn unpriced. The local report reconstructs
older estimates where possible and flags uncertain coverage. It never edits
the transcript. These estimates are distinct from account charges.

Run `ac metrics` to summarize this seat's existing TUI transcripts. `ac metrics --enable` collects additional local turn totals, tool outcomes, and repeated-call counts in new or reified non-private sessions. `ac metrics --disable` turns off that additional collection on the next launch. The report skips private sessions by default. `--include-private` explicitly includes their existing records in a local report.

Use `ac metrics --days 7 --engine ac --json` for a weekly cohort. Add `--until 2026-12-01T00:00:00Z` for a previous interval or `--version VERSION` for a release. The JSON includes sample counts, p50 and p95 durations, returned bytes, known outcomes, and identical tool inputs repeated within a turn. Older records have lower coverage. Reported USD applies to model responses. A response containing several different tools appears once under `mixed tools`. Missing prices stay outside the priced count. Leading command names are hints from submitted commands; an executable receipt identifies the directly launched process.

From a shell, `ac lookup FILE TEXT [CONTEXT [MATCHES [CURSOR]]]` uses the same
local search. Library callers can use `readSourceAsync(cwd, args)` for files
or `sourcePage(indexSource(text), args)` for an in-memory snapshot.
