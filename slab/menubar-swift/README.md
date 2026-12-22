# slab-menubar (Swift)

Native macOS menu-bar app for the slab workflow — replaces `slab/bin/slab-menubar.py` (rumps/Python).

## Why swift

- One language across the whole slab stack (the lid-ambient synth is already Swift).
- No Python venv → no venv breakage, no numpy/sounddevice install fragility on a fresh Mac.
- Faster cold start, lower memory, no GIL.
- SF Symbols + native `NSStatusItem` give dynamic, template-aware icons that adapt to light/dark menu bars.
- The passphrase-modal feature (deferred in Python) ships here.

## What's in the menu bar

The status-item icon changes by state:

| State | Menu-bar picture |
| --- | --- |
| idle (no work) | slow-spinning rainbow line |
| N agent sessions | N-sided status polygon (one line / two bars / triangle…) |
| input waiting, no agent sessions | `message.fill` + un-ingested count |
| input waiting with agent sessions | message dot over the session polygon |
| ambient synth running | `waveform.path.ecg` |
| lid closed with unrepresented work | `moon.zzz.fill` or warning triangle |

The root menu stays deliberately short and stable: Agents, Inbox, Work,
Fleet & System, Media & Capture, Mac, and Slab. Each owns its details in a
submenu; layout and terminal styling no longer crowd the Restore Threads menu.
The footer contains a native About Slab window and Quit Slab.

Refresh cadence: 2 s. Mail unread count refreshes every 30 s (15 ticks).

The installer compares Mach-O build UUIDs before touching the app bundle. An
identical signed build is a true no-op: it is not copied, re-signed, or
restarted, so routine fleet deployment does not churn macOS privacy prompts.
Startup also avoids reading the current photo wallpaper; capture permissions
remain lazy until an explicit frame or reel request needs them.

### Rax awareness

Enable **Rax awareness** in the Rax menu to hear arrivals, room changes,
departures and play in Origin. **Say it aloud** controls the voice.
**Play rax sounds** previews Milo starting the obby and picking up butterfly wings.

Slab checks the public `rax.ac/people?actions=1` feed every three seconds.
It follows players through Raxbowl, the Jungle, Fungushead, the Gib Shop,
Foundry, Silt, their Zombies variants and Blackout. When a player changes
rooms, Slab announces the destination and keeps the same visit timer.
The jump adds no walking distance. On older
servers Slab also checks `/geography` for signed-in players in other rooms.
The current feed carries each guest’s public name through room and seat
changes. If a new guest appears before their name, Slab waits one reading
to announce them. A name arriving later updates the same visit.

Rax keeps up to 48 actions for 12 seconds in memory. Slab skips the first
reading and your signed-in handle. The singer gives starts, deaths and
results priority when several people act at once.
**Open rax log** shows the full sequence Slab received.

Jeffrey sings the names and actions from local AesthetiVox clips in
`$SLAB_HOME/sounds/rax/song-v1` (default `~/.local/share/slab/sounds/rax/song-v1`).
On the voice workstation, `pop/bin/rax-voice --bank` records the fixed phrases
with ElevenLabs and renders them with Pop's Python environment. The optional
`~/.local/bin/rax-voice` helper records one paid take per new public handle.
Until it's ready, the singer uses “a player.” The same phrase covers an
unnamed guest. Slab sings guest names from Jeffrey’s recorded syllables,
with no network request per guest. To render just those notes from the
local voice library, run `pop/bin/rax-voice --guest-names`. Macs without
the clips use the older presence lines and system speech.

### Resource TVs

The optional resource strip is one compact five-channel meter for CPU, RAM,
network, SSD, and GPU. Hover expands it into readable local history rows with
current values. The midpoint marks 90% CPU usage and 10 GB of SSD space remaining.
Volumes of 20 GB or less use a linear scale. It does not poll or display other
machines.

## AC keyboard remote

Press **Command–Option–L** or click the **AC** keyboard item to connect. Once
**Remote → ac0** appears, keys go to the AC laptop. Repeat the shortcut or click
the item to return to the Mac; Escape goes to AC's prompt. Capture starts only
after the receiver answers. Sleep, session lock, a broken connection, or a lost
event tap releases remote keys and returns local typing. Leave Menu Band's
performance mode before connecting; its Command–Command gesture stays unchanged.

The user-local `~/.config/slab/ac-remote.json` contains an SSH host alias and a
short display label: `{"host":"ac0-remote","label":"ac0"}`. Configure that alias
in `~/.ssh/config` with a verified host key and key-based login. The receiver
must be installed as `/mnt/tools/ac-keyboard-remote` on AC OS; its source lives
in `fedac/native/tools/ac-keyboard-remote.c`. One persistent SSH stream carries
physical key codes and a one-second heartbeat. Keyboard positions follow the
US layout, with the ISO extra key supported; this does not translate IME text.
No typed keys are logged. Slab requires its existing Accessibility grant.

Run `tests/ac-remote-test.sh` for synthetic keyboard and failure-path tests;
it creates events in memory and never posts or captures desktop input.

## Window zoom

Double-tap Control over a window to zoom; repeat to exit. Command–Option–arrow
focuses the neighboring prompt and smoothly refits the lens, including across
Deskflow hosts. Move the pointer deliberately to resume mouse following.
Full-height windows keep the lens active at 1×. Reduce Motion skips animation.
Escape immediately clears zoom on this Mac and every reachable Slab peer,
even with stuck modifiers or the lens preference off. It also cancels queued
Control taps and delayed zoom handoffs; the foreground app still receives Escape.
Slab resets leftover compositor zoom at launch. The tailnet ledger exposes
`POST /zoom/reset` for recovery and `GET /zoom` to verify the actual factor.
Holding Command–Option outlines the current pane and shows one arrow on each
destination reachable with the next keypress. Zoom entry and arrow jumps retain
their edge flash and particle burst.

## Prox creatures

`PromptSigilOverlay.swift` places one egg creature beside each local agent
session. The pet name, shell palette, and proportions belong to the session;
a new prompt no longer rerolls its body. `ProxCreatureFrames.swift` renders
cached breathing, blinking portraits, with status-colored shadows and faster
motion while working. Awaiting creatures look expectant; idle ones settle.
Loopboy adds a glow to the same character. QR surfaces and Aesel title strips
keep their existing layouts.

The seed also picks one of six species (pip, chick, spike, ghost, bug, frog).
It is derived, never stored, so saved creatures keep their identity. The egg's
markings, height and taper tell which species is inside; hatching adds that
species' fixed parts (beak, crest, hem, antennae, eye mounds) to the shared body.

`ProxCreatures.swift` saves a versioned appearance under
`~/.config/slab/creatures/<seed>.json`. Only observed working/rendering time
counts toward growth: stirring after 30 minutes, hatchling after two hours,
familiar after eight. Stirring opens a jagged shell with a head and hands peeking
out; hatchlings stand free on their own feet, and familiars grow a taller torso.
These stage shapes do not depend on inference or acquired features. Sleep,
closed sessions, and idle time add nothing. Every
existing prox starts as an egg on first adoption. Saves happen at most once a
minute, plus births and appearance changes; a sudden shutdown can lose up to a
minute of growth.

The existing memoir pass can suggest one additive feature (ears, sprout, fins,
feet, tail), at most once per two active hours and three features total. It
can choose none. This shares the memoir's change detection and budget: one
inference every two minutes across the host, no more than once per twelve
minutes per changed session. Apple Foundation Models run locally; Haiku keeps
the existing `enableExternalMemoirs` opt-in. Without a model, the written
summary falls back to session prose and no anatomical feature is invented.
Model output never supplies code, geometry, or arbitrary assets.

The fleet ledger includes an optional `creature` record; older peers still
work. `prox_character(handle)` reads that appearance without a poke or model
call. Pass an existing `destination` directory to export a `.creature` bundle
containing `character.json`, transparent `sigil.png`, and animated `sigil.gif`.
The appearance contains no transcript, subject, memoir, or local paths.
`prox_dump` also preserves the character alongside its private session bundle.
To render a saved character directly:

```sh
mkdir -p /tmp/my-prox
slab/bin/prox-sigil-export character.json /tmp/my-prox light
```

Clicking a creature opens its living memoir card. The shared local-time sun,
pet-name sounds, peer attention reactions, platform badges, and occlusion
checks remain in `PromptSigilOverlay.swift`. Both `reposition` and `overlayAt`
must reject a companion covered by another window.

Validation: `bash slab/menubar-swift/tests/prox-creature.sh` covers persistence,
active-time accounting, inference parsing, and bounded growth.
`tests/prox-creature-preview.swift` renders the production geometry on light
and dark backgrounds, including the actual 56-point badge size.

## Fleet prompt hosts

Each Slab host publishes its Claude, Codex, and Aesthetic Code rocks on
tailnet-only port 5252.
The `prox` MCP can list, resolve, and poke those handles, or use `prox_launch`
to open a new interactive Claude, Codex, or Aesthetic Code Terminal on a host.
The launch endpoint is not a general remote shell: it accepts only those three
installed launchers, a prompt of at most 4000 characters, and an existing cwd
beneath the target user’s home directory. Use `slab/install.sh --prompt-host`
to install the agent hooks and wrappers without the legacy ambient-audio or
lid-control services.

### Spatial prompt navigation

`⌘⌥` + an arrow walks prompt panes spatially. It chooses a pane on the local
screen first; at the edge it follows the installed Deskflow `links` geometry,
uses the fleet ledger to skip machines without a live prox, asks the active
Deskflow controller to carry the `unipointer` across the required screen edges,
and focuses the nearest aligned pane on the destination host. Focus changes get
a short acquisition flare and transfer click. Every live prompt sheds a few
luminous drops from its lower edge in that prompt's current status-theme
colour; the focused prompt emits a little more strongly. The effect uses only
a shallow strip below each window and lets Core Animation's render server move
the particles, with no per-frame Swift timer, window capture, or extra geometry
polling.

## Loopboy

Loopboy binds an existing prox to an event source without replacing its process,
window, name, or conversation. Declare `loopboy: {event, source, ...}` in
`prox_launch` for a new session, or call `prox_bind_notification` for a running
one. Watcher code publishes updates through `prox_loopboy_emit`; iMessage
contact bindings continue to use the built-in watcher.

Routes in `~/.config/slab/loopboy.json` name one local session per event/source
pair. Durable mode records under `~/.local/share/slab/state/loopboy-modes/`
override stale launch settings. The menubar shows a glow and the verified source;
custom sources never consume the iMessage feed. Optional expiry stops delivery
and removes the active glow without closing the session.

`prox_loopboy_wait` receives through the ordinary prox inbox. Every poll checks
the source, binding generation, and expiry. Events pulse the rock and queue an
update; they never type, focus a terminal, resume a process, or send a reply.
An idle agent reads updates at its next inbox call or lifecycle hook.
`prox_unbind_notification` leaves Loopboy mode in place and ends an active wait.

See [Loopboy protocol](../docs/loopboy.md) for creation, emission, and migration.

## ZZZ — resumable prompt parking

`zzz` is Slab's cold tier for prompt processes. Automatic parking is opt-in;
when enabled, its idle window has a four-hour safety floor. A local prompt that is
explicitly complete or interrupted is recorded under
`~/.local/share/slab/state/zzz/` and terminated. Its terminal stays open with
a colored `zzz resume <id>` receipt, and its provider conversation is not
deleted. Working, awaiting,
rendering, remote, subagent-owning, and Loopboy-bound prompts are protected.
The timeout and enabled state live in the host-private
`~/.config/slab/zzz.json`.

The Slab menu can zzz an idle prompt immediately, toggle the automatic reaper,
or wake a sleeping prompt. It also opens the terminal harness:

```sh
zzz                         # mouse/touch + keyboard harness
zzz list                    # inventory with a resume command for every row
zzz list --json             # machine-readable sleeping prompt inventory
zzz resume                  # resume the newest sleeping prompt
zzz resume <number-or-text> # resume a selected prompt (wake is an alias)
zzz park <live-id>           # park a tracked idle prompt
zzz park <pid> --force       # explicit escape hatch for an untracked prompt
```

In the harness, tap a row or use arrow keys and Return to reinitialize that
prompt in a fresh tracked Terminal window with the same provider thread and
working directory.

## Passphrase modal (IPC server)

The app listens on a Unix domain socket at `~/.ac-daemon.sock` (mode 0600). Any script on this user's account can request a passphrase.

### Request / response

```json
→ {"op":"passphrase","label":"vault-ssh","timeout":600}
← {"ok":true,"secret":"…","cached":false}
```

- `timeout` is the in-memory cache TTL in seconds (default 600).
- Repeated requests for the same `label` return the cached secret with `"cached":true` until TTL expires.
- Cancel: `← {"ok":false,"cancelled":true}`.
- Forget one: `→ {"op":"forget","label":"vault-ssh"}`. Forget all: omit `label`.
- Ping: `→ {"op":"ping"} → {"ok":true,"pong":true}`.

### Fish caller example

```fish
set req '{"op":"passphrase","label":"vault","timeout":600}'
set resp (echo $req | nc -U ~/.ac-daemon.sock)
set phrase (echo $resp | jq -r '.secret // empty')
```

The modal is a native `NSAlert` + `NSSecureTextField`, brought to the front with `NSApp.activate(ignoringOtherApps:)`.

### Asking from another machine

`ac-ssh <host> <command>` runs a command on a fleet host with its passphrase requests routed home: it tunnels a one-off socket on the host back to this Mac's daemon and sets `AC_DAEMON_SOCK`, which `ac-passphrase` prefers over its own socket. The modal opens where you sit, the host's lock screen doesn't matter, and the secret travels only the ssh connection.

```fish
ac-ssh poorslice 'cd ~/aesthetic-computer/aesthetic-computer-vault &&
  ac-passphrase gpg-vault | gpg --batch --pinentry-mode loopback --passphrase-fd 0 -d lith/.env.gpg >/dev/null &&
  fish vault-tool.fish unlock'
```

`vault-tool unlock` skips files that already have plaintext, so a host with an old `.env` keeps it; compare the decrypted `.gpg` against the plaintext before trusting either.

## Browser beacon (which machine is this Chrome on?)

The Claude Chrome extension calls itself "Browser 1", and its only machine
hint is the OS, which every fleet Mac shares. To find out where it really is,
navigate the extension's tab to `http://127.0.0.1:5254/whoami?session=<id>`.
Loopback resolves on whichever machine that Chrome runs on, and the page names
that machine. The beacon listens on loopback only.

A top-level navigation with no Referer and no `Sec-Fetch-User` (a typed URL,
or the extension's own navigation) is recorded in
`~/.config/slab/ledger/browser.json` and published in the ledger, so every
menubar's Fleet & System menu shows `Claude Chrome: <host> · <ago>`. If the
page doesn't load, that Chrome is on a machine without slab. Check before
opening a page the user must act on, and open it on the user's own machine
when the extension's Chrome is elsewhere.

## Fleet parity (same menu bar on every Mac)

`slab/bin/menubar-parity.mjs` (`npm run menubar:parity -- <cmd>`) keeps
Menu Band, SlabMenubar and Aesthetic.Computer.app identical across the
fleet — same *build* (Mach-O UUID, not just the version string), same
⌘-drag arrangement of every status item, same Slab toggles.

```
npm run menubar:parity -- audit neo            # table: builds, agents, layout vs canon
npm run menubar:parity -- capture --from local # this Mac's layout → slab/fleet/menubar-parity.json
npm run menubar:parity -- deploy neo           # ship this Mac's installed bundles to neo
npm run menubar:parity -- apply neo            # layout + flags from the canon → neo
```

The canon (`slab/fleet/menubar-parity.json`) is the reference Mac's
`NSStatusItem Preferred Position` / `VisibleCC` defaults for the four
status-item owners (Menu Band, Slab, the AC tray, Control Center) plus the
Slab flag files (auto-tile, theme-by-status, …). Positions are measured
from the right edge, so they carry between same-width MacBooks.

`deploy` rsyncs the Developer-ID-signed Menu Band and Electron bundles
whole (valid on any Mac) and routes SlabMenubar through `deploy-host.sh`
because it is self-signed per machine. Bundles that already share a build
UUID are skipped.

**New Mac checklist:** clone the repo, run `slab/install.sh` then
`slab/menubar-swift/install.sh` and `slab/menuband/install.sh` once (they
register the launch agents and the self-signed identity — `deploy` alone
cannot), grant Accessibility / Screen Recording / Full Disk Access to the
installed apps, then from an existing Mac: `deploy <new>` and
`apply <new>`. Launch the AC app by path
(`open -a /Applications/Aesthetic.Computer.app`) — stray duplicate bundles
make `open -b` pick the wrong copy.

## Layout

```
menubar-swift/
├── AppIcon.png                         # 1024px prompt-rock source artwork
├── AppIcon.icns                        # generated macOS bundle icon
├── Package.swift
├── install.sh                          # build + install + launchctl
├── computer.slab.menubar.plist.tmpl    # launchd agent template (@HOME@ is substituted)
└── Sources/SlabMenubar/
    ├── main.swift                      # NSApplication bootstrap
    ├── AppDelegate.swift               # status item, timer, menu actions
    ├── Paths.swift                     # all path + tool-location constants
    ├── ShellRunner.swift               # Process wrapper (sync + async)
    ├── StateSnapshot.swift             # polls lid/pmset/prompt dirs/ambient flag
    ├── TailnetPeer.swift               # `tailscale status --json` parser
    ├── IconRenderer.swift              # SF Symbol picker per state
    ├── MenuBuilder.swift               # NSMenu construction
    ├── PassphraseModal.swift           # NSAlert + NSSecureTextField
    └── PassphraseServer.swift          # Unix-socket JSON server with in-memory cache
```

## Build & install

```
./install.sh
```

Idempotent. Re-run after edits to rebuild, replace the binary, and bounce the launch agent.
The installer holds a host-wide build lock, so parallel prompts cannot start
competing release compiles. During iteration, use the cheaper debug-only path:

```
./build-dev.sh
```

To see a change running, `./dev.sh` builds debug and hands the binary to
`install.sh` (`SLAB_PREBUILT`), which signs it with the stable identity and
relaunches the agent in place; `./dev.sh --watch` repeats that on every save
under `Sources/` (fswatch). A one-file change is live in seconds. The live
menubar is then the debug build until `./install.sh` restores release.

Run `./install.sh` once when the change is ready to install.
On Macs using the sandboxed Tailscale app, installation also provisions a
user-local CLI wrapper so the fleet ledger can discover and bind its tailnet IP.

Loopboy's iMessage watcher also needs one macOS privacy grant for the stable
signed app at `~/Applications/SlabMenubar.app`: System Settings → Privacy &
Security → Full Disk Access. The menu and logs report an authorization error
instead of emitting a false quiet heartbeat when that grant is absent. The
installer deliberately cannot grant or rewrite TCC on the user's behalf.

### Manual

```
swift build -c release
cp .build/release/slab-menubar-swift ~/.local/bin/slab-menubar
sed "s|@HOME@|$HOME|g" computer.slab.menubar.plist.tmpl > ~/Library/LaunchAgents/computer.slab.menubar.plist
launchctl unload ~/Library/LaunchAgents/computer.slab.menubar.plist 2>/dev/null || true
launchctl load   ~/Library/LaunchAgents/computer.slab.menubar.plist
```

Logs: `/tmp/slab-menubar.out`, `/tmp/slab-menubar.err`.

## Relation to slab/install.sh

The Swift menubar replaces the Python menubar — `slab/install.sh` still sets up the daemon, hooks, sounds, and sudoers. Running `menubar-swift/install.sh` after that repoints the menubar plist at the compiled binary. Run order for a fresh Mac:

```
slab/install.sh                  # daemon + hooks + sounds + python menubar
slab/menubar-swift/install.sh    # overlay: replace python menubar with swift
```

Uninstall is handled by `slab/uninstall.sh`, which removes `computer.slab.menubar.plist` regardless of which binary it points to.

## Future

- Hot reload via [Inject](https://github.com/krzysztofzablocki/Inject): split into host exec + dylib so edits land in-process.
- First-class callers: `devault.fish`, `lith/deploy.fish`, npm session scripts.
- Richer status: lid sensor sparkline, ambient-synth peak, SSH session count.

AC Remote has a developer Xbox target (Native BIOS 68+). Right-click
**AC** and select **Xbox · Oskiewar**, then click or press **Command–Option–L**.
Use WASD to move, the mouse to look, left-click to use the right hand, right-click to use the left hand (or aim a gun),
Space to jump, Shift to crouch, E to interact, Q to drop, and Escape for the menu.
IJKL can move the camera without a mouse; X/R use the triggers, Control/F drop
the left/right tool, and C cycles super-far, far, near, and super-near zoom. Press
**Command–Option–L** to return both keyboard and pointer to the Mac.

Install `xbox/tools/ac-remote.mjs` as `~/.local/bin/ac-xbox-remote.mjs` and retain
the existing private Xbox Device Portal configuration. The helper pairs through
Device Portal, sends complete pad snapshots on LAN UDP 51339, and requires
acknowledgements before capture starts. The Xbox releases input after 250 ms
without a packet; the helper and menu bar also release on disconnect. Pairing
keys expire after two hours. This receiver is disabled in production builds.
macOS Local Network access must allow the launching app; a failed UDP send is
reported before keyboard or pointer capture begins.
The standalone Iris icon is retired; mission status remains under Work.
