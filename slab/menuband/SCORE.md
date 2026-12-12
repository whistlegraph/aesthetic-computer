# Menu Band

**On the Mac App Store since 2026-07-12 (current release v1.5.5, $4.99):**
<https://apps.apple.com/us/app/menu-band/id6767311903> — that build is a reduced,
sandboxed subset of this codebase; `STORE-APP-STORE.md` is the record of what it
forks out and what review said. The full version stays at menuband.app
(`STORE.md`).

A macOS menubar piano. The status item draws a multi-octave keyboard
inline in the menu bar; clicks/key-presses play through CoreAudio +
optional CoreMIDI; a popover (gear chip → click) exposes the GM
instrument chooser, octave control, layout pickers, shortcut binders,
and a metronome. Paired with a floating "play palette" panel for the
expanded keyboard view + waveform visualizer.

The keymap picker offers Menu Band/Notepat, AWSED (Ableton-style), and
MilkyTracker keyjazz. Compact maps retain the physical QWERTY geometry:
unused caps are invisible spacers rather than being removed and shifting the
remaining notes left. MilkyTracker maps `ZSXDCVGBHNJM` and
`Q2W3ER5T6Y7U` as two chromatic octaves; `0` stays available for Menu Band's
MIDI-mode shortcut. The shared chord modifiers work on every layout.

## Instrument

The **instrument** is what the menu bar draws and which keys play; the
**voice** is the sound. They are separate settings. Piano is the default. The
popover's Piano | Ocarina switch (`notepat.instrument`) swaps the keyboard for
a widened blue ocarina with five holes — D5 F5 A5 B5 D6, the five-note scale
every Ocarina of Time song uses — in whatever voice is selected, about half
the piano's width. The keys are the Switch 2 ocarina buttons spelled on
QWERTY: `L R A Y X` play D F A B D, and each hole wears its letter, so the
game's button tabs read straight across. On a gamepad the shoulders play L
and R and the face buttons A (east), Y (west), X (north), by position.
Octave shift and the stick bend still apply. The art is Menu Band's own; only
the scale and button shape are borrowed.

Lives at `slab/menuband/`. Distinct from `slab/menubar-swift/` (the
Claude session menubar; different status item, different process).

## Automated module stress

Run `bash Tests/fuzz/run.sh` from this package on a compute Mac. It uses guarded
Swift builds (two jobs) with Address Sanitizer and Thread Sanitizer, then a
seeded C mutation runner with ASan/UBSan, coverage reporting, and a separate
`leaks --atExit` check. No app bootstrap, audio device, event injection, or UI
interaction. `MB_STRESS_RUNS`, `MB_STRESS_SEED`, and `MB_STRESS_ARTIFACTS` control
the mutation count, reproducible seed, and output directory. This is bounded
randomized testing, not coverage-guided fuzzing; the C entry point can also be
used with libFuzzer when that runtime is installed. Passing checks do not prove
the live app is leak-free or establish its real-time audio deadline performance.

## Output and Air

Keyboard, physical MIDI, direct trackpad audio, and musical release/hammer
timers share the serial `PerformanceExecutor`. AppKit receives visual updates
after musical work; status-item invalidations coalesce to one draw per frame.
UI readouts use small value snapshots and do not wait for engine preparation.
Control code must never synchronously dispatch to main. Tests that submit input
must drain the performance queue before asserting musical state; draining main
alone is insufficient.

The direct build's focused keyboard tap uses annotated events addressed to
Menu Band. It consumes each owned down/up pair once, preserves control-key
ordering, and releases voices when its gate closes. Unavailable event-tap
permission and the sandboxed build retain local AppKit delivery, then enqueue
musical work. AppKit delivery itself can still be delayed in those fallback
paths. Focus keeps output warm alongside the existing percussion/conductor
reasons; leaving one mode does not cancel another mode's warm requirement.

The instrument grid and QWERTY view invalidate only changed state; grid hover
invalidates the old/new cells. Grid cells and idle piano keycaps use bounded
bitmap caches keyed by appearance, scale, geometry and visual state. Live
letters, pressed keys, drum pulses and count-in animation remain dynamic.
The status item receives a flattened bitmap per requested frame so AppKit's
later compositing cannot replay its drawing handler. Unchanged width and
tooltip values are not reassigned.

The Command gesture observer runs on a dedicated event-tap loop and carries
hardware timestamps to main for gesture timing. Menu-bar visibility queries
run on a utility queue with one query in flight and one latest pending request;
obsolete widths are discarded. Negotiation reports pending visibility as
settling until a fresh result arrives. Keep the shared MenuBarFit copies in sync.

Opt-in input timing: set `MBInputLatencyDiagnosticsEnabled` to true in the
`computer.aestheticcomputer.menuband` defaults domain before launch. Set it to `false`
and relaunch to disable. `~/Library/Logs/MenuBand/input-latency.jsonl` and its
previous file are each capped at 2 MiB. Schema 2 contains one-second summaries:
source (`keyboard_tap`, `keyboard_appkit`, or `trackpad_callback`), count, capture/queue/control/
next-render/total delays in milliseconds (p50, p95, max), dropped-measurement
count, timestamp and PID. No keycodes, notes, audio or remote transport.
Keyboard samples cover non-repeated downs that submit local notes; one chord
counts once, after its immediate notes are submitted. Trackpad samples cover
articulation changes, including lifts; their clock starts at the callback.
The boundary is completion of the first output block that **starts after**
submission, including silent blocks. It is a scheduling measurement, not proof
of a particular note's audible onset, and excludes speaker/DAC latency. Bounded
C rings drop diagnostics on overflow without changing notes; render performs
no logging, allocation or locking for this probe. Collectors run on a utility
queue, so UI stalls cannot postpone or duplicate the measurement itself.

The native GM renderer drains a fixed-capacity C atomic command ring without
taking the producer lock or allocating a command array. Overflow rejects new
commands until render discards the backlog and silences the old voices; it
cannot retain an onset whose release was discarded. Pitch targets cross through
an atomic value. Other synth backends retain their existing render handoffs.

Menu Band plays through the selected macOS output, including a Focusrite
Scarlett, without a volume enable switch. The headset menu can pin another
output for Menu Band. Playback binds to that device before the engine starts.
Device-list and system-output changes recheck the route, with a five-second
audit as a fallback. A pinned interface is resolved by UID after reconnect;
automatic output follows the current system default even if the engine's
temporary speaker fallback is still connected.
Focusing Menu Band does not reset the interface or change its sample rate.
Menu Band is an output instrument first. The microphone is a toggle: the
headset button turns monitoring ON or OFF, the choice is remembered across
focus, reconnects, and relaunches, and nothing else opens the mic — plugging in
a Focusrite does not. OFF (the default) never opens a capture stream; playback
continues on its own. Performance focus only mutes an enabled monitor; it does
not reopen capture.
Visualizer and recording taps stay attached; UI visibility only gates their
delivery. **Reset Interface** stops Menu Band's output and capture before flipping the
hardware rate, restores that rate, then reopens input and prepares playback
again. It works even when the raw output unit emits no engine-configuration
notification. The watchdog also requests this reset when a running Scarlett's
hardware clock unexpectedly goes backward or stops advancing for two seconds.
This check works without diagnostic logging. Startup, route/rate changes,
intentional pauses, latency changes and reset settling establish fresh clock
baselines. Automatic resets have a 15-second cooldown and a limit of two per
minute; each needs fresh fault evidence. A Focusrite that drops off the bus and
returns (a USB fault or a replug) gets one stream rebuild three seconds after
it is bound as the output again, capped at two per minute; launch with the
interface already present does not reset. The clock watchdog, the binding
audit and the bindings log read device properties off the main thread, so a
dying interface cannot freeze the keyboard while the HAL waits on it. Silence or pointer entry never triggers
a reset. A progressing clock cannot prove that the analog output is audible,
so the manual command remains available. All clients of the shared device hear
a gap during a hardware reset. Playback/input watchdogs yield until Menu Band
has reopened its streams, and delayed synth builds cannot restart IO mid-reset.
Latency changes stop and reprepare Menu Band's graph at the new buffer size.
The final output node replaces non-finite samples with silence before they
reach CoreAudio's shared mix. Invalid audio or stalled render callbacks trigger
a bounded engine reset on the current output; wake and route changes re-arm
recovery. Intentional idle pauses are excluded. Recovery clears effect tails
and held notes without changing the hardware sample rate.

For local troubleshooting, enable `MBAudioDiagnosticsEnabled` in the app's
defaults before launch. `~/Library/Logs/MenuBand/audio-diagnostics.jsonl`
contains one-second scalar meters for tones, percussion, the main mix, the
final output guard, and the hardware output unit. Each distinguishes measured
silence from missing callbacks or unavailable buffers, and reports non-finite
samples, peak/RMS, callback gaps, and time since the last signal. Snapshots also
include gains, trigger counts, output/monitor IDs, a hashed persistent device
identity, device clock progress, stream state, rate and buffer size. Route,
reset, overload and active-output-client PID changes are timestamped separately.
These diagnostics do not drive recovery or change routing. No audio, MIDI note
content or microphone recording is retained, and nothing is uploaded. The
current and previous logs are capped at 4 MiB each. Disable the same preference
and relaunch to stop diagnostics.
After a dropout, `bash slab/menuband/bin/audio-diagnostics.sh` collects those
files, recent app events, and ten minutes of USB/CoreAudio error and stream
restart events into a local report directory. An optional argument selects
1–60 minutes. It neither resets audio nor uploads the report.

Focus and quit troubleshooting has a separate opt-in:
`defaults write computer.aestheticcomputer.menuband MBSessionDiagnosticsEnabled -bool true`
before the next deliberate launch. Do not restart during a performance to enable
it. Set the same preference to `false` and relaunch to stop collection.
`~/Library/Logs/MenuBand/Session/` holds current and previous JSONL logs (2 MiB
each) and one small lifecycle marker, with owner-only access. Events contain
timestamps, a random per-launch ID, fixed event/reason/source labels and optional
boolean state. They cover app/window activation, capture arm/disarm, event-tap
failure/timeout/re-enable, focus commands and cursor-watchdog exits, sleep/wake,
audio configuration/recovery/reset, SIGTERM and completed shutdown. No key or
note values, modifiers, app names, window titles, audio, or remote analytics are
collected. Writes run on a utility queue capped at 256 pending events; overflow
is dropped so a slow disk cannot block keyboard capture. No render callback logs.

`python3 slab/menuband/bin/session-diagnostics.py` reports log locations, the last
diagnostic session marker, and metadata for the ten latest macOS MenuBand crash
reports. It reads no crash-report contents, changes no app/audio state and uploads
nothing. `clean: false` is normal while running; `previousSessionUnclean` on the
next launch means shutdown was not recorded, which can also mean force-kill,
power loss or failed storage. macOS owns crash reporting; no crash handlers are
installed. Focus notifications describe observed state, while explicit reasons
identify Menu Band's own decisions; an external focus cause can remain unknown.

The direct-download popover's **Air** slider adds White, Brown, or Cabin
background noise: zero is silent, raising it fades the noise in. It shares
the instrument's output engine. Air plays while Menu Band is in front (the
popover open, or keyboard performance focus held) and fades out over 250 ms
when the player leaves for another app; the slider keeps its level, and
returning fades Air back in. The microphone monitor is not affected by this
app-switch gate.
It does not capture or change other apps' audio, open another output engine,
or require system-audio permission. Air bypasses gesture FX and rewind
capture; its level is independent of the instrument mix. It is included in
the full tape mix, but not the dry instrument or microphone stems.
Dragging an active Air slider only updates render parameters. Crossing zero
or leaving/returning to Menu Band wakes an idle engine or permits idle
suspension; adding Air to a running mix
does not invoke recovery. Piano hover only redraws the keyboard and never
queries CoreAudio. The independent timers own diagnostics and fault checks.

Cabin is a gently moving low airplane-like rumble. Filter sweeps a smooth
two-stage low-pass from 60–6000 Hz, defaulting to 160 Hz. Color and filter
are remembered; level starts at zero each launch. The pitched ⇧Space Air
instrument remains separate.

## Trackpad mode cues

Tab cycles FX, drums, and OFF. Each has a short ding: C4 for FX, G4 for drums,
and C3 for OFF. OFF shows no switch graphic or slider, releases the pointer
and click shields, and stays off through note releases and focus changes until
Tab selects another mode.

## Drum kits

Right-click the headphone button and choose **Drum Kit**: Menu Band, Electro,
Salamander, or Hand Percussion. While playing, **⇧←/→** always cycles kits.
Plain ←/→ also cycles kits when either keyboard drum side is enabled or the
last hit was percussion; otherwise it selects melodic instruments.
The choice is remembered and shared by ordinary [ / ] keyboard percussion,
⇧[ / ⇧] TrackDrum keyboard layouts, and the trackpad. Brackets change the
playing layout without changing the kit. Each arrow press advances once;
holding an arrow does not run through the kits.
Each switch shows the number and name for two seconds: **1 · Menu Band**,
**2 · Electro**, **3 · Salamander**, **4 · Hand Percussion**. The same labels
appear in the menu.

Salamander maps the five zones, center outward, to acoustic kick, low tom,
snare, closed hi-hat, and ride. Hand Percussion maps them to cajón, conga,
bongo, shaker, and claves. Each pad alternates two recorded hits. This is a
curated one-shot bank, not an SFZ importer or the full velocity-layer library.
The five sounds cover all twelve keyboard slots, with related slots sharing
a pad: kick → center, block → tom/conga, snare/clap → snare/bongo, hats →
hat/shaker. Menu Band retains its original twelve synthesized keyboard drums.
Samples are decoded before audio starts, folded to mono for positional pan,
and loudness-matched against the original membrane. No downloads occur in
Menu Band. Sample credits, licenses, source URLs, and original filenames ship
in `Sources/MenuBand/Resources/drum-kits/`.

## Piano sources inside `1

The custom piano slot stays **`1**. Click its displayed name (or its `1 cell
again) to choose **1 · Salamander Grand**, **2 · Steinway B**, or
**3 · Yamaha Upright**. **Option-←/→** cycles and auditions the sources while
`1 is active, including with a keyboard drum side enabled. **Shift-←/→**
still changes only the drum kit. Each source change shows its name, plays the
same C-major chord, and is remembered across instrument changes and relaunch.
The source menu's **All Instruments…** returns to the complete chooser.

Steinway and Yamaha use VCSL CC0 recordings, prepared as mono 48 kHz float32
anchors with one velocity layer and three-second decays, matching the existing
Salamander format. The 42 Steinway and 13 Yamaha anchors retain their sample
pitch mappings; one gain per bank matches middle-register attacks to Salamander.
This is a bundled preview selection. It does not import arbitrary SFZ/SF2 packs.
`bin/prepare-piano-sources.py` rebuilds the pinned sources and their checksum
manifest in `Sources/MenuBand/Resources/piano-sources/`.

## Juke

The full JukeWizard listening surface now ships as **Juke** inside the
direct-download Menu Band: library playback, ratings and timestamped notes,
Spotify, DJ decks, room audio, cloud, work status, and the local control socket.
Choose the spinning disc in the popover footer. Its accessible name remains
“Open Menu Band Juke.” Menu Band owns the process and status item; Juke opens
as a lazy window and does not create another menu-bar item.

The implementation remains in `juke-wizard/` as the reusable
`MenuBandJuke` Swift product. It has no executable product, application menu,
Dock identity, or status item of its own. The `jukewizard` shell command is a
control/open compatibility doorway into the running Menu Band process.
`install.sh` retires the former standalone binary and LaunchAgent under
`~/.local/share/menuband/migrations/` for recovery.

The sandboxed App Store subset does not include Juke because its filesystem,
local-socket, and process-audio features exceed that build's current contract.

## Layout

```
slab/menuband/
├── Package.swift              SwiftPM manifest. No external deps —
│                              uses AppKit + Carbon hotkeys + AVFoundation.
├── install.sh                 Production build. Compiles release →
│                              wraps in .app bundle → signs with
│                              Developer ID → loads launchd agent.
├── Info.plist                 Bundle metadata (LSUIElement = YES).
├── MenuBand.entitlements      Hardened Runtime, no exceptions.
├── computer.aestheticcomputer.menuband.plist.tmpl
│                              launchd template (KeepAlive, RunAtLoad).
├── Sources/MenuBand/
│   ├── main.swift             Entry point. setActivationPolicy(.accessory).
│   ├── AppDelegate.swift      Status item, hotkeys, popover lifecycle,
│   │                          click-away monitors.
│   ├── MenuBandController.swift
│   │                          Audio/MIDI engine + state machine
│   │                          (octave, instrument, key map, etc.).
│   ├── MenuBandPopover.swift  All popover UI (~2000 LOC). Iterated on
│   │                          most often → primary watch-reload target.
│   ├── PianoWaveformWindow/   Floating "play palette" panel.
│   │                          Liquid-glass NSPanel; collapsed strip +
│   │                          expanded keyboard/visualizer.
│   ├── KeyboardIconRenderer.swift
│   │                          Status-item icon drawing (the inline
│   │                          piano keys). Hit-testing for clicks.
│   ├── Localization.swift     EN/ES tables + .didChange notification
│   │                          that triggers full popover rebuild.
│   ├── GarageBandLibrary.swift / GeneralMIDI.swift
│   │                          GM patch metadata + display names.
│   └── (helpers)              Hover, hotkeys, MIDI, synth, shortcuts.
├── bin/
│   ├── dev.sh                 Fast debug build + run (no signing).
│   ├── watch-reload.sh        Auto rebuild + restart on save.
│   ├── instrument-cards.mjs   FLUX → IG-square mnemonic deck builder.
│   └── instrument-card-compose.py
└── assets/
    └── instrument-cards/      Generated 1:1 instrument deck.
```

## Build + run

### Fedora (GNOME Shell 51)

The `fedora/` extension adds a playable octave to the top bar. Click a piano
key to play it through PipeWire. Open the arrow to choose octave 3, 4, or 5.
While the menu is open, `Z S X D C V G B H N J M Q` play C through the next C
in semitone steps. Escape closes the menu.

From `slab/menuband/`, package and install it for the current user:

```bash
gnome-extensions pack fedora --force --out-dir=/tmp
gnome-extensions install --force /tmp/menuband@aesthetic.computer.shell-extension.zip
gnome-extensions enable menuband@aesthetic.computer
```

If GNOME reports that the installed extension does not exist, sign out and back
in, then run the enable command. The instrument uses `pw-play` from Fedora's
`pipewire-utils` package.

### Production (signed, launchd-managed)

```bash
./install.sh
```

What it does:
1. `swift build -c release`.
2. Wraps the binary in `~/Applications/Menu Band.app`.
3. Signs with Developer ID Application (or self-signed if absent).
4. Writes `~/Library/LaunchAgents/computer.aestheticcomputer.menuband.plist`.
5. `launchctl load`s the plist (KeepAlive + RunAtLoad).

Logs:
```bash
tail -f /tmp/menuband.err   # stderr
tail -f /tmp/menuband.out   # stdout
```

### Iterate on UI: watch-reload (recommended)

For popover/UI iteration. Save a `.swift` file → automatic rebuild +
relaunch + popover reopens. Cycle is ~2-5 seconds for incremental
builds. State that survives the restart: nothing inside the process,
but the popover auto-reopens via the existing
`computer.aestheticcomputer.menuband.showPopover` distributed
notification, so it *feels* immediate for visual iteration.

```bash
./bin/watch-reload.sh           # watch all Sources/
./bin/watch-reload.sh popover   # narrow to popover + Localization
```

Requires `fswatch` (`brew install fswatch`).

### Iterate on logic: dev.sh (manual restart, faster build)

```bash
./bin/dev.sh
```

What it does:
1. Stops the launchd-managed production daemon.
2. Builds debug (no optimization, faster) and runs the unsigned binary
   directly via `swift run -c debug --scratch-path .build-debug`.
3. No bundle wrapping, no signing, no launchd — just the binary.

After Ctrl-C, run `./install.sh` to put the signed daemon back.
Subsequent re-runs of `dev.sh` rebuild incrementally (~2-5s).

## Why no hot-reload

Tried `johnno1962/HotReloading` and `johnno1962/InjectionLite` (the
SwiftPM-friendly variant) for true in-place dylib injection. Both
fundamentally rely on parsing Xcode's `.xcactivitylog` files to derive
per-file compile commands. SwiftPM emits `.build/debug.yaml` instead,
which the injector doesn't read. The InjectionLite class loads into
the binary fine, but its `LogParser` finds no logs and bails silently.

Workarounds available, none clean:
- Wrap the project in an `.xcodeproj`, build it once via Xcode, then
  let InjectionLite pick up the resulting xcactivitylog. Means
  maintaining a parallel Xcode project alongside Package.swift.
- Write a custom in-process file watcher that runs `swift build` and
  manually loads the resulting object file via `dlopen`. Real work.

For now, `watch-reload.sh` is the iteration path. ~2-5s per cycle
with auto-reopen makes it feel close enough to live-reload for the
popover work that takes most of the iteration time.

## Architectural notes for agents

**Singletons.** `popover` is a single `NSPopover`. The expanded floating
keyboard is a single `PianoWaveformPanel` managed by
`PianoWaveformWindowDelegate`. If you see "two liquid-glass things on
screen", it's the popover + the panel both rendering, not duplicates of
either. `toggleFocusCaptureFromShortcut` (AppDelegate.swift) defers
panel show by one runloop tick when the popover was open so AppKit can
finish tearing it down before the panel materializes.

**Popover behavior.** `popover.behavior = .applicationDefined` because
clicks on the menubar piano keys would count as "outside" the popover
under `.transient` and dismiss it during play. Custom click-away
monitor in `AppDelegate.closePopover` handles dismissal manually.

**Language-change rebuild path.** Posting `Localization.didChange`
triggers `rebuildPopoverForLanguageChange()`, which closes the popover,
runs `installPopoverVC()` to build a fresh VC against the new locale,
and reopens it if it was visible. Same path runs every time
`watch-reload.sh` reposts the showPopover notification after relaunch.

**Update notices.** Fleet updates compare compiled and packaged inputs, not
sparse-checkout roots; unrelated `slab/bin` tools, marketing, and tests do not
trigger an update. Both update and failure notices are nonmodal. Before opening,
they release keyboard capture, drum click shields, and the pointer. Escape,
Later/OK, and close dismiss them; returning to keyboard play also dismisses them.
Update installers retain the host's resource guard on PATH.

**Hardened Runtime.** Release builds opt into Hardened Runtime *without*
exceptions. CoreMIDI, AVAudioEngine, CGEventTap, and Carbon
`RegisterEventHotKey` all work under default Hardened Runtime. Don't
add exceptions unless you've demonstrated they're required.

## Squawk — voice dictation (⌘⌃⌥`)

A push-to-talk mic that transcribes speech
**on-device** with Apple's `Speech` framework and drops the text into
whatever app is frontmost — built for dictating into a terminal / Claude
Code without leaving the keyboard, but it types into any focused text
field. Lives in `MenuBandSquawk.swift` (self-contained: recognizer +
`CGEvent` unicode text injector), wired from `AppDelegate`.

**Why it's cheap to add here.** Menu Band already owns the whole rig:
the `audio-input` entitlement is in *both* `MenuBand.entitlements` and
`MenuBand-AppStore.entitlements`; `MenuBandSampleVoice`/`MenuBandMicTempo`
already tap the mic `inputNode`; `KeyEventTap` already types into the
focused app; `GlobalHotkey` already registers system shortcuts; and the
About window already persists feature flags via `UserDefaults` checkboxes
(`toggleTapeFeature`/`togglePercussionSplit`). Dictation is those parts
re-composed plus one new framework (`Speech`).

**Design decisions**

- **On-device, no account.** `SFSpeechAudioBufferRecognitionRequest` with
  `requiresOnDeviceRecognition = true` — offline, free, zero backend, in
  keeping with Menu Band's no-server character. (Claude Code's own
  `/voice` is cloud + a Claude.ai account; this is the local path.)
  Needs `NSSpeechRecognitionUsageDescription` (+ the existing mic desc)
  in `Info.plist` and a one-time auth prompt.
- **Separate `AVAudioEngine`.** Dictation runs its own engine + input tap
  so it never fights the sampler's `recordEngine` tap on bus 0.
- **Right-hand trigger.** `⌥⌘/` (and `⌥⌘?`) starts listening; Escape (claimed
  system-wide only while listening) or the same key ends the take. Never
  hold-to-talk, so both hands can play while speaking. The mic stays open
  0.35 s past the stop and the transcript waits up to 2 s for the
  recognizer's final result, so the last word is not cut. `SquawkOSD` shows
  the live words and mic trace centered, then flies them to the front window
  before typing. `FocusCueBeep` rises on start and falls on stop.
- **Trigger.** Default `⌘⌃⌥` + `` ` `` (`kVK_ANSI_Grave`), matching the
  ⌘⌃⌥-letter family the other shortcuts use. **Push-to-talk**: hold to
  listen, release to finalize + inject. `GlobalHotkey` gained an
  `onRelease` callback (registers `kEventHotKeyReleased`); `MenuBandSquawk`
  guards a `wantsListening` desired-state so a release that lands mid-auth
  cancels the pending start instead of stranding the mic. The popover 🦜
  cell and fullscreen button stay **click-to-toggle** (a click can't hold).
- **Off by default, gated by an Advanced flag.** About-window checkbox
  writes `MenuBandSquawk.enabledDefaultsKey`; the hotkey only registers
  when it's on. Keeps the mic dormant for users who don't want it.
- **Sandbox reality (DMG-only for typing).** `CGEvent` keystroke
  injection is forbidden in the App Store sandbox — same wall as the
  Notepat/Ableton typing modes — so the *type-into-focused-app* path is
  `#if !MAC_APP_STORE`. The MAS build can still transcribe; it just can't
  type into other apps.

**The mic-cell homogenization.** *Done (popover):* a 🦜 MIC cell at the
LEFT edge of the top row in `InstrumentListView` (`InstrumentMapView.swift`)
— pink, mirroring `sampleRect`'s special-cell pattern (`micRect` +
`isMicHit` + `mouseDown` branch + draw block + `onMicCommit`). It only
appears when the Advanced flag is on (`squawkEnabled`), fills while
`squawkListening`, and toggles dictation. Wiring lives in
`CollapsedPianoWaveformView`: `onMicCommit` posts
`.menuBandSquawkToggleRequested`; AppDelegate toggles and broadcasts
`.menuBandSquawkStateChanged`; the cell also watches
`.menuBandSquawkEnabledChanged` so it shows/hides live. Decoupled by
notification — the grid view never touches the dictation engine.

*Done (fullscreen):* the Expanded view (`ExpandedPianoWaveformView`) draws
its own custom liquid surface — it does NOT reuse `InstrumentListView` — so
Squawk there is a **"Squawk" toggle button** in the mode row (next to
Gamepad / LLMs), `mic` SF Symbol, hidden unless enabled. Same notification
seam: click posts `.menuBandSquawkToggleRequested`; the button's pushed
state follows `.menuBandSquawkStateChanged`; visibility follows
`.menuBandSquawkEnabledChanged`.

*Deliberately NOT built — "Ask / LLM prompt" mode.* The original idea was a
third cell mode that queues the transcript as an LLM prompt. But
`LLMGuideWindow` is a **static copy-paste guide**, not an interactive input
— there is no in-app LLM chat surface to feed. And in practice **Dictate
already *is* the "prompt an LLM" path**: when Claude Code (or any LLM CLI)
is the frontmost app, talking types the prompt straight into it. A separate
Ask mode would either duplicate Dictate or require a whole LLM chat UI. If
that surface ever exists, the seam is ready: swap
`MenuBandSquawk.onFinalText` to route the transcript instead of typing it.

See "Where popover controls ACTUALLY render" in the menuband memory before
adding AppKit controls — many stacks here are built-but-dropped.

## Common tasks

| Task | Command |
| --- | --- |
| Build + reinstall signed app | `./install.sh` |
| Auto rebuild + restart on save | `./bin/watch-reload.sh` |
| Manual debug build + run | `./bin/dev.sh` |
| Tail logs | `tail -f /tmp/menuband.err` |
| Force kill running daemon | `pkill -f "/MenuBand$"` |
| Stop launchd daemon | `launchctl unload ~/Library/LaunchAgents/computer.aestheticcomputer.menuband.plist` |
| Generate instrument cards | `node bin/instrument-cards.mjs` |

## Notation

This file is the source of truth. `README.md` is a symlink to it so
GitHub renders it as the project landing page.
