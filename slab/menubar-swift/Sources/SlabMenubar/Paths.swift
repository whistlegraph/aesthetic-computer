import Foundation

enum Paths {
    static let home = ProcessInfo.processInfo.environment["HOME"] ?? NSHomeDirectory()

    static var slabHome: String {
        ProcessInfo.processInfo.environment["SLAB_HOME"] ?? "\(home)/.local/share/slab"
    }

    static var slabBin: String {
        ProcessInfo.processInfo.environment["SLAB_BIN"] ?? "\(home)/.local/bin"
    }

    /// The aesthetic-computer checkout — used to launch repo tooling
    /// (e.g. the RFA voice-recording wizard) from the menubar.
    static var acRepo: String {
        ProcessInfo.processInfo.environment["AC_REPO"] ?? "\(home)/aesthetic-computer"
    }

    /// Cached near-black + status-glow PNGs set as the macOS desktop
    /// picture (aggregate Claude status, matching the menubar icon).
    static var desktopWallpaperDir: String { "\(slabHome)/wallpaper/desktop" }
    /// The user's pre-slab desktop picture path, captured once before slab
    /// ever overwrites it, so it can be restored when theme-by-status is
    /// off or no sessions are live.
    static var desktopOriginalFile: String { "\(desktopWallpaperDir)/.original" }

    /// Generic iMessage bridge (contact lives in the untracked config below,
    /// never in tracked code).
    static var imsgHelper: String { "\(slabBin)/imsg" }
    static var imsgConfig: String { "\(home)/.config/slab/imsg.json" }
    static var signalHelper: String { "\(slabBin)/signal" }
    static var signalConfig: String { "\(home)/.config/slab/signal.json" }
    /// Event/source → prox routes. iMessage contact keys remain compatible;
    /// custom producers declare their own source metadata, never executable code.
    static var loopboyConfig: String { "\(home)/.config/slab/loopboy.json" }

    /// `zzz` parks idle prompt processes while preserving enough provider
    /// state to wake them back into tracked terminals. The config is private
    /// host policy; sleeping entries are runtime state under slabHome.
    static var zzzConfig: String { "\(home)/.config/slab/zzz.json" }
    static var zzzDir: String { "\(slabHome)/state/zzz" }
    static var zzzHelper: String {
        let installed = "\(slabBin)/zzz"
        return FileManager.default.isExecutableFile(atPath: installed)
            ? installed : "\(acRepo)/slab/bin/zzz"
    }

    /// Asana bridge for the task submenu. The Personal Access Token lives in
    /// the untracked config below (never in tracked code) — same convention as
    /// imsgConfig. The helper prints a JSON tree of assigned, incomplete tasks
    /// grouped by project.
    static var asanaHelper: String { "\(slabBin)/asana" }
    static var asanaConfig: String { "\(home)/.config/slab/asana.json" }

    /// Deploy-status bridge for the Deploy submenu. The watched repos and an
    /// optional GitHub PAT live in the untracked config below (never in tracked
    /// code) — same convention as asanaConfig. The helper reads Cloudflare
    /// "Workers Builds" GitHub check-runs and prints a per-environment JSON
    /// deploy summary (deployed / building / failing).
    static var deployStatusHelper: String { "\(slabBin)/deploy-status" }
    static var deployStatusConfig: String { "\(home)/.config/slab/deploy-status.json" }

    /// Iris mission watcher for the Iris submenu. The fleet (machine names,
    /// ssh aliases, board URL) lives in the untracked config below (never in
    /// tracked code) — same convention as asanaConfig. The helper reads each
    /// machine's badge + the controller's state over ssh and prints one JSON
    /// summary line.
    static var irisHelper: String { "\(slabBin)/iris" }
    static var irisConfig: String { "\(home)/.config/slab/iris.json" }
    /// Avatar PNG the iris helper caches from the controller machine, drawn
    /// as the optional second status item ("Iris Icon" in the Work menu).
    static var irisAvatar: String { "\(slabHome)/iris/avatar.png" }
    /// UserDefaults key for the "Iris Icon" checkbox.
    static let irisIconDefaultsKey = "slab.irisIcon"

    /// OVERTIME — autonomous task execution on machines armed as overtime
    /// workers. The flag file is shared with the desktop badge (right-click
    /// the avatar) and the worker LaunchAgent; the menubar is a third toggle
    /// surface for the same state. Only armed machines (untracked config
    /// below exists) show the menu item — machine identity stays out of
    /// tracked code, same convention as imsgConfig.
    static var overtimeConfig: String { "\(home)/.config/fuser-overtime/config.json" }
    static var overtimeFlag: String { "\(home)/.local/share/desktop-badge/overtime" }
    static var overtimeStatus: String { "\(home)/.local/share/desktop-badge/overtime-status" }

    /// Deskflow KVM management. Role ("server"/"client"), display label, and
    /// the launchd agent name live in untracked config so machine roles never
    /// appear in tracked code (same convention as imsgConfig). JSON shape:
    ///   { "enabled": true, "role": "server", "label": "Deskflow",
    ///     "agent": "computer.aesthetic.deskflow" }
    static var deskflowConfig: String { "\(home)/.config/slab/deskflow.json" }
    /// Fleet identity + screen name written by deskflow-handoff/install.sh.
    static var deskflowHandoffConfig: String { "\(home)/.config/slab/deskflow-handoff.json" }
    /// The shared links graph installed on every Deskflow host.
    static var deskflowServerConfig: String { "\(home)/Library/Deskflow/deskflow-handoff-server.conf" }
    /// Carries the active controller address while this host is a client.
    static var deskflowClientRoleConfig: String { "\(home)/Library/Deskflow/Deskflow-client-role.conf" }
    /// Wake/reconcile the local Deskflow seat or, on a controller, the fleet.
    static var deskflowSeatReady: String { "\(slabBin)/deskflow-seat-ready" }
    /// Where the Deskflow server/client LaunchAgent writes its log (matches
    /// the StandardOutPath in computer.aesthetic.deskflow.plist).
    static var deskflowLog: String { "\(home)/Library/Logs/deskflow-core.log" }

    /// Extra mbsync accounts beyond the AC-owned set (ac/jas/sotce/quiltnet),
    /// loaded from untracked config so client identities never live in tracked
    /// code — same convention as imsgConfig above. JSON shape:
    /// [{ "account": "<mbsync-channel>", "label": "<menu label>" }].
    static var mailAccountsConfig: String { "\(home)/.config/slab/mail-accounts.json" }

    static var activePromptsDir: String { "\(slabHome)/state/active-prompts" }
    static var awaitingPromptsDir: String { "\(slabHome)/state/awaiting-prompts" }
    static var activeSubagentsDir: String { "\(slabHome)/state/active-subagents" }
    /// PreToolUse/PostToolUse heartbeat markers (one per session while a tool
    /// is mid-execution). Lets the menubar tell "long tool still running"
    /// (stay green) apart from "interrupted / idle at the prompt".
    static var runningToolsDir: String { "\(slabHome)/state/running-tools" }
    static var soundsDir: String { "\(slabHome)/sounds" }
    static var lidLog: String { "\(slabHome)/logs/lidalive.log" }

    /// `frame` capture handshake (see FrameCapture.swift). The CLI on the
    /// controlling Mac drops `frame.req` over SSH; the menubar app produces
    /// `frame.out.json` (pixels + OCR + AX + meta) and touches `frame.done`.
    static var frameReq: String { "\(slabHome)/state/frame.req" }
    static var frameOut: String { "\(slabHome)/state/frame.out.json" }
    static var frameOutJpg: String { "\(slabHome)/state/frame.out.jpg" }
    static var frameDone: String { "\(slabHome)/state/frame.done" }
    /// A click-through staged target writes here when the human taps the
    /// highlighted control directly. The controller consumes the matching
    /// approval id, completing the still-pending tool call that staged it.
    static var frameManualAction: String { "\(slabHome)/state/frame.manual-action.json" }

    /// `reel` video capture handshake (see ScreenRecord.swift) — the moving-picture
    /// sibling of `frame`. The controller drops a JSON `reel.req`
    /// ({action:"start"|"stop"}); the menubar streams to `reel.out.mp4`, keeps
    /// `reel.state` current, and touches `reel.done` when the action settles.
    static var reelReq: String { "\(slabHome)/state/reel.req" }
    static var reelState: String { "\(slabHome)/state/reel.state" }
    static var reelOutMp4: String { "\(slabHome)/state/reel.out.mp4" }
    static var reelDone: String { "\(slabHome)/state/reel.done" }

    static var mailDir: String {
        ProcessInfo.processInfo.environment["AC_MAIL_MAILDIR"] ?? "\(home)/.mail-all"
    }
    static var mailSyncLog: String { "\(mailDir)/sync.log" }

    static var daemonPlist: String { "\(home)/Library/LaunchAgents/computer.slab.daemon.plist" }
    static var menubarPlist: String { "\(home)/Library/LaunchAgents/computer.slab.menubar.plist" }
    static var claudeSleep: String { "\(slabBin)/claude-sleep" }
    static var stayAwakeFlag: String { "\(slabHome)/state/stay-awake" }

    /// "Start Call" recorder + state file. The shell wrapper at
    /// slab/bin/slab-call-record owns the ffmpeg subprocess and writes the
    /// state file; the menubar only reads it. meetingsCli is the node
    /// pipeline that ingests the WAV into meetings/<slug>/.
    static var slabCallRecord: String { "\(slabBin)/slab-call-record" }
    static var meetingRecordingState: String { "\(home)/.ac-meeting-recording.json" }
    static var meetingsCli: String { "\(acRepo)/meetings/cli.mjs" }
    static var meetingsDir: String { "\(acRepo)/meetings" }

    static var passphraseSocket: String { "\(home)/.ac-daemon.sock" }

    static var ambientFlag: String { "/tmp/slab-ambient-active" }
    /// Persistent mute flag. When this file exists, claude-stop.sh skips
    /// chimes and stops ambient instead of starting it. Toggled from the
    /// menubar's "Mute ambient sonification" item.
    static var muteFlag: String { "\(slabHome)/state/muted" }
    /// Opt-in adaptive resource balloon (CPU, RAM, network, SSD, GPU).
    static var resourceGraphFlag: String { "\(slabHome)/state/resource-graph" }
    /// Written by performance-guard while the host exceeds a CPU, memory,
    /// swap, display, build, or session budget. Expensive decoration pauses.
    static var performancePressureFlag: String { "\(slabHome)/performance/pressure-active" }
    /// When this file exists, restored / restarted Claude windows are
    /// auto-tiled across the main display in a grid sized by the window
    /// count, with the Terminal font scaled so no cell is too cramped.
    static var autoTileFlag: String { "\(slabHome)/state/auto-tile" }
    /// When this file exists, the tile font is shrunk well below the
    /// "comfortable from typical distance" size — for sitting close to the
    /// screen and wanting more content per pane.
    static var nearTextFlag: String { "\(slabHome)/state/tile-near" }
    /// When this file exists, the tile font shrinks further still — for
    /// cramming many panes onto one screen at the edge of legibility.
    /// Tiny takes priority over near when both are set.
    static var tinyTextFlag: String { "\(slabHome)/state/tile-tiny" }
    /// Last exact font size chosen by the shared terminal tiler. Native prompt
    /// hosts such as Aesel follow this so all prompt surfaces use one scale.
    static var promptTextSizeState: String { "\(slabHome)/state/prompt-text-size.json" }
    /// When this file exists, each Terminal window matching a live Claude
    /// session is re-themed by status (working/awaiting), so a wall of
    /// terminals reads as a status display at a glance.
    static var themeByStatusFlag: String { "\(slabHome)/state/theme-by-status" }
    /// When this file exists (and iTerm2 is installed), every slab-spawned
    /// Claude session (restore-threads, restart-all) opens in iTerm2 rather
    /// than Terminal.app — even while the user is typing in a Terminal
    /// window. Toggled from the menubar's "Spawn in iTerm2".
    static var preferItermFlag: String { "\(slabHome)/state/prefer-iterm" }

    /// When this file exists, status themes use the *light* (bright,
    /// sunlight-readable) palettes regardless of the macOS Auto-appearance
    /// schedule — so the wall stays readable outdoors even after the system
    /// has flipped to Dark for the evening.
    static var forceBrightFlag: String { "\(slabHome)/state/force-bright" }

    /// The Terminal profiles (default, startup; one per line) new windows were
    /// born on before theme-by-status made Slab's page the birth profile.
    static var terminalBirthOriginalFile: String { "\(slabHome)/state/terminal-birth-original" }

    /// When this file exists, each live Claude session's terminal window wears
    /// a per-prompt "sigil" badge (SigilRenderer) in its top-right corner — a
    /// deterministic little star hashed from the prompt, so every prompt has a
    /// glanceable shape-identity. Toggled from the menubar's "Prompt sigils"
    /// item; sibling to theme-by-status (colour) but at the per-prompt grain
    /// (shape).
    /// Prompt sigils are ON by default (they always run with slab); this marker
    /// exists only when the user has explicitly turned them OFF from the menu.
    static var promptSigilsDisabledFlag: String { "\(slabHome)/state/prompt-sigils-off" }

    /// The ⌃⌃ zoom lens. On by default, like the sigils — this marker exists
    /// only once someone has explicitly turned it off, which is worth having
    /// because the lens takes over the pointer and someone hitting it by
    /// accident wants a way out that survives a relaunch.
    static var zoomLensDisabledFlag: String { "\(slabHome)/state/zoom-lens-off" }

    /// Status sounds — a short synthesized cue when a tracked prompt finishes,
    /// asks for input, or disconnects (PromptStatusSound). On by default and
    /// independent of the ambient mute, which silences the hooks' TTS/pad
    /// layer; this marker exists only once turned off from the menu.
    static var statusSoundsDisabledFlag: String { "\(slabHome)/state/status-sounds-off" }

    /// Rax awareness — tones and words when someone enters Rax, walks or
    /// leaves (RaxAwareness.swift). Off until switched on from the menu, so a
    /// fresh Slab asks rax.ac nothing; the words have their own off switch,
    /// and every event is kept with its time in the log.
    static var raxAwarenessFlag: String { "\(slabHome)/state/rax-awareness" }
    static var raxSpeechDisabledFlag: String { "\(slabHome)/state/rax-speech-off" }
    static var raxAwarenessLog: String { "\(slabHome)/state/rax-awareness.log" }
    /// Sung lines for the words, one file an event and a name (RaxEvent.clip).
    /// A machine with a `rax-voice` helper on its bin path has missing ones
    /// made in the background; without it the system voice says the words.
    static var raxVoiceDir: String { "\(slabHome)/sounds/rax" }
    static var raxVoiceHelper: String { "\(slabBin)/rax-voice" }

    /// Game Mode — the GeForce NOW switch (GameMode.swift). Presence of the
    /// flag means engaged; the root awdl helper reads this exact path, so it
    /// is the handshake between the menubar and the daemon as well as the
    /// menu's own state. The auto flag is opt-in, absent by default.
    static var gameModeFlag: String { "\(slabHome)/state/game-mode" }
    /// Pad Hand — a picked-up game controller is the pointer (PadHand.swift).
    /// On by default; this marker exists only once it is turned off from the
    /// menu, for someone whose pad is only ever for games.
    static var padHandDisabledFlag: String { "\(slabHome)/state/pad-hand-off" }
    static var gameModeAutoFlag: String { "\(slabHome)/state/game-mode-auto" }
    /// AirDrop discoverability as it was before game mode turned it off,
    /// so leaving the mode restores the user's setting instead of a guess.
    static var airDropStash: String { "\(slabHome)/state/game-mode-airdrop" }
}

enum Tools {
    static let candidates: [String: [String]] = [
        "tailscale": [
            "/opt/homebrew/bin/tailscale",
            "\(Paths.home)/.local/bin/tailscale",
            "/usr/local/bin/tailscale",
        ],
        "mbsync":    ["/opt/homebrew/bin/mbsync", "/usr/local/bin/mbsync"],
        "mu":        ["/opt/homebrew/bin/mu", "/usr/local/bin/mu"],
    ]

    static func resolve(_ name: String) -> String? {
        for path in candidates[name] ?? [] {
            if FileManager.default.isExecutableFile(atPath: path) { return path }
        }
        let pathEnv = ProcessInfo.processInfo.environment["PATH"] ?? ""
        for dir in pathEnv.split(separator: ":") {
            let candidate = "\(dir)/\(name)"
            if FileManager.default.isExecutableFile(atPath: candidate) { return candidate }
        }
        return nil
    }
}
