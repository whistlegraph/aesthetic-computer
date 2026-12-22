import AppKit

enum MenuBuilder {
    static func build(
        state: StateSnapshot,
        mailStatus: String,
        imsgStatus: String,
        imsgConfigured: Bool,
        signalStatus: String,
        signalConfigured: Bool,
        asana: AsanaState,
        deploy: DeployStatusState,
        iris: IrisState,
        target: AppDelegate
    ) -> NSMenu {
        let menu = NSMenu()
        populate(
            menu,
            state: state,
            mailStatus: mailStatus,
            imsgStatus: imsgStatus,
            imsgConfigured: imsgConfigured,
            signalStatus: signalStatus,
            signalConfigured: signalConfigured,
            asana: asana,
            deploy: deploy,
            iris: iris,
            target: target
        )
        return menu
    }

    /// Rebuild `menu`'s contents in place from the latest cached state.
    /// Cheap, main-thread, in-memory work (no shelling out) — called from
    /// `menuNeedsUpdate(_:)` the instant before the menu displays, so the
    /// menu is always fresh on open without ever being swapped while tracked.
    static func populate(
        _ menu: NSMenu,
        state: StateSnapshot,
        mailStatus: String,
        imsgStatus: String,
        imsgConfigured: Bool,
        signalStatus: String,
        signalConfigured: Bool,
        asana: AsanaState,
        deploy: DeployStatusState,
        iris: IrisState,
        target: AppDelegate
    ) {
        menu.removeAllItems()
        menu.autoenablesItems = false

        let statusSuffix = state.inputNotificationCount > 0
            ? " · \(state.inputNotificationCount) waiting"
            : ""
        menu.addItem(info("Slab · \(state.statusLine)\(statusSuffix)"))
        menu.addItem(.separator())

        let agents = NSMenu()
        appendPopRenders(to: agents, state: state)
        appendClaude(to: agents, state: state, target: target)
        agents.addItem(buildZzz(state: state, target: target))
        agents.addItem(info("Subagents in flight: \(state.activeSubagents)"))
        agents.addItem(.separator())
        agents.addItem(buildWindowLayout(state: state, target: target))
        agents.addItem(buildAgentAppearance(state: state, target: target))
        let closeTerm = item("Close front terminal window",
                             selector: #selector(AppDelegate.closeFrontTerminal),
                             target: target)
        closeTerm.toolTip = "Close the frontmost Terminal or iTerm2 window. If auto-tile is on, the remaining windows re-tile."
        agents.addItem(closeTerm)
        menu.addItem(section(agentTitle(state), symbol: "person.2.fill", submenu: agents))

        let inbox = NSMenu()
        inbox.addItem(info("iMessage + Signal · \(state.inputNotificationCount) un-ingested"))
        inbox.addItem(buildMail(status: mailStatus, target: target))
        inbox.addItem(buildImsg(status: imsgStatus, configured: imsgConfigured, target: target))
        inbox.addItem(buildSignal(status: signalStatus, configured: signalConfigured, target: target))
        let inboxTitle = state.inputNotificationCount > 0
            ? "Inbox: \(state.inputNotificationCount) waiting"
            : "Inbox: clear"
        menu.addItem(section(inboxTitle, symbol: "tray.full.fill", submenu: inbox))

        menu.addItem(buildLoopboy(state: state, target: target))
        menu.addItem(buildRax(target: target))

        let work = NSMenu()
        work.addItem(buildAsana(state: asana, target: target))
        work.addItem(buildDeploy(state: deploy, target: target))
        work.addItem(buildIris(state: iris, target: target))

        appendOvertime(to: work, target: target)
        menu.addItem(section("Work", symbol: "checkmark.circle.fill", submenu: work))

        let fleet = NSMenu()
        fleet.addItem(buildSystem(state: state, target: target))
        fleet.addItem(buildTailnet(state: state, target: target))
        fleet.addItem(info(browserLine()))
        fleet.addItem(buildGameMode(state: state, target: target))
        if state.deskflow.configured {
            fleet.addItem(buildDeskflow(state: state, target: target))
        }
        menu.addItem(section("Fleet & System", symbol: "network", submenu: fleet))

        let media = NSMenu()
        media.addItem(buildPdf(target: target))
        media.addItem(buildVideo(target: target))
        media.addItem(buildAudio(target: target))

        // Reels player — the oskiewar reel factory's management window:
        // play staged renders and read each post's Instagram insights,
        // all from local JSON (ReelsPlayerView.swift / ReelStats.swift).
        let reels = item("Reels player",
                         selector: #selector(AppDelegate.openReelsPlayer), target: target)
        reels.toolTip = "Preview rendered reels and their per-post insights, read from the local publish ledger + staged queue."
        media.addItem(reels)

        // Request for Audio — sing a /pop melody, one note at a time. The
        // wizard plays the pitch + shows the word per note, records, then
        // recompiles the track and plays it back.
        let rfa = item("🎙 Request for Audio — sing “hum”",
                       selector: #selector(AppDelegate.requestForAudio(_:)), target: target)
        rfa.representedObject = "hum"
        rfa.toolTip = "Open the RFA wizard in iTerm2 — sing the 'hum' melody note by note, then hear it recompiled."
        media.addItem(rfa)

        // Call recording — captures mic (+ system audio if an aggregate
        // device is wired) to a WAV in ~/Documents/Shelf/meetings/. On stop
        // the WAV is handed off to meetings/cli.mjs which transcribes,
        // detects whistlepops, and builds an arxiv-style PDF.
        media.addItem(buildCall(state: state, target: target))
        menu.addItem(section("Media & Capture", symbol: "play.rectangle.fill", submenu: media))

        let mac = NSMenu()
        // Tidy a scattered desktop of Stickies notes into a tight collapsed
        // column in the top-left via Stickies' own "Arrange By" command.
        let stackSticky = item("Arrange Stickies (collapse + top-left)",
                               selector: #selector(AppDelegate.stackStickies),
                               target: target)
        stackSticky.toolTip = "Run Stickies' built-in Arrange By (Color) with Collapse All — packs all notes into a collapsed column in the top-left corner."
        mac.addItem(stackSticky)
        mac.addItem(.separator())

        let stayAwake = item("Stay awake (lid closed)", selector: #selector(AppDelegate.toggleStayAwake), target: target)
        stayAwake.state = state.stayAwake ? (state.sleepDisabled ? .on : .mixed) : .off
        stayAwake.toolTip = "Keep awake until you turn this off or choose Sleep now, including after agent work finishes."
        mac.addItem(stayAwake)
        mac.addItem(item("Sleep now", selector: #selector(AppDelegate.sleepNow), target: target))

        let saver = item("Start screensaver", selector: #selector(AppDelegate.startScreensaver), target: target)
        saver.toolTip = "Launch the currently-selected screen saver now (Slab Status if chosen in System Settings)."
        mac.addItem(saver)


        mac.addItem(buildAppearance(target: target))

        let mute = item("Mute ambient sonification", selector: #selector(AppDelegate.toggleMute), target: target)
        mute.state = state.muted ? .on : .off
        mac.addItem(mute)
        menu.addItem(section("Mac", symbol: "desktopcomputer", submenu: mac))

        let slab = NSMenu()
        let graph = item("Resource graph (RAM · SSD · GPU · CPU · network)",
                         selector: #selector(AppDelegate.toggleResourceGraph), target: target)
        graph.state = ResourceGraph.shared.enabled ? .on : .off
        graph.toolTip = "Show the compact Slab five-channel bar graph in the menu bar."
        slab.addItem(graph)
        slab.addItem(.separator())
        slab.addItem(item("Open daemon log", selector: #selector(AppDelegate.openDaemonLog), target: target))
        slab.addItem(item("Open sounds folder", selector: #selector(AppDelegate.openSoundsFolder), target: target))
        slab.addItem(.separator())
        slab.addItem(item("Reload daemon", selector: #selector(AppDelegate.reloadDaemon), target: target))
        menu.addItem(section("Slab", symbol: "square.stack.3d.up.fill", submenu: slab))

        menu.addItem(.separator())
        menu.addItem(item("About Slab", selector: #selector(AppDelegate.showAboutSlab), target: target))
        menu.addItem(item("Quit Slab", selector: #selector(AppDelegate.quitMenubar), target: target))
    }

    private static func info(_ title: String) -> NSMenuItem {
        let it = NSMenuItem(title: title, action: nil, keyEquivalent: "")
        it.isEnabled = false
        return it
    }

    private static func item(_ title: String, selector: Selector, target: AnyObject) -> NSMenuItem {
        let it = NSMenuItem(title: title, action: selector, keyEquivalent: "")
        it.target = target
        it.isEnabled = true
        return it
    }

    private static func buildLoopboy(state: StateSnapshot, target: AppDelegate) -> NSMenuItem {
        let sub = NSMenu()
        let routes = LoopboyRoutes.all()
        let verified = LoopboyRoutes.verifiedBySession(state.claudeSessions)
        let activeContacts = Set(verified.values)
        for key in routes.keys.sorted() where activeContacts.contains(key) {
            guard let route = routes[key] else { continue }
            sub.addItem(info("\(key) → \(route.host):\(route.name)"))
        }
        if activeContacts.isEmpty { sub.addItem(info("No active event loops")) }
        let inactive = routes.keys.filter { !activeContacts.contains($0) }.sorted()
        if !inactive.isEmpty {
            sub.addItem(.separator())
            for key in inactive {
                guard let route = routes[key] else { continue }
                sub.addItem(info("⚠ inactive route: \(key) → \(route.host):\(route.name)"))
            }
        }
        sub.addItem(.separator())
        sub.addItem(item("Open Loopboy routes…",
                         selector: #selector(AppDelegate.openLoopboyConfig),
                         target: target))
        let title = inactive.isEmpty
            ? "Loopboy: \(activeContacts.count) active"
            : "Loopboy: \(activeContacts.count) active · \(inactive.count) inactive"
        return section(title,
                       symbol: "arrow.triangle.2.circlepath",
                       submenu: sub)
    }

    /// `zzz` is a resumable cold tier for prompts: idle live rows can be
    /// parked now; sleeping rows wake back into their original provider thread.
    private static func buildZzz(state: StateSnapshot, target: AppDelegate) -> NSMenuItem {
        let sub = NSMenu()
        let config = ZzzStore.configuration()
        let sleeping = ZzzStore.entries()

        let automatic = item(
            "Auto zzz after \(Int(config.automaticIdleMinutes)) min",
            selector: #selector(AppDelegate.toggleAutoZzz),
            target: target
        )
        automatic.state = config.enabled ? .on : .off
        automatic.toolTip = "Opt-in. Only complete/interrupted local prompts are parked. Working, awaiting, rendering, Loopboy-bound, remote, and subagent-owning prompts are protected."
        sub.addItem(automatic)
        sub.addItem(item("Open zzz harness…",
                         selector: #selector(AppDelegate.openZzzHarness),
                         target: target))

        if !sleeping.isEmpty {
            sub.addItem(.separator())
            sub.addItem(info("Wake sleeping prompt" + (sleeping.count == 1 ? "" : "s")))
            for entry in sleeping {
                let row = NSMenuItem(
                    title: "☀︎ \(entry.shortSubject)  ·  \((entry.cwd as NSString).lastPathComponent)",
                    action: #selector(AppDelegate.wakeZzzSession(_:)),
                    keyEquivalent: ""
                )
                row.target = target
                row.representedObject = entry.id
                row.toolTip = "Resume \(entry.agentType) thread \(entry.providerSessionId)"
                sub.addItem(row)
            }
        }

        let idle = state.claudeSessions.filter {
            !$0.isRemote && ($0.state == .complete || $0.state == .interrupted)
        }
        if !idle.isEmpty {
            sub.addItem(.separator())
            sub.addItem(info("zzz now"))
            for session in idle {
                let row = NSMenuItem(
                    title: "☾ \(session.shortSubject)  ·  \(session.cwdLabel)",
                    action: #selector(AppDelegate.zzzIdleSession(_:)),
                    keyEquivalent: ""
                )
                row.target = target
                row.representedObject = session.sessionId
                row.toolTip = "Park this idle prompt now; its provider thread remains resumable."
                sub.addItem(row)
            }
        }

        let title = sleeping.isEmpty ? "zzz: ready" : "zzz: \(sleeping.count) sleeping"
        return section(title, symbol: "moon.zzz.fill", submenu: sub)
    }

    /// Consistent first-level navigation: every subsystem is represented by
    /// one titled, symbol-bearing parent instead of spilling its controls into
    /// the root menu. Deeper builders keep ownership of their own details.
    private static func section(_ title: String, symbol: String, submenu: NSMenu) -> NSMenuItem {
        submenu.autoenablesItems = false
        let parent = NSMenuItem(title: title, action: nil, keyEquivalent: "")
        if let image = NSImage(systemSymbolName: symbol, accessibilityDescription: title) {
            image.isTemplate = true
            parent.image = image.withSymbolConfiguration(
                NSImage.SymbolConfiguration(pointSize: 13, weight: .regular)
            ) ?? image
        }
        parent.submenu = submenu
        return parent
    }

    private static func agentTitle(_ state: StateSnapshot) -> String {
        let sessions = state.claudeSessions.count
        let subagents = state.activeSubagents
        if sessions == 0 {
            return subagents > 0 ? "Agents: \(subagents) subagents" : "Agents: idle"
        }
        let subagentSuffix = subagents > 0 ? " · +\(subagents) subagents" : ""
        if state.anyAwaiting {
            return "Agents: \(state.awaitingCount) awaiting · \(sessions) active\(subagentSuffix)"
        }
        return "Agents: \(sessions) active\(subagentSuffix)"
    }

    /// Extra mail accounts loaded from untracked `~/.config/slab/mail-accounts.json`
    /// so client identities never appear in tracked code. Returns [] if absent
    /// or malformed.
    private static func extraMailAccounts() -> [(account: String, label: String)] {
        guard let data = FileManager.default.contents(atPath: Paths.mailAccountsConfig),
              let arr = try? JSONSerialization.jsonObject(with: data) as? [[String: String]]
        else { return [] }
        return arr.compactMap { dict in
            guard let account = dict["account"], !account.isEmpty else { return nil }
            return (account, dict["label"] ?? account)
        }
    }

    /// Whole-machine RAM/swap/load line with a submenu of the top
    /// memory hogs — the "what's cutting into resources" view for the
    /// 8 GB Neo. The title goes orange once SystemStats.pressure trips
    /// (free < 15% or swap > 90% full) so a squeeze is visible at a
    /// glance before the machine starts thrashing.
    private static func buildSystem(state: StateSnapshot, target: AppDelegate) -> NSMenuItem {
        let s = state.system
        var bits: [String] = []
        if s.memFreePct > 0 { bits.append("mem \(s.memFreePct)% free") }
        if s.swapTotalMB > 0 {
            bits.append(String(format: "swap %.1f/%.0fG",
                               Double(s.swapUsedMB) / 1024, Double(s.swapTotalMB) / 1024))
        }
        if s.loadAvg > 0 { bits.append(String(format: "load %.1f", s.loadAvg)) }
        let title = bits.isEmpty ? "System: —" : bits.joined(separator: " · ")

        let parent = NSMenuItem(title: title, action: nil, keyEquivalent: "")
        parent.isEnabled = true
        var attrs: [NSAttributedString.Key: Any] = [.font: renderFont]
        if s.pressure { attrs[.foregroundColor] = NSColor.systemOrange }
        parent.attributedTitle = NSAttributedString(string: title, attributes: attrs)

        let sub = NSMenu()
        sub.autoenablesItems = false
        for hog in s.hogs {
            let mem = "\(hog.rssMB)M".padding(toLength: 6, withPad: " ", startingAt: 0)
            let cpu = String(format: "%3.0f%%", hog.cpu)
                .padding(toLength: 6, withPad: " ", startingAt: 0)
            let row = NSMenuItem(title: "", action: nil, keyEquivalent: "")
            row.isEnabled = false
            row.attributedTitle = NSAttributedString(
                string: "\(mem)\(cpu)\(hog.name)",
                attributes: [.font: renderFont])
            sub.addItem(row)
        }
        if !s.hogs.isEmpty { sub.addItem(.separator()) }
        let open = item("Open Activity Monitor",
                        selector: #selector(AppDelegate.openActivityMonitor),
                        target: target)
        sub.addItem(open)
        parent.submenu = sub
        return parent
    }

    /// Identifier prefix used to tag each pop-render NSMenuItem so
    /// `updatePopRenders(in:state:)` can find and rewrite it in place
    /// while the menu is open. Full identifier = prefix + heartbeat id.
    static let popRenderItemIDPrefix = "pop-render:"

    /// Monospaced font used for both initial build and live updates so
    /// the bar/cell widths stay aligned tick-to-tick.
    private static let renderFont = NSFont.monospacedSystemFont(ofSize: 11, weight: .regular)

    /// Temporary progress bars — one monospaced row per live /pop render
    /// heartbeat (audio / illy / video). Present only while a render is
    /// running; the rows vanish when the heartbeat files are gone.
    ///
    /// Each row is tagged with `pop-render:<id>` so
    /// `updatePopRenders(in:state:)` can rewrite its title in place while
    /// the menu is on screen, without restructuring the menu mid-tracking.
    private static func appendPopRenders(to menu: NSMenu, state: StateSnapshot) {
        guard !state.popRenders.isEmpty else { return }
        let n = state.popRenders.count
        menu.addItem(info("Renders: \(n) running"))
        for r in state.popRenders {
            let it = NSMenuItem(title: renderLine(r), action: nil, keyEquivalent: "")
            it.isEnabled = false
            it.identifier = NSUserInterfaceItemIdentifier(popRenderItemIDPrefix + r.id)
            it.attributedTitle = NSAttributedString(
                string: renderLine(r),
                attributes: [.font: renderFont])
            menu.addItem(it)
        }
        menu.addItem(.separator())
    }

    /// Rewrite the title of each pop-render row from the latest snapshot.
    /// Called from a fast `.common`-mode timer started in `menuWillOpen`,
    /// so the bars tick live while the dropdown is open. Pure title
    /// mutation — never adds or removes items mid-tracking (that's the
    /// historical sharp edge); rows that disappear from the heartbeat
    /// dir just stop updating until the menu next opens.
    static func updatePopRenders(in menu: NSMenu, state: StateSnapshot) {
        guard !state.popRenders.isEmpty else { return }
        var byID: [String: PopRender] = [:]
        for r in state.popRenders { byID[r.id] = r }
        for item in menu.items {
            if let submenu = item.submenu {
                updatePopRenders(in: submenu, state: state)
            }
            guard let raw = item.identifier?.rawValue,
                  raw.hasPrefix(popRenderItemIDPrefix) else { continue }
            let id = String(raw.dropFirst(popRenderItemIDPrefix.count))
            guard let r = byID[id] else { continue }
            let line = renderLine(r)
            if item.attributedTitle?.string == line { continue }
            item.attributedTitle = NSAttributedString(
                string: line,
                attributes: [.font: renderFont])
        }
    }

    /// `illy   ▓▓▓▓▓▓░░░░░░  58%  142/240  helpabeach-p`
    private static func renderLine(_ r: PopRender) -> String {
        let width = 12
        let bar: String
        let pctText: String
        if let p = r.pct {
            let raw = (Double(p) / 100.0) * Double(width)
            let filled = max(0, min(width, Int(raw.rounded())))
            bar = String(repeating: "▓", count: filled)
                + String(repeating: "░", count: width - filled)
            pctText = "\(p)%".padding(toLength: 4, withPad: " ", startingAt: 0)
        } else {
            bar = String(repeating: "·", count: width)
            pctText = " ⋯  "
        }
        let type = r.type.padding(toLength: 6, withPad: " ", startingAt: 0)
        // Pad the count cell to the width of the larger total so adjacent
        // rows align (frame counts stay in a fixed column instead of
        // jitter-marching as digits roll over). Empty cell when the writer
        // didn't supply done/total — keeps spacing consistent.
        let countText: String
        if let d = r.done, let t = r.total, t > 0 {
            let ts = String(t)
            let ds = String(d)
            let padded = ds.count >= ts.count
                ? ds
                : String(repeating: " ", count: ts.count - ds.count) + ds
            countText = "\(padded)/\(ts)"
        } else {
            countText = ""
        }
        let countCell = countText.padding(toLength: 11, withPad: " ", startingAt: 0)
        // Driver-process resident memory, when the heartbeat pid is alive —
        // ties each running job to what it actually costs in RAM.
        let memCell = (r.rssMB.map { "\($0)M" } ?? "")
            .padding(toLength: 7, withPad: " ", startingAt: 0)
        return "\(type)\(bar)  \(pctText)  \(countCell)\(memCell)\(r.label)"
    }

    /// "Appearance" submenu — flip macOS Dark Mode on this host plus the
    /// reachable tailscale macs in one click. Mirrors the global ⌃⌥⌘A toggle.
    private static func buildAppearance(target: AppDelegate) -> NSMenuItem {
        let parent = NSMenuItem(title: "Appearance", action: nil, keyEquivalent: "")
        let sub = NSMenu()

        let dark = NSMenuItem(title: "All Macs → Dark",
                              action: #selector(AppDelegate.setAppearance(_:)), keyEquivalent: "")
        dark.target = target
        dark.representedObject = "dark"
        sub.addItem(dark)

        let light = NSMenuItem(title: "All Macs → Light",
                               action: #selector(AppDelegate.setAppearance(_:)), keyEquivalent: "")
        light.target = target
        light.representedObject = "light"
        sub.addItem(light)

        sub.addItem(.separator())
        let toggle = NSMenuItem(title: "Toggle  (⌃⌥⌘A)",
                                action: #selector(AppDelegate.toggleAppearance), keyEquivalent: "")
        toggle.target = target
        sub.addItem(toggle)

        parent.submenu = sub
        return parent
    }

    /// Where the Claude Chrome extension last proved its machine via /whoami.
    private static func browserLine() -> String {
        guard let c = BrowserBeacon.latestInFleet() else { return "Claude Chrome: no check-in yet" }
        let mins = Int(max(0, Date().timeIntervalSince1970 * 1000 - c.at) / 60_000)
        let ago = mins < 1 ? "just now" : mins < 60 ? "\(mins)m ago" : mins < 1440 ? "\(mins / 60)h ago" : "\(mins / 1440)d ago"
        return "Claude Chrome: \(c.host) · \(ago)"
    }

    private static func buildTailnet(state: StateSnapshot, target: AppDelegate) -> NSMenuItem {
        let online = state.tailnetPeers.filter { $0.online }.count
        let total = state.tailnetPeers.count
        let label: String
        if total == 0 {
            label = "Tailnet: —"
        } else {
            label = "Tailnet: \(online)/\(total) online"
        }
        let parent = NSMenuItem(title: label, action: nil, keyEquivalent: "")
        let sub = NSMenu()

        if state.tailnetPeers.isEmpty {
            sub.addItem(info("(no peers)"))
        } else {
            for peer in state.tailnetPeers {
                let marker = peer.online ? "●" : "○"
                // An online Mac gets a submenu: the same ssh, plus the way
                // back in when its screen is locked (ScreenUnlock).
                guard peer.online && peer.isMac else {
                    let entry = NSMenuItem(
                        title: "\(marker) \(peer.hostname)",
                        action: #selector(AppDelegate.sshPeer(_:)),
                        keyEquivalent: ""
                    )
                    entry.target = target
                    entry.representedObject = peer.hostname
                    entry.isEnabled = true
                    sub.addItem(entry)
                    continue
                }
                let lock = LockProbe.locked(peer.hostname) ? "🔒 " : ""
                let entry = NSMenuItem(title: "\(marker) \(lock)\(peer.hostname)", action: nil, keyEquivalent: "")
                let actions = NSMenu()
                let ssh = NSMenuItem(title: "SSH", action: #selector(AppDelegate.sshPeer(_:)), keyEquivalent: "")
                ssh.target = target
                ssh.representedObject = peer.hostname
                actions.addItem(ssh)
                let saved = UnlockKeychain.has(peer.hostname)
                let unlock = NSMenuItem(title: saved ? "Unlock (Screen Share)" : "Screen Share",
                                        action: #selector(AppDelegate.unlockPeer(_:)), keyEquivalent: "")
                unlock.target = target
                unlock.representedObject = [peer.hostname, peer.ip]
                actions.addItem(unlock)
                actions.addItem(.separator())
                let save = NSMenuItem(title: saved ? "Change unlock password…" : "Save unlock password…",
                                      action: #selector(AppDelegate.saveUnlockPassword(_:)), keyEquivalent: "")
                save.target = target
                save.representedObject = peer.hostname
                actions.addItem(save)
                if saved {
                    let forget = NSMenuItem(title: "Forget unlock password",
                                            action: #selector(AppDelegate.forgetUnlockPassword(_:)), keyEquivalent: "")
                    forget.target = target
                    forget.representedObject = peer.hostname
                    actions.addItem(forget)
                }
                entry.submenu = actions
                sub.addItem(entry)
            }
        }
        parent.submenu = sub
        return parent
    }

    /// "Game Mode" — the GeForce NOW switch. GFN calls Tailscale a VPN on
    /// sight of the tunnel interface even with no exit node, and AirDrop's
    /// awdl0 radio hops the Wi-Fi card off-channel mid-stream; this drops
    /// both together and puts both back. The rows below the switch report
    /// the machine's real state, including the exact tell GFN reads.
    private static func buildGameMode(state: StateSnapshot, target: AppDelegate) -> NSMenuItem {
        let g = state.gameMode
        let title: String
        if g.on {
            var held = ["tailnet down"]
            if g.helperInstalled && !g.awdlUp { held.append("awdl held") }
            title = "Game Mode: on · " + held.joined(separator: " · ")
        } else {
            title = g.gfnRunning ? "Game Mode: off · GFN open" : "Game Mode: off"
        }
        let parent = NSMenuItem(title: title, action: nil, keyEquivalent: "")
        let sub = NSMenu()
        sub.autoenablesItems = false

        let toggle = item(g.on ? "Leave game mode" : "Enter game mode",
                          selector: #selector(AppDelegate.toggleGameMode), target: target)
        toggle.state = g.on ? .on : .off
        toggle.toolTip = "Pause Tailscale and pin the AirDrop radio down for a clean stream, then restore both on the way out."
        sub.addItem(toggle)

        let auto = item("Auto when GeForce NOW opens",
                        selector: #selector(AppDelegate.toggleGameModeAuto), target: target)
        auto.state = g.autoDetect ? .on : .off
        auto.toolTip = "Engage on GeForce NOW's launch and stand down when it quits. A hold you switched on by hand is left alone."
        sub.addItem(auto)

        sub.addItem(.separator())
        sub.addItem(info(g.tailnetVisible
            ? "Tailnet: up — GFN reads this as a VPN"
            : "Tailnet: paused — nothing for GFN to see"))
        // Down and held are different states: macOS parks awdl0 whenever
        // nothing is using Continuity, and it raises it again unprompted.
        // Only the helper plus an engaged mode keeps it down through a match.
        let radio: String
        if g.awdlUp {
            radio = "up — channel-hopping"
        } else if g.on && g.helperInstalled {
            radio = "held down by Slab"
        } else {
            radio = "down (idle — macOS may raise it any time)"
        }
        sub.addItem(info("AirDrop radio: " + radio))
        sub.addItem(info("GeForce NOW: " + (g.gfnRunning ? "running" : "not running")))

        sub.addItem(.separator())
        if g.helperInstalled {
            let remove = item("Remove radio helper…",
                              selector: #selector(AppDelegate.removeGameModeHelper), target: target)
            remove.toolTip = "Uninstall the root LaunchDaemon and release awdl0. Game mode keeps working; it just stops touching the radio."
            sub.addItem(remove)
        } else {
            let install = item("Install radio helper…  (one admin prompt)",
                               selector: #selector(AppDelegate.installGameModeHelper), target: target)
            install.toolTip = "Holding awdl0 down needs root, and macOS re-raises it constantly. Installs a small daemon once; every toggle after this is free."
            sub.addItem(install)
            sub.addItem(info("Without it, game mode pauses the tailnet only"))
        }

        parent.submenu = sub
        return parent
    }

    /// List Claude/Codex sessions inside the Agents section. Each row is
    /// colored with the same palette as its icon
    /// edge — cyan for working, red for awaiting, gray for stale — so the
    /// menubar polygon and the dropdown read as the same picture.
    private static func appendClaude(to menu: NSMenu, state: StateSnapshot, target: AppDelegate) {
        let sessions = state.claudeSessions
        // Label by the agent(s) present: a single agent names itself
        // ("Claude" / "Codex"); a mix reads as "Agents".
        let agentTypes = Set(sessions.map { $0.agentType })
        let label: String = {
            guard let only = agentTypes.first, agentTypes.count == 1 else { return "Agents" }
            return only.isEmpty ? "Claude" : only.prefix(1).uppercased() + only.dropFirst()
        }()
        let header: String
        if sessions.isEmpty {
            header = "Agents: idle"
        } else if state.anyAwaiting {
            header = "\(label): \(state.awaitingCount) awaiting · \(sessions.count) active"
        } else {
            header = "\(label): \(sessions.count) active"
        }
        menu.addItem(info(header))

        menu.addItem(buildRestoreSubmenu(state: state, target: target))

        let localSessions = sessions.filter { !$0.isRemote }
        if !localSessions.isEmpty {
            let restartAll = item(
                "Refresh sessions (\(localSessions.count))",
                selector: #selector(AppDelegate.restartAllActive),
                target: target
            )
            restartAll.toolTip = "Restart every local Claude and Codex session so current configuration is reloaded, resuming existing threads when possible."
            menu.addItem(restartAll)
        }

        if sessions.isEmpty { return }

        for s in sessions {
            let dot: String
            switch s.state {
            case .awaiting:    dot = "◉"
            case .working:     dot = "●"
            case .rendering:   dot = "◐"   // turn done, its render still cooking
            case .complete:    dot = "✓"
            case .interrupted: dot = "✕"   // Esc'd, idle at the prompt
            case .blank:       dot = "·"   // tiny midpoint — fresh, nothing yet
            case .stale:       dot = "○"
            }
            // Remote sessions (mirrored from jasellite et al. by the bridge)
            // wear a 🛰 + host badge so they read distinctly from local ones.
            let remoteBadge = s.isRemote ? "  🛰 \(s.remoteHost)" : ""
            let tail = (s.cwdLabel.isEmpty ? "" : "  ·  \(s.cwdLabel)") + remoteBadge
            // Blank sessions have no subject yet — substitute a placeholder
            // so the menu row reads as "· (new) · aesthetic-computer" instead
            // of the awkward "·   ·  aesthetic-computer".
            let subjectText: String = {
                let s2 = s.shortSubject.trimmingCharacters(in: .whitespaces)
                if !s2.isEmpty { return s2 }
                return s.state == .blank ? "(new)" : s2
            }()
            // The session's sticky emoji rides between dot and subject so a
            // menu row and its window wear the same mark (see TitleEmoji).
            let emojiPrefix = s.emoji.isEmpty ? "" : "\(s.emoji) "
            let entry = NSMenuItem(
                title: "\(dot) \(emojiPrefix)\(subjectText)\(tail)",
                action: #selector(AppDelegate.focusClaudeSession(_:)),
                keyEquivalent: ""
            )
            entry.target = target
            entry.representedObject = s.tty
            entry.toolTip = sessionTooltip(s)
            entry.isEnabled = !s.tty.isEmpty
            entry.attributedTitle = coloredTitle(for: s, dot: dot, subject: "\(emojiPrefix)\(subjectText)", tail: tail)
            menu.addItem(entry)
        }
    }

    /// "Restore threads" submenu — recovery hatch for the case where
    /// Terminal.app dies and takes every Claude tab with it. Each item opens
    /// N fresh Terminal windows running `claude -r <session-id>` for the
    /// most-recently-modified sessions on disk that aren't already live.
    private static func buildRestoreSubmenu(state: StateSnapshot, target: AppDelegate) -> NSMenuItem {
        let parent = NSMenuItem(title: "Restore threads", action: nil, keyEquivalent: "")
        let sub = NSMenu()

        for n in 1...10 {
            let entry = NSMenuItem(
                title: "Restore last \(n)",
                action: #selector(AppDelegate.restoreRecentThreads(_:)),
                keyEquivalent: ""
            )
            entry.target = target
            entry.representedObject = n
            entry.isEnabled = true
            sub.addItem(entry)
        }
        parent.submenu = sub
        return parent
    }

    private static func buildWindowLayout(state: StateSnapshot, target: AppDelegate) -> NSMenuItem {
        let parent = NSMenuItem(title: "Window layout", action: nil, keyEquivalent: "")
        let sub = NSMenu()
        let tile = item("Auto tile windows", selector: #selector(AppDelegate.toggleAutoTile), target: target)
        tile.state = state.autoTile ? .on : .off
        sub.addItem(tile)

        let tileNow = item("Tile now", selector: #selector(AppDelegate.tileNow), target: target)
        tileNow.keyEquivalent = "t"
        tileNow.keyEquivalentModifierMask = [.command, .option]
        sub.addItem(tileNow)

        let scatterNow = item("Scatter now", selector: #selector(AppDelegate.scatterNow), target: target)
        scatterNow.keyEquivalent = "s"
        scatterNow.keyEquivalentModifierMask = [.command, .option]
        scatterNow.toolTip = "Shrink each session into a tiny window and scatter them across the desktop."
        sub.addItem(scatterNow)

        let playRocks = item("Play prompt rocks", selector: #selector(AppDelegate.focusPromptRocks), target: target)
        playRocks.keyEquivalent = "x"
        playRocks.keyEquivalentModifierMask = [.command, .option]
        sub.addItem(playRocks)
        sub.addItem(.separator())

        let textParent = NSMenuItem(title: "Text size", action: nil, keyEquivalent: "")
        let textSub = NSMenu()
        let sizes: [(String, Selector, TextSize)] = [
            ("Far (suitable)", #selector(AppDelegate.setTextFar), .far),
            ("Near (small)", #selector(AppDelegate.setTextNear), .near),
            ("Tiny (tightest)", #selector(AppDelegate.setTextTiny), .tiny),
        ]
        for (title, selector, size) in sizes {
            let entry = item(title, selector: selector, target: target)
            entry.state = state.textSize == size ? .on : .off
            textSub.addItem(entry)
        }
        textParent.submenu = textSub
        sub.addItem(textParent)
        parent.submenu = sub
        return parent
    }

    /// Rax awareness (RaxAwareness.swift): who is in the world now, what just
    /// happened and when, and the switches. Reads the watcher's held view, so
    /// opening the menu never waits on the network.
    private static func buildRax(target: AppDelegate) -> NSMenuItem {
        let view = RaxAwareness.shared.view
        let sub = NSMenu()
        let others = view.here.filter { !$0.own }.count
        let title = !view.on ? "Rax: awareness off"
            : !view.reachable ? "Rax: no signal"
            : view.here.isEmpty ? "Rax: empty"
            : "Rax: \(view.here.count) here" + (others == 0 ? " (you)" : "")

        let on = item("Rax awareness", selector: #selector(AppDelegate.toggleRaxAwareness), target: target)
        on.state = view.on ? .on : .off
        on.toolTip = "Hear arrivals, room changes, first steps, games, pickups, deaths and departures."
        sub.addItem(on)
        let speaks = item("Say it aloud", selector: #selector(AppDelegate.toggleRaxSpeech), target: target)
        speaks.state = view.speaks ? .on : .off
        speaks.toolTip = "Hear Jeffrey sing each call when the AesthetiVox clips are installed. Off keeps the tones."
        sub.addItem(speaks)
        let preview = item("Play rax sounds", selector: #selector(AppDelegate.previewRaxSounds), target: target)
        preview.toolTip = "Play the four tones and a guest starting the obby and picking up butterfly wings."
        sub.addItem(preview)

        if view.on {
            sub.addItem(.separator())
            if !view.reachable {
                sub.addItem(info("No answer from rax.ac"))
            } else if view.here.isEmpty {
                sub.addItem(info("Nobody has a body in the world"))
            }
            if let scheme = view.scheme { sub.addItem(info("Playing \(scheme)")) }
            let now = Date()
            for body in view.here {
                let stayed = RaxEvent.short(max(0, Int(now.timeIntervalSince(body.since))))
                let ground = body.down ? " · down" : body.walked ? " · \(body.meters) m" : ""
                let place = body.room.map { " · " + $0.name } ?? ""
                sub.addItem(dotInfo("\(body.key)\(body.own ? " (you)" : "")\(place) · \(stayed)\(ground)",
                                    hue: body.key.hasPrefix("@") ? 0.33 : 0.13))
            }
            if view.watchers > 0 { sub.addItem(info("\(view.watchers) looking on")) }
            if !view.recent.isEmpty {
                sub.addItem(.separator())
                let clock = DateFormatter()
                clock.dateFormat = "HH:mm:ss"
                for event in view.recent { sub.addItem(info("\(clock.string(from: event.at))  \(event.line)")) }
            }
        }

        sub.addItem(.separator())
        sub.addItem(item("Open rax.ac", selector: #selector(AppDelegate.openRax), target: target))
        sub.addItem(item("Open rax log", selector: #selector(AppDelegate.openRaxLog), target: target))
        return section(title, symbol: "figure.walk", submenu: sub)
    }

    private static func buildAgentAppearance(state: StateSnapshot, target: AppDelegate) -> NSMenuItem {
        let parent = NSMenuItem(title: "Terminal experience", action: nil, keyEquivalent: "")
        let sub = NSMenu()

        let theme = item("Theme by status", selector: #selector(AppDelegate.toggleThemeByStatus), target: target)
        theme.state = state.themeByStatus ? .on : .off
        sub.addItem(theme)
        let bright = item("Bright (sunlight)", selector: #selector(AppDelegate.toggleForceBright), target: target)
        bright.state = state.forceBright ? .on : .off
        sub.addItem(bright)
        let sigils = item("PromptRocks", selector: #selector(AppDelegate.togglePromptSigils), target: target)
        sigils.state = state.promptSigils ? .on : .off
        sub.addItem(sigils)
        let sounds = item("Status sounds", selector: #selector(AppDelegate.toggleStatusSounds), target: target)
        sounds.state = state.statusSounds ? .on : .off
        sounds.toolTip = "Chime when a prompt finishes its turn, stops to ask for input, or disconnects. Separate from the ambient mute."
        sub.addItem(sounds)
        let preview = item("Play status sounds", selector: #selector(AppDelegate.previewStatusSounds), target: target)
        preview.toolTip = "Done, needs input, disconnected — in that order."
        sub.addItem(preview)
        let lens = item("Zoom lens (⌃⌃)", selector: #selector(AppDelegate.toggleZoomLens), target: target)
        lens.state = state.zoomLens ? .on : .off
        sub.addItem(lens)
        let padHand = item("Controller as pointer", selector: #selector(AppDelegate.togglePadHand), target: target)
        padHand.state = state.padHand ? .on : .off
        padHand.toolTip = "Pick up a game controller: left stick moves the pointer, A clicks, B right-clicks, right stick scrolls, the d-pad walks the prompts, Y held opens the radial menu. SELECT+START hands the pad to or from the app in front."
        sub.addItem(padHand)
        let preferIterm = item("Spawn in iTerm2", selector: #selector(AppDelegate.togglePreferIterm), target: target)
        preferIterm.state = state.preferIterm ? .on : .off
        sub.addItem(preferIterm)
        sub.addItem(.separator())

        let overlay = item("Tint overlay on front window", selector: #selector(AppDelegate.toggleBackgroundOverlay), target: target)
        sub.addItem(overlay)
        sub.addItem(item("Clear all overlays", selector: #selector(AppDelegate.clearBackgroundOverlays), target: target))
        parent.submenu = sub
        return parent
    }

    private static func coloredTitle(for s: ClaudeSession, dot: String, subject: String, tail: String) -> NSAttributedString {
        // Tag non-Claude agents inline so a mixed list is glanceable
        // (Claude rows stay clean/untagged as the default).
        let agentTag = s.agentType == "claude" ? "" : "[\(s.agentType)] "
        let full = "\(dot) \(agentTag)\(subject)\(tail)"
        let attr = NSMutableAttributedString(string: full)
        let dotColor: NSColor
        switch s.state {
        // Working = green (active/healthy), complete = soft slate (calm),
        // awaiting = warm amber (needs you), blank = quiet gray (fresh, no
        // input yet), stale = gray.
        case .working:  dotColor = NSColor(deviceHue: 0.33, saturation: 0.70, brightness: 0.78, alpha: 1.0)
        case .rendering: dotColor = NSColor(deviceHue: 0.92, saturation: 0.62, brightness: 0.96, alpha: 1.0) // pink — between green and amber
        case .complete: dotColor = NSColor(deviceHue: 0.58, saturation: 0.30, brightness: 0.70, alpha: 1.0)
        case .awaiting: dotColor = NSColor(deviceHue: 0.10, saturation: 0.95, brightness: 0.95, alpha: 1.0)
        case .interrupted: dotColor = NSColor(deviceHue: 0.78, saturation: 0.55, brightness: 0.80, alpha: 1.0) // violet
        case .blank:    dotColor = NSColor.tertiaryLabelColor
        case .stale:    dotColor = NSColor(deviceWhite: 0.55, alpha: 1.0)
        }
        // Color the status dot strong, the rest of the line in the dot's
        // hue at lower intensity so the row is glanceable but the text is
        // still readable in both light and dark menubar themes.
        let dotRange = NSRange(location: 0, length: (dot as NSString).length)
        attr.addAttribute(.foregroundColor, value: dotColor, range: dotRange)
        let textRange = NSRange(location: dotRange.length, length: (full as NSString).length - dotRange.length)
        let textColor = dotColor.blended(withFraction: 0.55, of: NSColor.labelColor) ?? NSColor.labelColor
        attr.addAttribute(.foregroundColor, value: textColor, range: textRange)
        return attr
    }

    private static func sessionTooltip(_ s: ClaudeSession) -> String {
        var parts: [String] = []
        switch s.state {
        case .awaiting:
            parts.append("awaiting: \(s.awaitingMessage ?? "input")")
        case .complete:
            parts.append("turn complete (idle)")
        case .working:
            parts.append("working")
        case .rendering:
            parts.append("rendering (a launched render is still running)")
        case .interrupted:
            parts.append("interrupted (Esc'd, idle at prompt)")
        case .blank:
            parts.append("blank (no prompt yet)")
        case .stale:
            parts.append("stale (agent pid gone)")
        }
        parts.append("agent: \(s.agentType)")
        if !s.cwd.isEmpty { parts.append(s.cwd) }
        if !s.tty.isEmpty { parts.append("/dev/\(s.tty)") }
        parts.append("session \(s.sessionId)")
        return parts.joined(separator: "\n")
    }

    private static func buildMail(status: String, target: AppDelegate) -> NSMenuItem {
        let parent = NSMenuItem(title: "Mail: \(status)", action: nil, keyEquivalent: "")
        let sub = NSMenu()
        sub.addItem(item("Sync all", selector: #selector(AppDelegate.syncBoth), target: target))
        sub.addItem(item("Sync ac-mail", selector: #selector(AppDelegate.syncAcMail), target: target))
        sub.addItem(item("Sync jas-mail", selector: #selector(AppDelegate.syncJasMail), target: target))
        sub.addItem(item("Sync sotce-mail", selector: #selector(AppDelegate.syncSotceMail), target: target))
        sub.addItem(item("Sync quiltnet-mail", selector: #selector(AppDelegate.syncQuiltnetMail), target: target))
        for acct in extraMailAccounts() {
            let mi = NSMenuItem(title: "Sync \(acct.label)",
                                action: #selector(AppDelegate.syncMailFromMenuItem(_:)),
                                keyEquivalent: "")
            mi.target = target
            mi.representedObject = acct.account
            mi.isEnabled = true
            sub.addItem(mi)
        }
        sub.addItem(.separator())
        sub.addItem(item("Open sync log", selector: #selector(AppDelegate.openSyncLog), target: target))
        parent.submenu = sub
        return parent
    }

    /// "Start Call" / "◉ Stop Call" item — toggles slab-call-record. While
    /// recording, the title shows a recording dot + elapsed-style label and
    /// the submenu offers Stop + a shortcut to open ~/Documents/Shelf/meetings.
    private static func buildCall(state: StateSnapshot, target: AppDelegate) -> NSMenuItem {
        if state.callRecording {
            let parent = NSMenuItem(title: "◉ Recording call…", action: nil, keyEquivalent: "")
            // Color the title red so it reads as a hot record indicator even
            // at a glance — same vocabulary as the Claude awaiting dot.
            let attr = NSMutableAttributedString(string: "◉ Recording call…")
            attr.addAttribute(.foregroundColor,
                              value: NSColor(deviceHue: 0.99, saturation: 0.90, brightness: 0.95, alpha: 1.0),
                              range: NSRange(location: 0, length: 1))
            parent.attributedTitle = attr
            let sub = NSMenu()
            let stop = item("Stop call", selector: #selector(AppDelegate.stopCall), target: target)
            stop.toolTip = "Stop ffmpeg, finalize the WAV, hand off to meetings/cli.mjs ingest."
            sub.addItem(stop)
            sub.addItem(.separator())
            let openShelf = item("Open meetings shelf",
                                 selector: #selector(AppDelegate.openMeetingsShelf), target: target)
            sub.addItem(openShelf)
            let openMeetings = item("Open meetings dir",
                                    selector: #selector(AppDelegate.openMeetingsDir), target: target)
            sub.addItem(openMeetings)
            parent.submenu = sub
            return parent
        }
        let parent = NSMenuItem(title: "📞 Start call", action: nil, keyEquivalent: "")
        let sub = NSMenu()
        let start = item("Start call recording",
                         selector: #selector(AppDelegate.startCall), target: target)
        start.toolTip = "Begin capturing mic (+ system audio if an aggregate device is wired) to a WAV. Stop from this menu when the call ends."
        sub.addItem(start)
        sub.addItem(.separator())
        let openShelf = item("Open meetings shelf",
                             selector: #selector(AppDelegate.openMeetingsShelf), target: target)
        sub.addItem(openShelf)
        let openMeetings = item("Open meetings dir",
                                selector: #selector(AppDelegate.openMeetingsDir), target: target)
        sub.addItem(openMeetings)
        parent.submenu = sub
        return parent
    }

    /// iMessage submenu — mirrors Mail. The parent title is whatever the
    /// helper reported (the contact's display name lives only in the
    /// untracked config, never here), so nothing personal is in tracked code.
    /// PDF viewer submenu — slab's minimal scroller (PdfViewer.swift). Lists
    /// every open document (click → bring forward), plus open/close-all. The
    /// title carries the count so glancing tells you what slab is holding.
    private static func buildPdf(target: AppDelegate) -> NSMenuItem {
        let open = PdfViewer.shared.openPaths
        let parent = NSMenuItem(
            title: open.isEmpty ? "PDF viewer" : "PDF viewer: \(open.count)",
            action: nil, keyEquivalent: "")
        let sub = NSMenu()
        sub.autoenablesItems = false
        sub.addItem(item("Open PDF…", selector: #selector(AppDelegate.openPdfFromPanel), target: target))
        if !open.isEmpty {
            sub.addItem(.separator())
            for path in open {
                let row = item((path as NSString).lastPathComponent,
                               selector: #selector(AppDelegate.focusPdf(_:)), target: target)
                row.representedObject = path
                row.toolTip = path
                sub.addItem(row)
            }
            sub.addItem(.separator())
            sub.addItem(item("Close all", selector: #selector(AppDelegate.closeAllPdfs), target: target))
        }
        parent.submenu = sub
        return parent
    }

    /// Video viewer submenu — slab's minimal player (VideoViewer.swift), so
    /// rendered videos preview without QuickTime. Same shape as buildPdf.
    private static func buildVideo(target: AppDelegate) -> NSMenuItem {
        let open = VideoViewer.shared.openItems
        let parent = NSMenuItem(
            title: open.isEmpty ? "Video viewer" : "Video viewer: \(open.count)",
            action: nil, keyEquivalent: "")
        let sub = NSMenu()
        sub.autoenablesItems = false
        sub.addItem(item("Open video…", selector: #selector(AppDelegate.openVideoFromPanel), target: target))
        if !open.isEmpty {
            sub.addItem(.separator())
            for video in open {
                let row = item(video.title,
                               selector: #selector(AppDelegate.focusVideo(_:)), target: target)
                row.representedObject = video.id
                row.toolTip = video.toolTip
                sub.addItem(row)
            }
            sub.addItem(.separator())
            sub.addItem(item("Tile all", selector: #selector(AppDelegate.tileAllVideos), target: target))
            sub.addItem(item("Close all", selector: #selector(AppDelegate.closeAllVideos), target: target))
        }
        parent.submenu = sub
        return parent
    }

    /// Audio wall submenu — slab's tiled jukebox (AudioGroupPreview.swift),
    /// so rendered audio previews without QuickTime/Music. Same shape as
    /// buildVideo; one wall at a time, so rows list the current group.
    private static func buildAudio(target: AppDelegate) -> NSMenuItem {
        let open = AudioGroupPreview.shared.openPaths
        let parent = NSMenuItem(
            title: open.isEmpty ? "Audio wall" : "Audio wall: \(open.count)",
            action: nil, keyEquivalent: "")
        let sub = NSMenu()
        sub.autoenablesItems = false
        sub.addItem(item("Open audio…", selector: #selector(AppDelegate.openAudioFromPanel), target: target))
        if !open.isEmpty {
            sub.addItem(.separator())
            for path in open {
                let row = item((path as NSString).lastPathComponent,
                               selector: #selector(AppDelegate.focusAudio(_:)), target: target)
                row.representedObject = path
                row.toolTip = path
                sub.addItem(row)
            }
            sub.addItem(.separator())
            sub.addItem(item("Close all", selector: #selector(AppDelegate.closeAllAudio), target: target))
        }
        parent.submenu = sub
        return parent
    }

    private static func buildImsg(status: String, configured: Bool, target: AppDelegate) -> NSMenuItem {
        let parent = NSMenuItem(title: status, action: nil, keyEquivalent: "")
        let sub = NSMenu()
        if configured {
            sub.addItem(item("Reply…", selector: #selector(AppDelegate.replyImsg), target: target))
            sub.addItem(item("Live tail in terminal", selector: #selector(AppDelegate.openImsgTail), target: target))
            sub.addItem(item("Open in Messages", selector: #selector(AppDelegate.openImsg), target: target))
            sub.addItem(.separator())
            let acknowledge = item("Mark as ingested",
                                   selector: #selector(AppDelegate.acknowledgeImsg),
                                   target: target)
            acknowledge.toolTip = "Clear Slab's pending-input count for this conversation. This is separate from Messages.app's read badge."
            sub.addItem(acknowledge)
            sub.addItem(.separator())
        } else {
            sub.addItem(info("Not set up — fill in the contact config:"))
        }
        sub.addItem(item("Edit contact config", selector: #selector(AppDelegate.openImsgConfig), target: target))
        parent.submenu = sub
        return parent
    }

    private static func buildSignal(status: String, configured: Bool, target: AppDelegate) -> NSMenuItem {
        let parent = NSMenuItem(title: status, action: nil, keyEquivalent: "")
        let sub = NSMenu()
        if configured {
            sub.addItem(item("Open Signal", selector: #selector(AppDelegate.openSignal), target: target))
            sub.addItem(.separator())
            let acknowledge = item("Mark as ingested",
                                   selector: #selector(AppDelegate.acknowledgeSignal),
                                   target: target)
            acknowledge.toolTip = "Clear Slab's pending-input count for the watched Signal conversation."
            sub.addItem(acknowledge)
            sub.addItem(.separator())
        } else {
            sub.addItem(info("Not set up — fill in the Signal contact config:"))
        }
        sub.addItem(item("Edit contact config", selector: #selector(AppDelegate.openSignalConfig), target: target))
        parent.submenu = sub
        return parent
    }

    /// Asana submenu — assigned, incomplete tasks grouped by project. The
    /// parent title is the helper's "Asana: N" count; the submenu lists each
    /// project as a disabled header followed by its task items (click → open
    /// the task's permalink in the browser). Overdue tasks get a red dot,
    /// today's a yellow one. Unconfigured machines show a one-line setup hint.
    private static func buildAsana(state: AsanaState, target: AppDelegate) -> NSMenuItem {
        let parent = NSMenuItem(title: state.label, action: nil, keyEquivalent: "")
        let sub = NSMenu()
        sub.autoenablesItems = false

        if !state.configured {
            sub.addItem(info("Not set up — paste a Personal Access Token:"))
            sub.addItem(item("Edit Asana config",
                             selector: #selector(AppDelegate.openAsanaConfig), target: target))
            parent.submenu = sub
            return parent
        }

        if state.projects.isEmpty {
            sub.addItem(info("No assigned tasks 🎉"))
        } else {
            for (i, project) in state.projects.enumerated() {
                if i > 0 { sub.addItem(.separator()) }
                sub.addItem(info("\(project.name) (\(project.tasks.count))"))
                for task in project.tasks {
                    sub.addItem(asanaTaskItem(task, target: target))
                }
            }
        }

        sub.addItem(.separator())
        sub.addItem(item("Refresh now", selector: #selector(AppDelegate.refreshAsanaNow), target: target))
        sub.addItem(item("Open My Tasks in browser",
                         selector: #selector(AppDelegate.openAsana), target: target))
        sub.addItem(item("Edit Asana config",
                         selector: #selector(AppDelegate.openAsanaConfig), target: target))
        parent.submenu = sub
        return parent
    }

    /// Deploy submenu — a per-environment rollup of Cloudflare Workers Builds.
    /// The parent title is the helper's glyph summary (e.g. "fuser ✓ staging
    /// ✗ production"); each environment expands to its branch tip + per-worker
    /// build states. Repo identity stays in the untracked config; an
    /// unconfigured machine shows a one-line set-up hint.
    private static func buildDeploy(state: DeployStatusState, target: AppDelegate) -> NSMenuItem {
        let parent = NSMenuItem(title: state.label, action: nil, keyEquivalent: "")
        let sub = NSMenu()
        sub.autoenablesItems = false

        if !state.configured {
            sub.addItem(info("Not set up — add a repo + GitHub token:"))
            sub.addItem(item("Edit deploy-status config",
                             selector: #selector(AppDelegate.openDeployConfig), target: target))
            parent.submenu = sub
            return parent
        }

        if state.envs.isEmpty {
            sub.addItem(info("No environments configured"))
        } else {
            for (i, env) in state.envs.enumerated() {
                if i > 0 { sub.addItem(.separator()) }
                sub.addItem(deployEnvItem(env, target: target))
                for app in env.apps {
                    sub.addItem(deployAppItem(app, target: target))
                }
            }
        }

        sub.addItem(.separator())
        sub.addItem(item("Refresh now", selector: #selector(AppDelegate.refreshDeployNow), target: target))
        sub.addItem(item("Edit deploy-status config",
                         selector: #selector(AppDelegate.openDeployConfig), target: target))
        parent.submenu = sub
        return parent
    }

    /// Environment header: "<glyph> <env> <sha> — <message>", colored by state,
    /// opening the branch-tip commit on click.
    private static func deployEnvItem(_ env: DeployEnv, target: AppDelegate) -> NSMenuItem {
        let sha = env.sha.isEmpty ? "" : " \(env.sha)"
        let msg = env.message.isEmpty ? "" : " — \(env.message)"
        let title = "\(deployGlyph(env.state)) \(env.env)\(sha)\(msg)"
        let mi = NSMenuItem(title: title,
                            action: #selector(AppDelegate.openDeploy(_:)),
                            keyEquivalent: "")
        mi.target = target
        mi.isEnabled = !env.url.isEmpty
        mi.representedObject = env.url
        mi.attributedTitle = deployColored(title, state: env.state)
        return mi
    }

    /// One worker row, indented and colored by state; opens its build log.
    private static func deployAppItem(_ app: DeployApp, target: AppDelegate) -> NSMenuItem {
        let title = "    \(deployGlyph(app.state)) \(app.name)"
        let mi = NSMenuItem(title: title,
                            action: #selector(AppDelegate.openDeploy(_:)),
                            keyEquivalent: "")
        mi.target = target
        mi.isEnabled = !app.url.isEmpty
        mi.representedObject = app.url
        mi.attributedTitle = deployColored(title, state: app.state)
        return mi
    }

    private static func deployGlyph(_ state: String) -> String {
        switch state {
        case "deployed": return "✓"
        case "building": return "⏳"
        case "failing":  return "✗"
        case "error":    return "⚠"
        default:         return "·"
        }
    }

    /// Tint a whole row green/amber/red/orange by deploy state; unknown stays
    /// default so failing workers jump out of the list.
    private static func deployColored(_ title: String, state: String) -> NSAttributedString {
        let attr = NSMutableAttributedString(string: title)
        let color: NSColor?
        switch state {
        case "deployed": color = .systemGreen
        case "building": color = .systemYellow
        case "failing":  color = .systemRed
        case "error":    color = .systemOrange
        default:         color = nil
        }
        if let c = color {
            attr.addAttribute(.foregroundColor, value: c,
                              range: NSRange(location: 0, length: attr.length))
        }
        return attr
    }

    /// OVERTIME toggle — only on machines armed as overtime workers (the
    /// untracked config exists). Mirrors the badge's right-click toggle:
    /// same flag file, same worker kickstart. While on, the worker's current
    /// activity line rides along as the tooltip.
    private static func appendOvertime(to menu: NSMenu, target: AppDelegate) {
        // Armed workers carry a "machine" identity in their config; the
        // control machine's config only lists machines — no item there.
        guard let data = FileManager.default.contents(atPath: Paths.overtimeConfig),
              let json = try? JSONSerialization.jsonObject(with: data) as? [String: Any],
              let machine = json["machine"] as? String, !machine.isEmpty else { return }
        let on = FileManager.default.fileExists(atPath: Paths.overtimeFlag)
        let mi = item("⚡ Overtime — work Asana tasks autonomously",
                      selector: #selector(AppDelegate.toggleOvertime), target: target)
        mi.state = on ? .on : .off
        if on, let s = try? String(contentsOfFile: Paths.overtimeStatus, encoding: .utf8),
           let line = s.split(separator: "\n").first, !line.isEmpty {
            mi.toolTip = "On — \(line). Click to stop picking new tasks (a running job finishes)."
        } else {
            mi.toolTip = "Work this machine's tagged Asana tasks one at a time — claude in a Terminal + a test browser, stall-watched, a draft PR per task."
        }
        menu.addItem(mi)
    }

    /// One task row. A leading ● is colored red when overdue, yellow when due
    /// today; undated/future tasks get no dot. The due date is appended dim.
    /// `representedObject` carries the permalink for `openAsanaTask(_:)`.
    private static func asanaTaskItem(_ task: AsanaTask, target: AppDelegate) -> NSMenuItem {
        let dot = (task.overdue || task.today) ? "● " : ""
        let suffix = task.due.isEmpty ? "" : "  · \(task.due)"
        let mi = NSMenuItem(title: "\(dot)\(task.name)\(suffix)",
                            action: #selector(AppDelegate.openAsanaTask(_:)),
                            keyEquivalent: "")
        mi.target = target
        mi.isEnabled = !task.url.isEmpty
        mi.representedObject = task.url
        if task.overdue || task.today {
            let attr = NSMutableAttributedString(string: "\(dot)\(task.name)\(suffix)")
            let hue = task.overdue ? 0.99 : 0.14   // red vs amber
            attr.addAttribute(.foregroundColor,
                              value: NSColor(deviceHue: hue, saturation: 0.85, brightness: 0.95, alpha: 1.0),
                              range: NSRange(location: 0, length: 1))
            mi.attributedTitle = attr
            mi.toolTip = task.overdue ? "Overdue \(task.due)" : "Due today"
        }
        return mi
    }

    /// Iris submenu — the mission fleet at a glance. Machine rows carry the
    /// badge heartbeat (green dot = fresh, red = stale or unreachable) and the
    /// badge's own lines; then the controller's watch window; then tasks
    /// grouped by phase (running → queued → blocked → awaiting review), each
    /// a click-to-open row; then the last few controller events. Unconfigured
    /// machines show a one-line setup hint. All names come from the helper.
    private static func buildIris(state: IrisState, target: AppDelegate) -> NSMenuItem {
        let parent = NSMenuItem(title: state.label, action: nil, keyEquivalent: "")
        let sub = NSMenu()
        populateIris(sub, state: state, target: target)
        parent.submenu = sub
        return parent
    }

    /// Fill `sub` with the Iris rows. Shared by the Work › Iris submenu and
    /// the standalone Iris Icon's click menu, so both always agree.
    static func populateIris(_ sub: NSMenu, state: IrisState, target: AppDelegate) {
        sub.removeAllItems()
        sub.autoenablesItems = false

        if !state.configured {
            sub.addItem(info("Not set up — list the mission machines:"))
            sub.addItem(item("Edit Iris config",
                             selector: #selector(AppDelegate.openIrisConfig), target: target))
            return
        }

        for m in state.machines {
            let fresh = m.online && m.heartbeatAge >= 0 && m.heartbeatAge < 180
            let hb = m.heartbeatAge < 0 ? "" : " · \(irisAge(m.heartbeatAge))"
            let title = m.online
                ? "\(m.name) · \(m.role)\(hb)"
                : "\(m.name) · \(m.error.isEmpty ? "unreachable" : m.error)"
            sub.addItem(dotInfo(title, hue: fresh ? 0.33 : 0.99))
            for line in m.items where !line.isEmpty { sub.addItem(info("    \(line)")) }
        }

        if state.hasController {
            sub.addItem(.separator())
            if state.windowOpen {
                sub.addItem(info("Window open until \(irisShortDate(state.expiresAt))"))
            } else {
                sub.addItem(dotInfo("Window closed \(irisShortDate(state.expiresAt)) — nothing dispatches", hue: 0.99))
            }
            if !state.lastError.isEmpty {
                sub.addItem(dotInfo("Poll error: \(state.lastError)", hue: 0.99))
            }
        }

        let groups: [(String, String)] = [
            ("running", "Running"), ("queued", "Queued"),
            ("blocked", "Blocked"), ("awaiting_review", "Awaiting review"),
        ]
        var shown = Set<String>()
        for (phase, title) in groups {
            let ts = state.tasks.filter { $0.phase == phase }
            if ts.isEmpty { continue }
            sub.addItem(.separator())
            sub.addItem(info("\(title) (\(ts.count))"))
            for t in ts { sub.addItem(irisTaskItem(t, target: target)); shown.insert(t.id) }
        }
        let rest = state.tasks.filter { !shown.contains($0.id) }
        if !rest.isEmpty {
            sub.addItem(.separator())
            sub.addItem(info("Other (\(rest.count))"))
            for t in rest { sub.addItem(irisTaskItem(t, target: target)) }
        }
        if state.hasController && state.tasks.isEmpty {
            sub.addItem(.separator())
            sub.addItem(info("No missions on the board"))
        }

        if !state.recent.isEmpty {
            sub.addItem(.separator())
            sub.addItem(info("Recent"))
            for e in state.recent.prefix(6) {
                let who = [e.lane, e.id].filter { !$0.isEmpty }.joined(separator: " ")
                let tail = e.text.isEmpty ? "" : " — \(irisTrim(e.text, 70))"
                sub.addItem(info("    \(irisClock(e.at)) \(e.kind) \(who)\(tail)"))
            }
        }

        sub.addItem(.separator())
        sub.addItem(item("Refresh now", selector: #selector(AppDelegate.refreshIrisNow), target: target))
        if !state.boardUrl.isEmpty {
            sub.addItem(item("Open board in browser",
                             selector: #selector(AppDelegate.openIrisBoard), target: target))
        }
        sub.addItem(item("Edit Iris config",
                         selector: #selector(AppDelegate.openIrisConfig), target: target))
    }

    /// One mission row. Leading ● is green while running, red when blocked,
    /// amber when queued; review/other rows get no dot. Running rows append
    /// the lane and its current action; blocked rows the blocker. The tooltip
    /// carries the worker's stated next step. `representedObject` is the URL.
    private static func irisTaskItem(_ t: IrisTask, target: AppDelegate) -> NSMenuItem {
        var hue: CGFloat? = nil
        switch t.phase {
        case "running": hue = 0.33
        case "blocked": hue = 0.99
        case "queued": hue = 0.14
        default: break
        }
        var suffix = ""
        if t.phase == "running" {
            suffix = "  · \(t.lane)" + (t.action.isEmpty ? "" : ": \(irisTrim(t.action, 60))")
        } else if t.phase == "blocked", !t.blocker.isEmpty {
            suffix = "  · \(irisTrim(t.blocker, 60))"
        }
        if t.attempts > 0 { suffix += "  · run \(t.attempts)" }
        let text = (hue == nil ? "" : "● ") + t.name + suffix
        let mi = NSMenuItem(title: text, action: #selector(AppDelegate.openIrisTask(_:)),
                            keyEquivalent: "")
        mi.target = target
        mi.isEnabled = !t.url.isEmpty
        mi.representedObject = t.url
        if let hue = hue {
            let attr = NSMutableAttributedString(string: text)
            attr.addAttribute(.foregroundColor,
                              value: NSColor(deviceHue: hue, saturation: 0.85, brightness: 0.95, alpha: 1.0),
                              range: NSRange(location: 0, length: 1))
            mi.attributedTitle = attr
        }
        if !t.nextStep.isEmpty { mi.toolTip = t.nextStep }
        return mi
    }

    /// A non-clickable row with a colored leading dot (kept enabled so the
    /// dot's color survives; there is no action, so a click does nothing).
    private static func dotInfo(_ title: String, hue: CGFloat) -> NSMenuItem {
        let text = "● \(title)"
        let it = NSMenuItem(title: text, action: nil, keyEquivalent: "")
        it.isEnabled = true
        let attr = NSMutableAttributedString(string: text)
        attr.addAttribute(.foregroundColor,
                          value: NSColor(deviceHue: hue, saturation: 0.85, brightness: 0.95, alpha: 1.0),
                          range: NSRange(location: 0, length: 1))
        it.attributedTitle = attr
        return it
    }

    private static func irisTrim(_ s: String, _ n: Int) -> String {
        s.count <= n ? s : String(s.prefix(n - 1)) + "…"
    }

    private static func irisAge(_ sec: Int) -> String {
        sec < 60 ? "\(sec)s ago" : sec < 3600 ? "\(sec / 60)m ago" : "\(sec / 3600)h ago"
    }

    /// "2026-09-26T06:59:00.000Z" → "Sep 25 23:59" in the local zone.
    private static func irisShortDate(_ iso: String) -> String {
        let f = ISO8601DateFormatter()
        f.formatOptions = [.withInternetDateTime, .withFractionalSeconds]
        let d = f.date(from: iso) ?? { f.formatOptions = [.withInternetDateTime]; return f.date(from: iso) }()
        guard let date = d else { return iso }
        let out = DateFormatter()
        out.dateFormat = "MMM d HH:mm"
        return out.string(from: date)
    }

    private static func irisClock(_ iso: String) -> String {
        let f = ISO8601DateFormatter()
        f.formatOptions = [.withInternetDateTime, .withFractionalSeconds]
        guard let date = f.date(from: iso) else { return String(iso.dropFirst(11).prefix(5)) }
        let out = DateFormatter()
        out.dateFormat = "HH:mm"
        return out.string(from: date)
    }

    /// Deskflow KVM submenu. Parent title shows the configured label + role
    /// + run state (green dot when a deskflow-core is alive); the submenu
    /// drives the LaunchAgent (Start/Stop/Restart) so the KVM can be managed
    /// without the GUI app. Only built when a deskflow.json marks this machine.
    private static func buildDeskflow(state: StateSnapshot, target: AppDelegate) -> NSMenuItem {
        let d = state.deskflow
        let roleTag = d.role.isEmpty ? "" : " (\(d.role))"
        let dot = d.running ? "●" : "○"
        let title = "\(dot) \(d.label)\(roleTag): \(d.running ? "running" : "stopped")"
        let parent = NSMenuItem(title: title, action: nil, keyEquivalent: "")
        // Tint the leading dot green when running, gray when stopped — same
        // glance-vocabulary as the Claude session rows.
        let attr = NSMutableAttributedString(string: title)
        let dotColor = d.running
            ? NSColor(deviceHue: 0.33, saturation: 0.70, brightness: 0.78, alpha: 1.0)
            : NSColor(deviceWhite: 0.55, alpha: 1.0)
        attr.addAttribute(.foregroundColor, value: dotColor,
                          range: NSRange(location: 0, length: 1))
        parent.attributedTitle = attr

        let sub = NSMenu()
        let start = item("Start", selector: #selector(AppDelegate.deskflowStart), target: target)
        sub.addItem(item("Desktop Layout…", selector: #selector(AppDelegate.openDisplayLayout), target: target))
        sub.addItem(.separator())
        start.isEnabled = !d.running
        sub.addItem(start)
        let stop = item("Stop", selector: #selector(AppDelegate.deskflowStop), target: target)
        stop.isEnabled = d.running
        sub.addItem(stop)
        sub.addItem(item("Restart", selector: #selector(AppDelegate.deskflowRestart), target: target))
        sub.addItem(item("Wake Seat", selector: #selector(AppDelegate.deskflowWakeSeat), target: target))
        sub.addItem(.separator())
        sub.addItem(item("Open Deskflow log", selector: #selector(AppDelegate.openDeskflowLog), target: target))
        sub.addItem(item("Edit Deskflow config", selector: #selector(AppDelegate.openDeskflowConfig), target: target))
        parent.submenu = sub
        return parent
    }

}
