import AppKit

// Hook fast-path: `slab-menubar hook <event>` is how a downloaded Slab tracks
// sessions without `jq` on the machine. It runs on every prompt and every tool
// call, so it comes first and exits before anything else is touched.
if HookCLI.handleIfPresent(CommandLine.arguments) { exit(0) }

// CLI fast-path: `slab-menubar ledger …` resolves handles from the kept
// on-disk cache and exits before any menubar bootstrap.
if LedgerCLI.handleIfPresent(CommandLine.arguments) { exit(0) }

// `slab-menubar --pad-deck-shot <folder>` draws Pad Hand's deck for every
// kind of pad into PNGs and exits: a way to look at it with no pad in the hand.
if let flag = CommandLine.arguments.firstIndex(of: "--pad-deck-shot"), flag + 1 < CommandLine.arguments.count {
    PadDeck.shots(to: CommandLine.arguments[flag + 1])
    exit(0)
}

let app = NSApplication.shared
app.setActivationPolicy(.accessory)
// Isolated editor mode is also useful for UI verification without a second menubar daemon.
if CommandLine.arguments.contains("--display-layout") {
    DisplayLayoutWindow.show()
    app.run()
    exit(0)
}
let delegate = AppDelegate()
app.delegate = delegate
app.run()
