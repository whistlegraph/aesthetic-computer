# Aesel entry points

| Command | Interface |
| --- | --- |
| `aesel [directory] [options]` | Open the terminal interface (pro unless `piece`, `--piece` or `--genre` asks for the piece interface). This is the name to give people. |
| `aesel app` | Open or activate the native SwiftUI Mac app. |
| `a` | The same command as `aesel`, installed only where nothing else answers to `a`. |
| `aes`, `ac`, `easel` | The same command as `aesel`. macOS has its own `/usr/sbin/ac`, which often answers first. |

The native app manages its own saved threads. Workspace and engine flags are
TUI options. The GUI launcher checks the bundle identity
`computer.aesthetic.aesel.native` and rejects the retired Electron app, including
explicit overrides. It searches `~/Applications/Aesel Native.app` and
`/Applications/Aesel Native.app`; `AESEL_DESKTOP_APP` selects another native bundle.

The native app is built from `apple/aesel`. Shared notebook assets live in
`aesel/shared`; the terminal runtime remains in `aesel/src`. See the
[native README](../../apple/aesel/README.md) for build and installation instructions.
