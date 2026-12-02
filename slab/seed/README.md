# Slab terminal seed

Terminal.app profiles for new Slab machines. Live status colors come from
`AppDelegate.statusDecor`; `TerminalReadability` checks their contrast after
status, pulse, and message tints are combined.

Slab preserves app-supplied colors. Its sixteen ANSI swatches span red, orange,
yellow, green, blue, indigo and violet, adjusted to at least 4.5:1 against each
status page. Default text targets 7:1, bold ink 4.5:1, and the cursor 3:1.
The extended 256-color cube and truecolor remain app-owned: Terminal has no
per-character contrast floor for them or faint text. iTerm2 uses its native
per-character minimum contrast.

The menubar imports `Slab-Rainbow-v3-dark` or `-light` once, matching the
seat, so a window opens with ANSI swatches made for its page. It then applies
colors independently to each tab. It closes only the import's own temporary window; running sessions
are preserved. Reinstalling the menubar updates live tabs without reseeding or
quitting Terminal.

`codex-slab` prepares Terminal's page before Codex probes its colors, then
records that appearance in the session marker. Status hues continue changing;
an existing Codex session keeps its startup light/dark appearance because Codex
caches that background. New sessions pick up the current Slab appearance.
Older sessions without the marker continue following the appearance setting;
resume them through `codex-slab` if their app colors were chosen for the wrong
background. Slab never restarts an active agent to change its colors.

## What's here

- `terminal-profiles.plist` — the `Grass` base profile plus every
  `Slab-<state>-<dark|light>[-pulse]` settings set (the named profiles the Slab
  menubar switches between per Claude Code session status). Colors + font are
  captured verbatim.
- `terminal-profiles.list` — plain-text manifest of the profile names in the
  plist (the installer reads names from here, not by parsing the binary plist).
- `fonts/` — Monaspace Argon (Regular/Bold/Italic/BoldItalic/Medium/Light), the
  font the seeded profiles were captured in, and Atkinson Hyperlegible Mono
  Tight, the fleet terminal font. Installed into `~/Library/Fonts`.
- `terminal-font` — the PostScript name of the fleet terminal font. `slab-font`
  applies it to the Slab profiles and to open tabs.

## Terminal font

```bash
slab-font              # wanted font, and what Terminal uses now
slab-font set          # apply the fleet font on this Mac
slab-font set NAME     # keep a different font on this Mac only
slab-font test         # tiny text test: your smallest readable size per font
slab-font sheet        # contact sheet of the candidates, 6 to 14 pt
slab-font ocr          # machine test with Apple's text recognizer
```

A Mac adopts a new fleet font on its first Claude session after a pull: the
session-start hook runs `slab-font ensure`, which copies the seed fonts and
changes the profiles and open tabs once. A Mac's own choice in
`~/.config/slab/terminal-font` wins over the fleet font.

Atkinson Hyperlegible Mono Tight is Atkinson Hyperlegible Mono with its cell
narrowed from 0.632 em to 0.600 em; the letter shapes are unchanged.
`fonts/build-atkinson-tight.py` rebuilds it, and it ships under the SIL Open
Font License beside it. Terminal has no scriptable character spacing, which is
why the spacing lives in the font. iTerm2 keeps its own font.

## Install / redeploy on a machine

```bash
slab-seed-terminal            # merge profiles + set Grass as default & startup
slab-seed-terminal --no-default   # profiles only, leave default profile alone
slab-seed-terminal --seed PATH    # use an alternate seed plist
```

`install.sh` calls this automatically. Quit Terminal first (the script does this
for you) so its in-memory copy doesn't clobber the plist edits on exit; relaunch
Terminal afterward.

## Re-capture the seed (when you tweak the palette on the reference machine)

The Slab menubar can create/adjust the `Slab-*` sets live. Once they look right,
re-export them into this seed:

```bash
node ../bin/slab-capture-terminal.mjs   # or the python snippet in that file's header
```

This rewrites `terminal-profiles.plist` + `.list` from the current machine's
`com.apple.Terminal` preferences (Grass + all `Slab-*` sets). Commit the result.
