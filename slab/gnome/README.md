# Slab for Fedora

Run `./install.sh` from this directory on GNOME Shell 51. The installer installs Slab for the current user. Keep the checkout in place for the Prox tools.

Enable Slab in the GNOME Extensions app or run `gnome-extensions enable slab@aesthetic.computer`. If GNOME has yet to discover the extension, sign out and back in first.

To update, run `./install.sh` again. Each build is installed in its own directory, and the installer turns Slab off and on so the running shell loads it. The first time, or when `extension.js` (the loader) itself changes, the running shell cannot do that. Then either sign out and back in, or press Alt+F2, enter `lg`, and enter the `import(...)` line the installer prints: `hot-load.js` hands the shell Slab through a fresh path, so nothing has to close.

Press **Super + Alt + T** (Windows + Option + T) to tile terminal, Aesel and Aesthetic Computer windows on the current workspace. Each display gets its own grid below the top bar. Rows expand to fill the display, and windows stay close to their previous positions. Fullscreen and minimized windows keep their positions. A short notice confirms how many windows were tiled.

Press **Super + Alt + arrow** to move focus to the session window in that direction. While Slab is enabled it takes these chords from GNOME's workspace and overview shortcuts, and returns them when disabled. Ctrl + Alt + arrows and Super + Page Up/Down still switch workspaces.

Turn on **Auto tile** in the Slab menu to arrange the grid as windows open and close. A manual tile works with either setting.

**New Aesel window** opens a GNOME Terminal that inherits Slab’s status background. Working sessions use a lifted purple, sessions awaiting input use pink, and completed sessions settle to deep violet. In a terminal opened elsewhere, an application can paint over its background. To inherit the full theme when launching Aesel by hand, use `AESEL_GROUND=inherit aesel`.

The top bar shows the Slab polygon: one edge per live session, coloured by that session's status. One session is a line, two are parallel bars, and three or more form a polygon that turns faster as more sessions await input. With no sessions a slow rainbow line rests there. A ◉ count appears beside it when sessions await input. **Copy Prox handle** copies a session’s `host:name` address. **Focus window** lists the terminal and Aesthetic Computer windows on the current workspace.

**Terminal font** sets the font of every GNOME Terminal profile, and open terminals redraw at once. The menu stays open so fonts can be tried in a row, and a font that was in use before Slab changed it joins the list. Pixel fonts are sharp only at their own pixel sizes, so entries are written like `Terminus 12px`. A font installed while terminals are open is not known to them: it appears once every GNOME Terminal window has been closed and one is opened again. To change the list:

```sh
gsettings --schemadir ~/.local/share/gnome-shell/extensions/slab@aesthetic.computer/schemas \
    set org.gnome.shell.extensions.slab terminal-fonts "['Terminus 12px', 'Unifont 16px']"
```

The panel publishes live local markers to the Prox ledger and starts the loopback Prox service for Aesel’s `/agents`. Local list, find, message delivery and desktop pokes are supported. This Fedora build does not run the macOS fleet ledger server and the polygon has no subagent beads.

## Prox eggs

Each session's terminal window wears its egg in the top right corner, with the session's name under it. The egg is Slab's flat rock sigil, drawn from the same seed as on a Mac. It turns while the session works, turns the other way while it awaits input, and rests otherwise. The 3D stones, their sounds and their cards are not in this build.

GNOME Terminal runs every window in one process, so Slab finds a session's window by showing the session's name in the window title for two seconds when the session first appears. A session in a background tab at that moment gets no egg until Slab is reloaded.

## Claude Code

`./install.sh` adds hooks to `~/.claude/settings.json` (existing hooks are kept) and installs `claude-hook.py` in `~/.local/share/slab/hooks`. Each Claude Code session then writes its own marker: working on a prompt or tool use, awaiting on a permission question, complete when the turn ends. Sessions started before the install join when they are restarted. Use `./install.sh --no-hooks` to leave Claude Code alone.
