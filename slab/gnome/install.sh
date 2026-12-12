#!/usr/bin/env bash
set -eu

here=$(cd -- "$(dirname -- "$0")" && pwd -P)
uuid=slab@aesthetic.computer
source_dir="$here/$uuid"
destination="${XDG_DATA_HOME:-$HOME/.local/share}/gnome-shell/extensions/$uuid"
prox=$(realpath -e -- "$here/../bin/prox-mcp.mjs")
modules=(slab.js layout.js panel.js polygon.js fonts.js egg.js)

# Validate the complete build before updating a previous installation.
for required in metadata.json extension.js sessions.py "${modules[@]}"; do
    test -f "$source_dir/$required" || { echo "Missing $source_dir/$required" >&2; exit 1; }
done
glib-compile-schemas --strict --dry-run "$source_dir/schemas"

# The shell never forgets a module it has imported, so each build gets a
# directory named for its contents and extension.js imports the current one.
build=$(cd -- "$source_dir" && cat -- "${modules[@]}" | sha256sum | cut -c1-12)
install -d -- "$destination/schemas" "$destination/build/$build"
install -m 644 -- "${modules[@]/#/$source_dir/}" "$destination/build/$build/"
install -m 644 -- "$source_dir"/{metadata.json,sessions.py} "$here/hot-load.js" "$destination/"
install -m 644 -- "$source_dir"/schemas/*.gschema.xml "$destination/schemas/"
glib-compile-schemas --strict "$destination/schemas"
ln -sfnT -- "$prox" "$destination/prox-mcp.mjs"
# Leave the loader's timestamp alone unless it changed: it tells us below
# whether the running shell already has this loader.
cmp -s -- "$source_dir/extension.js" "$destination/extension.js" ||
    install -m 644 -- "$source_dir/extension.js" "$destination/extension.js"
printf '%s\n' "$build" > "$destination/current.tmp"
mv -f -- "$destination/current.tmp" "$destination/current"
find "$destination/build" -mindepth 1 -maxdepth 1 ! -name "$build" -exec rm -rf -- {} +
rm -f -- "$destination"/{layout,panel,polygon}.js
printf 'Installed Slab build %s in %s\n' "$build" "$destination"

# Claude Code sessions write their own markers through hooks (skip with --no-hooks).
# Existing hooks are kept; a session started before this picks them up when restarted.
if [ "${1:-}" != --no-hooks ] && [ -d "$HOME/.claude" ]; then
    hook="${SLAB_HOME:-$HOME/.local/share/slab}/hooks/claude-hook.py"
    install -D -m 755 -- "$here/claude-hook.py" "$hook"
    python3 - "$HOME/.claude/settings.json" "$hook" <<'PY'
import json, os, sys
path, hook = sys.argv[1:]
try:
    settings = json.load(open(path))
except FileNotFoundError:
    settings = {}
hooks = settings.setdefault("hooks", {})
changed = False
for event, word in dict(UserPromptSubmit="prompt", PostToolUse="working", Notification="awaiting",
                        Stop="complete", SessionEnd="end").items():
    entries = hooks.setdefault(event, [])
    if not any(hook in h.get("command", "") for e in entries for h in e.get("hooks", [])):
        entries.append(dict(hooks=[dict(type="command", command=f"{hook} {word}")]))
        changed = True
if changed:
    with open(path + ".slab-tmp", "w") as f:
        json.dump(settings, f, indent=2)
        f.write("\n")
    os.replace(path + ".slab-tmp", path)
    print("Added Slab hooks to", path)
PY
fi

# The running shell has this loader if it started after the loader was written,
# or if hot-load.js gave it Slab through a fresh path.
shell=$(pgrep -o -u "$(id -u)" -x gnome-shell || true)
info=$(gnome-extensions info "$uuid" 2>/dev/null || true)
loaded=no
if [ -n "$shell" ] && [ "$(stat -c %Y "/proc/$shell")" -gt "$(stat -c %Y "$destination/extension.js")" ]; then loaded=yes; fi
case "$info" in *"Path: "*/slab-hot-*) loaded=yes ;; esac
if [ "$loaded" = yes ] && printf '%s' "$info" | grep -q 'Enabled: Yes'; then
    gnome-extensions disable "$uuid" && gnome-extensions enable "$uuid"
    echo 'Reloaded Slab in the running shell.'
else
    cat <<EOF
The running shell does not have this Slab yet. Either sign out and back in, or
press Alt+F2, enter lg, and enter this line (Escape closes it):

  import('file://$destination/hot-load.js')

Later updates reload in place.
EOF
fi
