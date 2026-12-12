import Gio from 'gi://Gio';
import GLib from 'gi://GLib';
import Meta from 'gi://Meta';
import Shell from 'gi://Shell';
import * as Main from 'resource:///org/gnome/shell/ui/main.js';

import {neighbor, tileFrames} from './layout.js';
import {enablePanel} from './panel.js';

const apps = new Set([
    'aesthetic computer', 'aesthetic-computer', 'aesthetic.computer', 'computer.aesthetic.app',
    'aesel', 'computer.aesthetic.aesel', 'computer.aesthetic.easel',
    'org.gnome.terminal', 'gnome-terminal-server', 'org.gnome.ptyxis', 'org.gnome.console',
    'kgx', 'foot', 'footclient', 'com.mitchellh.ghostty', 'ghostty', 'kitty', 'alacritty', 'org.wezfurlong.wezterm',
    'org.kde.konsole', 'konsole', 'xterm', 'xfce4-terminal',
]);

const directions = ['left', 'right', 'up', 'down'];
// GNOME binds Super+Alt+arrows to these by default; Slab borrows the chords while enabled.
const builtin = ['org.gnome.desktop.wm.keybindings', 'org.gnome.shell.keybindings'];
const chord = accelerator => accelerator.toLowerCase().split(/[<>]+/).filter(Boolean).sort().join('+');

function eligible(win) {
    if (win.get_window_type() !== Meta.WindowType.NORMAL || win.get_transient_for() ||
        win.minimized || win.is_fullscreen() || win.get_monitor() < 0 ||
        (!win.get_maximize_flags() && (!win.allows_resize() || !win.allows_move())))
        return false;

    const ids = [win.get_gtk_application_id(), win.get_wm_class(), win.get_wm_class_instance(),
        Shell.WindowTracker.get_default().get_window_app(win)?.get_id()]
        .filter(Boolean).map(id => id.toLowerCase().replace(/\.desktop$/, ''));
    if (ids.some(id => apps.has(id)))
        return true;
    const isBrowser = ids.some(id => /^(?:chromium(?:-browser)?|google-chrome(?:-stable)?|org\.chromium\.chromium|com\.google\.chrome|firefox|org\.mozilla\.firefox|crx_\w+)$/.test(id));
    return isBrowser && /(?:^|\s[-–—|]\s)aesthetic[ .]computer(?:\s[-–—]\s(?:chromium|google chrome|mozilla firefox))?$/i.test(win.get_title() ?? '');
}

// Loaded by extension.js from a build directory, so an update needs no new login.
export class Slab {
    constructor(extension) {
        this.extension = extension;
    }

    enable() {
        this._settings = this.extension.getSettings();
        this._signals = [];
        this._workspaceSignals = [];
        this._pending = 0;
        this._settling = 0;
        this._lastLayout = null;
        this._cleanupPanel = enablePanel(this, () => this.tile());
        Main.wm.addKeybinding('slab-tile', this._settings, Meta.KeyBindingFlags.IGNORE_AUTOREPEAT,
            Shell.ActionMode.NORMAL, () => {
                const count = this.tile();
                Main.osdWindowManager.showAll(Gio.ThemedIcon.new('view-grid-symbolic'),
                    count ? 'Tiled ' + count + (count === 1 ? ' window' : ' windows') : 'No session windows here');
            });
        this._borrowChords();
        for (const direction of directions) {
            Main.wm.addKeybinding('slab-focus-' + direction, this._settings, Meta.KeyBindingFlags.NONE,
                Shell.ActionMode.NORMAL, () => this.focus(direction));
        }

        this._watch(global.workspace_manager, 'active-workspace-changed', () => this._watchWorkspace());
        for (const signal of ['map', 'minimize', 'unminimize', 'destroy'])
            this._watch(global.window_manager, signal, () => this._queueTile());
        for (const signal of ['workareas-changed', 'window-entered-monitor'])
            this._watch(global.display, signal, () => this._queueTile());
        this._watch(this._settings, 'changed::auto-tile', () => {
            this._lastLayout = null;
            this._queueTile();
        });
        this._watchWorkspace();
    }

    _borrowChords() {
        const wanted = new Set(directions.flatMap(d => this._settings.get_strv('slab-focus-' + d)).map(chord));
        this._borrowed = [];
        for (const schema of builtin) {
            const settings = new Gio.Settings({schema_id: schema});
            for (const key of settings.settings_schema.list_keys()) {
                if (settings.settings_schema.get_key(key).get_value_type().dup_string() !== 'as')
                    continue;
                const taken = settings.get_strv(key).filter(accelerator => wanted.has(chord(accelerator)));
                if (!taken.length)
                    continue;
                settings.set_strv(key, settings.get_strv(key).filter(accelerator => !taken.includes(accelerator)));
                this._borrowed.push([settings, key, taken]);
            }
        }
    }

    focus(direction) {
        const windows = this.windows();
        const frames = windows.map(win => win.get_frame_rect());
        const focused = global.display.focus_window;
        let current = windows.indexOf(focused);
        if (current < 0 && focused)
            current = frames.push(focused.get_frame_rect()) - 1;
        const target = current < 0 ? 0 : neighbor(frames, current, direction);
        if (windows[target])
            Main.activateWindow(windows[target]);
    }

    _watch(object, signal, callback) {
        this._signals.push([object, object.connect(signal, callback)]);
    }

    _watchWorkspace() {
        for (const [workspace, id] of this._workspaceSignals)
            workspace.disconnect(id);
        const workspace = global.workspace_manager.get_active_workspace();
        this._workspaceSignals = ['window-added', 'window-removed'].map(signal =>
            [workspace, workspace.connect(signal, () => this._queueTile())]);
        this._lastLayout = null;
        this._queueTile();
    }

    windows() {
        return global.workspace_manager.get_active_workspace().list_windows().filter(eligible)
            .sort((a, b) => a.get_stable_sequence() - b.get_stable_sequence());
    }

    _queueTile() {
        if (!this._settings.get_boolean('auto-tile') || this._pending)
            return;
        this._pending = GLib.timeout_add(GLib.PRIORITY_DEFAULT, 200, () => {
            this._pending = 0;
            if (this._settings.get_boolean('auto-tile'))
                this.tile(false);
            return GLib.SOURCE_REMOVE;
        });
    }

    tile(force = true, again = 0) {
        const windows = this.windows();
        const workspace = global.workspace_manager.get_active_workspace();
        const groups = new Map();
        for (const window of windows) {
            const monitor = window.get_monitor();
            if (!groups.has(monitor))
                groups.set(monitor, {area: workspace.get_work_area_for_monitor(monitor), windows: []});
            groups.get(monitor).windows.push(window);
        }
        const signature = JSON.stringify(Array.from(groups, ([monitor, group]) => [
            monitor, group.area.x, group.area.y, group.area.width, group.area.height,
            group.windows.map(win => win.get_stable_sequence()),
        ]));
        if (!force && signature === this._lastLayout)
            return 0;

        let restored = false;
        for (const {area, windows: group} of groups.values()) {
            const frames = tileFrames(group.map(win => win.get_frame_rect()), area);
            group.forEach((win, i) => {
                const {x, y, width, height} = frames[i];
                if (win.get_maximize_flags()) {
                    win.set_unmaximize_flags(Meta.MaximizeFlags.BOTH);
                    restored = true;
                }
                win.move_resize_frame(true, x, y, width, height);
            });
        }
        this._lastLayout = signature;
        // A window leaving the maximized state settles on its saved size and new
        // decorations over a couple of configures, so place it twice more.
        const left = again ? again - 1 : restored ? 2 : 0;
        if (left && !this._settling) {
            this._settling = GLib.timeout_add(GLib.PRIORITY_DEFAULT, 200, () => {
                this._settling = 0;
                this.tile(true, left);
                return GLib.SOURCE_REMOVE;
            });
        }
        return windows.length;
    }

    disable() {
        if (this._pending)
            GLib.Source.remove(this._pending);
        this._pending = 0;
        if (this._settling)
            GLib.Source.remove(this._settling);
        this._settling = 0;
        for (const [object, id] of [...this._workspaceSignals, ...this._signals])
            object.disconnect(id);
        this._signals = [];
        this._workspaceSignals = [];
        Main.wm.removeKeybinding('slab-tile');
        for (const direction of directions)
            Main.wm.removeKeybinding('slab-focus-' + direction);
        for (const [settings, key, taken] of this._borrowed)
            settings.set_strv(key, [...settings.get_strv(key), ...taken]);
        this._borrowed = [];
        this._cleanupPanel?.();
        this._cleanupPanel = null;
        this._settings = null;
        this._lastLayout = null;
    }
}
