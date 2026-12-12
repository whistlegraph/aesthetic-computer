import Clutter from 'gi://Clutter';
import Gio from 'gi://Gio';
import GLib from 'gi://GLib';
import St from 'gi://St';
import * as Main from 'resource:///org/gnome/shell/ui/main.js';
import * as PanelMenu from 'resource:///org/gnome/shell/ui/panelMenu.js';
import * as PopupMenu from 'resource:///org/gnome/shell/ui/popupMenu.js';

import {setTerminalFont, terminalFont} from './fonts.js';
import {eggs} from './egg.js';
import {polygon} from './polygon.js';

function launchAesel() {
    const aesel = GLib.find_program_in_path('aesel') ??
        GLib.build_filenamev([GLib.get_home_dir(), '.local', 'bin', 'aesel']);
    const launcher = new Gio.SubprocessLauncher({flags: Gio.SubprocessFlags.NONE});
    launcher.set_cwd(GLib.get_home_dir());
    try {
        launcher.spawnv(['gnome-terminal', '--window', '--', 'env',
            'AESEL_GROUND=inherit', 'EASEL_GROUND=inherit', aesel]);
    } catch (error) {
        Main.notifyError('Open Aesel', error.message);
    }
}

export function enablePanel(slab, tile) {
    const extension = slab.extension;
    let current = [];
    let problem = '';
    let stopped = false;
    const button = new PanelMenu.Button(0.5, 'Slab');
    const icon = polygon();
    const overlay = eggs(() => slab.windows());
    const label = new St.Label({y_align: Clutter.ActorAlign.CENTER, visible: false});
    const box = new St.BoxLayout({style: 'spacing: 4px;'});
    box.add_child(icon.area);
    box.add_child(label);
    button.add_child(box);
    Main.panel.addToStatusArea(extension.uuid, button);
    const settings = extension.getSettings();
    button.menu.addAction('Tile windows    Super+Alt+T', () => tile());
    const auto = new PopupMenu.PopupSwitchMenuItem('Auto-tile windows', settings.get_boolean('auto-tile'));
    auto.connect('toggled', (_item, value) => settings.set_boolean('auto-tile', value));
    const settingSignal = settings.connect('changed::auto-tile', () => auto.setToggleState(settings.get_boolean('auto-tile')));
    button.menu.addMenuItem(auto);
    button.menu.addAction('New Aesel window', launchAesel);
    const sessions = new PopupMenu.PopupSubMenuMenuItem('Copy Prox handle');
    const windows = new PopupMenu.PopupSubMenuMenuItem('Focus window');
    const fonts = new PopupMenu.PopupSubMenuMenuItem('Terminal font');
    button.menu.addMenuItem(sessions);
    button.menu.addMenuItem(windows);
    button.menu.addMenuItem(fonts);

    // Choosing a font leaves the menu open, so several can be tried in a row.
    function renderFonts() {
        const now = terminalFont();
        fonts.visible = now !== null;
        fonts.menu.removeAll();
        const known = settings.get_strv('terminal-fonts');
        for (const font of new Set([...known, now].filter(Boolean))) {
            const item = new PopupMenu.PopupMenuItem(font);
            item.setOrnament(font === now ? PopupMenu.Ornament.DOT : PopupMenu.Ornament.NONE);
            item.activate = () => {
                // Keep a font Slab did not offer, so it can be chosen again.
                if (now && !known.includes(now))
                    settings.set_strv('terminal-fonts', [...known, now]);
                setTerminalFont(font);
                renderFonts();
            };
            fonts.menu.addMenuItem(item);
        }
    }

    function renderSessions() {
        sessions.menu.removeAll();
        for (const session of current) {
            const handle = session.host + ':' + session.name;
            sessions.menu.addAction(session.name + '  ·  ' + session.status,
                () => St.Clipboard.get_default().set_text(St.ClipboardType.CLIPBOARD, handle));
        }
        if (!current.length)
            sessions.menu.addMenuItem(new PopupMenu.PopupMenuItem(problem || 'No live sessions', {reactive: false}));
        const waiting = current.filter(s => s.status === 'awaiting').length;
        icon.set(current);
        label.text = '◉ ' + waiting;
        label.visible = waiting > 0;
        button.accessible_name = 'Slab, ' + current.length + ' sessions, ' + waiting + ' awaiting input';
    }
    button.menu.connect('open-state-changed', (_menu, open) => {
        if (!open)
            return;
        windows.menu.removeAll();
        for (const w of slab.windows()) {
            const title = w.get_title() || w.get_wm_class() || 'Window';
            windows.menu.addAction(title.slice(0, 65), () => Main.activateWindow(w));
        }
        if (!windows.menu.numMenuItems)
            windows.menu.addMenuItem(new PopupMenu.PopupMenuItem('No windows on this workspace', {reactive: false}));
        renderSessions();
        renderFonts();
    });

    const monitor = Gio.Subprocess.new(['/usr/bin/python3', extension.path + '/sessions.py'],
        Gio.SubprocessFlags.STDOUT_PIPE | Gio.SubprocessFlags.STDIN_PIPE);
    const input = new Gio.DataInputStream({base_stream: monitor.get_stdout_pipe()});
    const cancel = new Gio.Cancellable();
    function read() {
        input.read_line_async(GLib.PRIORITY_DEFAULT, cancel, (stream, result) => {
            if (stopped)
                return;
            try {
                const [line] = stream.read_line_finish_utf8(result);
                if (line === null)
                    throw new Error('Session monitor stopped');
                current = JSON.parse(line);
                overlay.set(current);
                renderSessions();
                read();
            } catch (error) {
                current = [];
                overlay.set(current);
                problem = error.message;
                renderSessions();
                console.error(error);
            }
        });
    }
    read();
    let prox;
    if (GLib.file_test(extension.path + '/prox-mcp.mjs', GLib.FileTest.EXISTS)) {
        try {
            prox = Gio.Subprocess.new(['/usr/bin/node', extension.path + '/prox-mcp.mjs', '--http', '7773'],
                Gio.SubprocessFlags.NONE);
        } catch (error) {
            console.error(error);
        }
    }
    return () => {
        stopped = true;
        icon.stop();
        overlay.stop();
        cancel.cancel();
        monitor.get_stdin_pipe().close(null);
        if (prox) prox.force_exit();
        settings.disconnect(settingSignal);
        button.destroy();
    };
}
