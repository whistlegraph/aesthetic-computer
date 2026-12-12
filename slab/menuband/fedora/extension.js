import Clutter from 'gi://Clutter';
import Gio from 'gi://Gio';
import GLib from 'gi://GLib';
import St from 'gi://St';

import {Extension} from 'resource:///org/gnome/shell/extensions/extension.js';
import * as Main from 'resource:///org/gnome/shell/ui/main.js';
import * as PanelMenu from 'resource:///org/gnome/shell/ui/panelMenu.js';
import * as PopupMenu from 'resource:///org/gnome/shell/ui/popupMenu.js';

// Menu Band's Notepat colors and lower MilkyTracker keyjazz octave.
const NATURALS = [0, 2, 4, 5, 7, 9, 11, 12];
const COLORS = ['#ff3232', '#ffa000', '#ffe600', '#32c832', '#3278ff', '#8232c8', '#b450ff', '#ff3232'];
const NAMES = ['C', 'C♯', 'D', 'D♯', 'E', 'F', 'F♯', 'G', 'G♯', 'A', 'A♯', 'B', 'C'];
const KEYMAP = 'zsxdcvgbhnjmq';
const RATE = 24000;

function pluck(midi) {
    const frequency = 440 * 2 ** ((midi - 69) / 12);
    const samples = new Int16Array(RATE / 2);
    for (let i = 0; i < samples.length; i++) {
        const t = i / RATE;
        const phase = 2 * Math.PI * frequency * t;
        const envelope = Math.min(1, i / 65, (samples.length - i) / 200) * Math.exp(-9 * t);
        const tone = Math.sin(phase) + 0.26 * Math.sin(2 * phase) + 0.12 * Math.sin(3 * phase);
        samples[i] = 5800 * envelope * tone;
    }
    return new GLib.Bytes(new Uint8Array(samples.buffer));
}

export default class MenuBand extends Extension {
    enable() {
        this._octave = 4;
        this._voices = new Set();
        this._samples = new Map();
        this._keys = new Map();
        this._panel = new PanelMenu.Button(0.5, 'Menu Band');
        // GNOME 51 normally toggles on every press anywhere in a panel button.
        // The piano and its adjacent menu button need independent click targets.
        this._panel._clickGesture.set_enabled(false);
        const row = new St.BoxLayout();
        this._panel.add_child(row);
        this._piano = new St.Widget({
            layout_manager: new Clutter.FixedLayout(),
            y_align: Clutter.ActorAlign.CENTER,
        });
        row.add_child(this._piano);
        for (const [i, note] of NATURALS.entries())
            this._createKey(note, i, COLORS[i], false);
        for (const [i, note] of NATURALS.entries()) {
            if (NATURALS[i + 1] === note + 2)
                this._createKey(note + 1, i + 1, '#17151b', true);
        }
        this._theme = St.ThemeContext.get_for_stage(global.stage);
        this._scaleSignal = this._theme.connect('notify::scale-factor', () => this._sizeKeys());
        this._sizeKeys();

        const menuButton = new St.Button({
            can_focus: true, accessible_name: 'Menu Band options',
            child: new St.Icon({icon_name: 'pan-down-symbolic', style: 'icon-size: 12px;'}),
        });
        menuButton.connect('clicked', () => this._panel.menu.toggle());
        row.add_child(menuButton);

        this._range = new PopupMenu.PopupMenuItem('', {reactive: false});
        this._panel.menu.addMenuItem(this._range);
        this._panel.menu.addMenuItem(new PopupMenu.PopupMenuItem(
            'Play Z S X D C V G B H N J M Q', {reactive: false}));
        this._panel.menu.addMenuItem(new PopupMenu.PopupSeparatorMenuItem());
        this._octaves = new Map();
        for (const octave of [3, 4, 5]) {
            const item = this._panel.menu.addAction('Octave ' + octave, () => this._setOctave(octave));
            this._octaves.set(octave, item);
        }
        this._setOctave(4);

        const controller = new Clutter.KeyController();
        controller.connect('key-press', () => {
            const [, symbol] = controller.get_key();
            const note = KEYMAP.indexOf(String.fromCharCode(symbol).toLowerCase());
            if (note < 0)
                return Clutter.EVENT_PROPAGATE;
            this._play(note);
            return Clutter.EVENT_STOP;
        });
        this._panel.menu.actor.add_action_full('menu-band-notes', Clutter.EventPhase.CAPTURE, controller);
        Main.panel.addToStatusArea(this.uuid, this._panel);
    }

    _createKey(note, column, color, accidental) {
        const key = new St.Button({
            style_class: 'menuband-key',
            style: 'background-color: ' + color + ';',
            can_focus: true,
            track_hover: true,
        });
        key.connect('clicked', () => this._play(note));
        this._keys.set(note, {key, column, accidental});
        this._piano.add_child(key);
    }

    _sizeKeys() {
        const scale = this._theme.scale_factor;
        const width = 10 * scale;
        this._piano.set_size(width * NATURALS.length, 18 * scale);
        for (const {key, column, accidental} of this._keys.values()) {
            key.set_position(column * width - (accidental ? 3 * scale : 0), 0);
            key.set_size(accidental ? 6 * scale : width, (accidental ? 11 : 18) * scale);
        }
    }

    _setOctave(octave) {
        this._octave = octave;
        this._range.label.text = `Menu Band · C${octave}–C${octave + 1}`;
        for (const [n, item] of this._octaves)
            item.setOrnament(n === octave ? PopupMenu.Ornament.DOT : PopupMenu.Ornament.NONE);
        for (const [note, {key}] of this._keys)
            key.accessible_name = NAMES[note] + (note === 12 ? octave + 1 : octave);
    }

    _play(note) {
        const midi = 12 * (this._octave + 1) + note;
        if (!this._samples.has(midi))
            this._samples.set(midi, pluck(midi));
        const voices = this._voices;
        if (voices.size >= 12)
            return;
        try {
            const player = Gio.Subprocess.new(['pw-play', '--raw', '--rate', String(RATE),
                '--channels', '1', '--format', 's16', '--latency', '12ms', '-'],
            Gio.SubprocessFlags.STDIN_PIPE | Gio.SubprocessFlags.STDERR_SILENCE);
            voices.add(player);
            player.communicate_async(this._samples.get(midi), null, (proc, result) => {
                try {
                    proc.communicate_finish(result);
                    if (voices.has(proc) && !proc.get_successful())
                        this._audioError();
                } catch {
                    if (voices.has(proc))
                        this._audioError();
                } finally {
                    voices.delete(proc);
                }
            });
        } catch {
            this._audioError();
        }
    }

    _audioError() {
        if (!this._errorShown) {
            this._errorShown = true;
            Main.notify('Menu Band', 'Audio playback failed. Check pw-play and your PipeWire output.');
        }
    }

    disable() {
        this._theme.disconnect(this._scaleSignal);
        for (const player of this._voices)
            player.force_exit();
        this._voices.clear();
        this._samples.clear();
        this._panel.destroy();
        this._keys.clear();
        this._octaves.clear();
        this._panel = this._piano = this._range = this._theme = null;
        this._errorShown = false;
    }
}
