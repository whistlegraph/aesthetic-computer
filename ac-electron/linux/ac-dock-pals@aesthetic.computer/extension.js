// Aesthetic Computer Dock Pals: the AC app's icon in the dash, app grid and
// Alt+Tab is drawn live with the pals turning, like the Mac app's Dock tile.
//
// Every shell caller gets an app icon through app.create_icon_texture(size),
// so the extension answers that call for AC alone and hands every other app
// to GNOME's own. Frames advance at 15 fps only while an AC icon is on
// screen, and hold still when "Animations" is off in Accessibility.

import GLib from 'gi://GLib';
import Gio from 'gi://Gio';
import Shell from 'gi://Shell';
import St from 'gi://St';
import { Extension } from 'resource:///org/gnome/shell/extensions/extension.js';
import { FPS, FRAMES, drawIcon, identity, loadSheet, look } from './draw.js';

const AC_APP_IDS = new Set(['aesthetic-computer.desktop']);
const AC_NAME = /^aesthetic[ .-]?computer$/i;
const SHEET = '/opt/aesthetic-computer/resources/pals-spin/sheet-3x.png';

export default class AcDockPals extends Extension {
  enable() {
    this._interface = new Gio.Settings({ schema_id: 'org.gnome.desktop.interface' });
    this._sheet = loadSheet([SHEET, `${this.path}/sheet-3x.png`]);
    this._icons = new Set();
    this._frame = 0;
    this._timer = 0;

    const ext = this;
    this._original = Shell.App.prototype.create_icon_texture;
    Shell.App.prototype.create_icon_texture = function (size) {
      try {
        if (ext._isAc(this)) return ext._makeIcon(size, this);
      } catch (e) {
        logError(e, 'ac-dock-pals'); // a bad frame must never cost the dash
      }
      return ext._original.call(this, size);
    };
    this._settingsId = this._interface.connect('changed', () => {
      for (const icon of this._icons) icon.queue_repaint();
      this._syncTimer();
    });
    this._rebuildIcons();
  }

  disable() {
    Shell.App.prototype.create_icon_texture = this._original;
    this._interface.disconnect(this._settingsId);
    if (this._timer) GLib.source_remove(this._timer);
    this._timer = 0;
    this._icons.clear();
    this._rebuildIcons(); // back to the desktop file's still icon
    this._interface = this._sheet = this._original = null;
  }

  _isAc(app) {
    return AC_APP_IDS.has(app.get_id()) || AC_NAME.test(app.get_name() ?? '');
  }

  // Shell icons redraw themselves when the icon theme changes.
  _rebuildIcons() {
    St.TextureCache.get_default().emit('icon-theme-changed');
  }

  _animating() {
    return !!this._sheet && this._interface.get_boolean('enable-animations');
  }

  // 🪪 The window an icon stands for. The shell gives each AC window an app
  // of its own (its WM_CLASS is no desktop file's), so three windows are three
  // icons: each takes its window's name (draw.js identity). The pinned
  // launcher, and an app holding several windows, stay the plain icon.
  _who(app) {
    try {
      const windows = app.get_windows();
      return windows.length === 1 ? identity(windows[0].get_title()) : null;
    } catch {
      return null;
    }
  }

  _makeIcon(size, app) {
    const icon = new St.DrawingArea({ style: `width: ${size}px; height: ${size}px;` });
    let who = this._who(app);
    // A window's title moves with its piece: the icon follows it.
    const watched = [];
    const watch = () => {
      for (const [window, id] of watched.splice(0)) window.disconnect(id);
      try {
        for (const window of app.get_windows()) {
          watched.push([window, window.connect('notify::title', () => { who = this._who(app); icon.queue_repaint(); })]);
        }
      } catch {}
      who = this._who(app);
      icon.queue_repaint();
    };
    const windowsId = app.connect('windows-changed', watch);
    watch();
    icon.connect('destroy', () => {
      for (const [window, id] of watched.splice(0)) window.disconnect(id);
      app.disconnect(windowsId);
    });
    icon.connect('repaint', (area) => {
      const cr = area.get_context();
      const [w, h] = area.get_surface_size();
      const dark = this._interface.get_string('color-scheme') === 'prefer-dark';
      const accent = this._interface.get_string('accent-color');
      cr.translate((w - Math.min(w, h)) / 2, (h - Math.min(w, h)) / 2);
      drawIcon(cr, Math.min(w, h), look(dark, accent), this._sheet, this._animating() ? this._frame : 0, who);
      cr.$dispose();
    });
    icon.connect('notify::mapped', () => this._syncTimer());
    icon.connect('destroy', () => {
      this._icons.delete(icon);
      this._syncTimer();
    });
    this._icons.add(icon);
    return icon;
  }

  // One clock for every AC icon, running only while one is showing.
  _syncTimer() {
    const showing = [...this._icons].some((icon) => icon.mapped);
    if (showing && this._animating() && !this._timer) {
      this._timer = GLib.timeout_add(GLib.PRIORITY_DEFAULT, Math.round(1000 / FPS), () => {
        this._frame = (this._frame + 1) % FRAMES;
        for (const icon of this._icons) if (icon.mapped) icon.queue_repaint();
        return GLib.SOURCE_CONTINUE;
      });
    } else if ((!showing || !this._animating()) && this._timer) {
      GLib.source_remove(this._timer);
      this._timer = 0;
    }
  }
}
