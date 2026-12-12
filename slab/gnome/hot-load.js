// Loads the installed Slab into a running GNOME Shell without a new login.
// The shell never re-reads a module it has imported, and only looks for new
// extensions at login. This gives it Slab through a fresh path, so it reads
// today's files. In Looking Glass (Alt+F2, lg) enter the line install.sh prints.
import Gio from 'gi://Gio';
import GLib from 'gi://GLib';
import * as Main from 'resource:///org/gnome/shell/ui/main.js';
import {ExtensionType} from 'resource:///org/gnome/shell/misc/extensionUtils.js';

const uuid = 'slab@aesthetic.computer';
const manager = Main.extensionManager;
const installed = GLib.build_filenamev([GLib.get_user_data_dir(), 'gnome-shell', 'extensions', uuid]);
// The link lives in the runtime directory, so it is gone after logout, when
// the shell finds Slab in its usual place again.
const fresh = GLib.build_filenamev([GLib.get_user_runtime_dir(), 'slab-hot-' + GLib.get_monotonic_time()]);
GLib.mkdir_with_parents(fresh, 0o700);
const link = Gio.File.new_for_path(GLib.build_filenamev([fresh, uuid]));
link.make_symbolic_link(installed, null);

const old = manager.lookup(uuid);
if (old)
    await manager.unloadExtension(old);
await manager.loadExtension(manager.createExtensionObject(uuid, link, ExtensionType.PER_USER));
