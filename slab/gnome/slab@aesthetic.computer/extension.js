import GLib from 'gi://GLib';
import {Extension} from 'resource:///org/gnome/shell/extensions/extension.js';

// GNOME Shell on Wayland keeps every module it has imported until logout.
// install.sh puts each build of Slab in its own directory under build/ and
// names it in `current`, so turning the extension off and on loads new code.
// Only a change to this file needs a new login.
export default class SlabLoader extends Extension {
    enable() {
        this._enabled = true;
        const build = new TextDecoder().decode(GLib.file_get_contents(this.path + '/current')[1]).trim();
        import('./build/' + build + '/slab.js').then(({Slab}) => {
            if (!this._enabled)
                return;
            this._slab = new Slab(this);
            this._slab.enable();
        }).catch(error => console.error(error));
    }

    disable() {
        this._enabled = false;
        this._slab?.disable();
        this._slab = null;
    }
}
