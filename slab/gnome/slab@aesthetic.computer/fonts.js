import Gio from 'gi://Gio';

const list = 'org.gnome.Terminal.ProfilesList';
const profile = 'org.gnome.Terminal.Legacy.Profile';

const installed = () => !!Gio.SettingsSchemaSource.get_default().lookup(list, true);
const open = id => new Gio.Settings({schema_id: profile, path: '/org/gnome/terminal/legacy/profiles:/:' + id + '/'});

// The font of the default GNOME Terminal profile, or null without GNOME Terminal.
export function terminalFont() {
    if (!installed())
        return null;
    const settings = open(new Gio.Settings({schema_id: list}).get_string('default'));
    return settings.get_boolean('use-system-font') ? '' : settings.get_string('font');
}

// GNOME Terminal redraws every open window as soon as a profile's font changes.
export function setTerminalFont(font) {
    for (const id of new Gio.Settings({schema_id: list}).get_strv('list')) {
        const settings = open(id);
        settings.set_boolean('use-system-font', false);
        settings.set_string('font', font);
    }
}
