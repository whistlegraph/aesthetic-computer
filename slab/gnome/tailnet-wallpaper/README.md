# Tailnet wallpaper for GNOME

Run `./install.sh` as the desktop user. Requires Tailscale, Python 3 with Pillow, PyGObject, Pycairo and PangoCairo and a systemd user session.

The upper-left corner shows the local host and online peer count, the tailnet name and the active Wi-Fi SSID or wired connection name. Every peer appears below in compact columns, online first. A solid dot means online and a hollow dot means offline. Shared peers without a published name use their Tailscale address. A user timer checks every 30 seconds and redraws only when the readout changes. NetworkManager supplies the local network name.

Every line uses the native size selected in **Slab → Terminal font**. When the default terminal profile uses the system font, it follows GNOME’s monospace setting.

Selecting a different background in GNOME takes precedence. To stop the timer and restore the backgrounds saved at installation:

```sh
systemctl --user disable --now slab-tailnet.timer
~/.local/share/slab-tailnet/wallpaper.py --restore
```
