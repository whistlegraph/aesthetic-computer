# NCCd for Linux

NCCd shows the NELA Computer Club's Signal chats and circles, the club wiki
and the club's code in one window. This is the Linux app: GTK 4 and
libadwaita, on the same Signal engine as the Mac app (`../engine`, on
libsignal). The d is for donut.

## Install (Fedora)

```
sudo dnf install https://assets.aesthetic.computer/nccd/linux/nccd-0.2.0-1.fc45.x86_64.rpm
```

The newest version is always named in
<https://assets.aesthetic.computer/nccd/linux/latest.json>. The package is
built on Fedora 45 for x86_64.

Open NCCd from the app grid. It has two logins. Neither one needs the other:

- **Signal** opens the chats and the circles. Press it and scan the code with
  Signal on your phone (Settings → Linked devices). The computer becomes one
  of your linked devices, as Signal Desktop does.
- **NCC** opens the wiki and the code. The club's login page opens in the Wiki
  tab, and the Code tab uses the same sign-in.

### Your Signal on another computer (a gate)

If your Signal is already linked on a computer that runs the gate
([`../gate`](../gate/README.md)), NCCd can use it there instead of linking this
computer too. Add the gate to `~/.config/ncc-circles/config.json`:

```
"gate": "https://jasellite.aesthetic.computer/nccd",
"gateOwner": "@jeffrey"
```

The login page then has one more, small line under the two logins:
**@jeffrey only: Signal and NCC through jasellite, with an aesthetic.computer
login**. A gate is one person's, and only the person it allows can sign in;
`gateOwner` says whose it is. Your browser signs in, NCCd keeps the login in
the keyring, and the chats come from the gate. Only the club's groups pass
through it.

If the gate keeps your club login too, it signs you in to the club's Authentik
and hands this window the sessions of the wiki, Authentik and the code, so
NCC's login page never shows here. The menu's **Unlink Signal…** signs this
computer out of the gate and takes those sessions out of its web storage; the
gate stays linked.

When a new version is out, the rail says "Update to …". Press it: NCCd
downloads the package, checks its size and sha256 against the manifest, and
asks for your password to install it.

## What it keeps, and where

| what | where |
| --- | --- |
| settings, the club's group ids | `~/.config/ncc-circles/config.json` (the same file as the Mac app's) |
| the chat log, one sealed file a circle | `~/.local/share/ncc-circles/log/` |
| Signal's keys (SQLCipher store), pictures and files | `~/.local/share/ncc-circles/engine/` |
| the wiki's and the code's sign-in | `~/.local/share/ncc-circles/web/` |
| which gate, when Signal is a gate's | `~/.local/share/ncc-circles/gate.json` |
| the two keys, and a gate's login | the keyring (Secret Service: GNOME Keyring or oo7) |

Every folder is readable only by your account. Each line of the chat log is
sealed with AES-256-GCM, with a key from the keyring, in the Mac app's
format. The engine keeps keys and groups and no messages. It passes on only
the club's groups, and sends only to them.

To remove NCCd: unlink it (menu → Unlink Signal…, or in Signal on your
phone), then `sudo dnf remove nccd` and delete the folders above.

## Build

You need Rust, `protoc`, `cmake`, `clang` and the GTK, libadwaita and
WebKitGTK headers:

```
sudo dnf install rust cargo clang cmake protobuf-compiler openssl-devel perl \
  gtk4-devel libadwaita-devel webkitgtk6.0-devel rpm-build desktop-file-utils libappstream-glib
cargo build --release          # target/release/nccd
cargo test --release
```

The first build takes a few minutes and about 6 GB of memory (libsignal).

## Test without Signal or a screen

| setting | what it does |
| --- | --- |
| `NCC_DEMO=1` | made-up circles and messages; no keyring, no Signal, no files |
| `NCC_PLACE=chat:1` | with the demo, open a place: `home`, `chat:N`, `wiki`, `code`, `login`, `link`, `search:words` |
| `NCC_SNAPSHOT=x.png` | draw the window into a picture after `NCC_SNAPSHOT_DELAY` seconds (4), then quit |
| `NCC_CIRCLES_HOME`, `NCC_CIRCLES_CONFIG` | other folders for the data and the config |
| `NCC_LOG_KEY`, `NCC_ENGINE_KEY` | the two keys (64 hex), so the keyring is not asked |
| `NCC_LINK=1` | not linked: ask Signal for a link code at launch (nothing links until it is scanned) |
| `NCC_GATE_TOKEN=…` | with a `gate.json` in the data folder: an aesthetic.computer access token for the gate, used and never kept |

With no screen, run it in Xvfb:

```
NCC_DEMO=1 NCC_PLACE=chat:1 NCC_SNAPSHOT=/tmp/chat.png GSK_RENDERER=cairo \
  xvfb-run -a dbus-run-session -- env GDK_BACKEND=x11 target/release/nccd
```

Never send a message to test. The demo's composer sends nothing.

## Release

```
# on Fedora: raise `version` in Cargo.toml, add a <release> to data/*.metainfo.xml
./package.sh              # tests, builds, packs dist/nccd-<v>-1.fc45.x86_64.rpm + dist/latest.json
# where the AC Spaces keys are (copy dist/ there first)
./release.sh dist         # the RPM, then the manifest; --dry-run shows what would go up
```

The Linux manifest is `nccd/linux/latest.json`. The Mac app's
`nccd/latest.json` is apart from it, and a Mac release does not touch it.

## The map

| file | what it is |
| --- | --- |
| `src/main.rs` | the entry point and the test aids |
| `src/app.rs` | the controller: circles, the two logins, the Signal engine, sending (App.swift) |
| `src/ui.rs` | the window: rail, donut, ledger, composer, search, logins; `refresh()` decides the sheet |
| `src/engine.rs` | the engine's C interface, as JSON lines on GTK's main loop; or a gate's, over HTTPS, as the same lines |
| `src/aclogin.rs` | the aesthetic.computer login for a gate (the browser, PKCE, the refresh token in the keyring) |
| `src/store.rs` | the message log and the people (Store.swift) |
| `src/vault.rs` | the keyring, and the seal on each line of the log |
| `src/theme.rs` | the colours and the stylesheet (Theme in UI.swift) |
| `src/draw.rs` | the donut, the wordmark, the QR code |
| `src/updater.rs` | the Linux manifest, the download check, `pkexec dnf install` |
| `src/demo.rs` | `NCC_DEMO` |

Not here yet, which the Mac app has: the 3D donut (this one is flat), the
wiki drawn natively (the Wiki tab is the wiki's own page), tabs on top,
circles in windows of their own, the KPBJ radio, history import from Signal
Desktop, and the menu bar item.
