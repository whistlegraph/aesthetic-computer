# The gate

NCCd on a computer with no Signal link of its own can use the Signal device on
another computer: the gate. The gate runs signal-cli there as a daemon and lets
the person's NCCd windows read and write the club's groups through it, over
HTTPS, after an aesthetic.computer login. One linked device serves every
computer the person uses.

Only the club's groups pass. Nothing else of the account leaves the gate's
computer: no 1:1 chats, no other groups, not the names of other groups. Sending
goes only to a club group, and only words and mentions.

Messages are end-to-end encrypted as far as the gate. The gate decrypts them, as
any linked device does, and passes the club's on to a signed-in window over
HTTPS. Whoever holds the login can read the club's groups, so the login is the
lock.

## What runs where

| part | where |
| --- | --- |
| `gate.mjs` | the gate's computer, as a systemd user service (`nccd-gate.service`) |
| signal-cli | started by the gate: `daemon --socket … --dbus` |
| Caddy | `handle_path /nccd/* { reverse_proxy 127.0.0.1:7841 }` |
| NCCd | anywhere: Login → **Sign in with aesthetic.computer** |

## Set up

On the gate's computer, with a linked signal-cli account:

```
mkdir -p ~/.local/lib/nccd-gate ~/.config/nccd-gate
cp gate.mjs ~/.local/lib/nccd-gate/
cp nccd-gate.service ~/.config/systemd/user/
# ~/.config/nccd-gate/config.json (chmod 600):
#   {"account": "+1…", "allow": ["auth0|<your aesthetic.computer sub>"]}
systemctl --user daemon-reload && systemctl --user enable --now nccd-gate
```

Optional keys: `match` (the club's group-name patterns, NCCd's defaults),
`groups` (more group ids), `port` (7841), `keepDays` (14), `dbus` (true).

In NCCd's config (`~/.config/ncc-circles/config.json`), `"gate":
"https://<host>/nccd"` shows the button on the login page.

Other programs on the gate's computer use the account through the daemon:
`signal-cli --dbus -a +1… send …`. A plain call waits on signal-cli's lock.

## What it keeps

The club's messages of the last 14 days, in `~/.local/share/nccd-gate/`,
each line sealed with AES-256-GCM (the key is a 0600 file beside it). A message
that disappears, or is deleted for everyone, goes from the buffer. A window
that opens gets what it missed from there.

## Test

```
node --test gate.test.mjs
```
