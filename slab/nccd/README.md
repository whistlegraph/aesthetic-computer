# NCCd

A Mac app for the NELA Computer Club. It puts the club's Signal chats and
circles, the wiki and the code in one window. The d is for donut.

Download it: https://aesthetic.computer/nccd/

There is a Linux version too, for Fedora: the same page has its package, and
[linux/README.md](linux/README.md) says how to install and build it.

## What you get

- **The donut.** The home page. Each chat is a token on the donut. A larger
  token has more members, and a token that beats had a message a short time
  ago. The newest message of each chat floats beside it. Select one to go in.
- **Chats and circles.** Read and write in the club's Signal groups. Type `@`
  to mention a member. Right-click a chat to give it a window of its own.
- **Wiki and code.** The club wiki and the club's Forgejo, each in its own tab.
- **Search.** One search over the chats and the wiki, in the bar at the bottom.
- **Notifications.** A new message in a club chat shows as a macOS
  notification, so you do not need Signal Desktop open.
- **Updates.** The app updates itself.

## Get started

1. Download the app. It needs macOS 13 or later.
2. Move it into Applications.
3. Open it. If your Mac has [Homebrew](https://brew.sh), NCCd installs its
   Signal engine (`signal-cli`) itself. If your Mac has no Homebrew, install
   Homebrew first.
4. Select **Link Signal** and scan the code with Signal on your phone
   (Settings, then Linked devices). This opens the chats and circles.
5. Select **Sign into NCC** and sign in with your club account. This opens the
   wiki and the code.

The two logins are separate. You can use one without the other.

### Your Signal on another computer (a gate)

Signal allows only five linked devices. If your Signal is already linked on a
computer that runs a gate ([`gate/`](gate/README.md)), NCCd can use it there
instead of linking this Mac too. A gate is one person's: only the person it
allows can sign in. Add it to `~/.config/ncc-circles/config.json`:

```
"gate": "https://jasellite.aesthetic.computer/nccd",
"gateOwner": "@jeffrey"
```

The Login page then has a small line under the two logins: **@jeffrey only:
Signal and NCC through jasellite, with an aesthetic.computer login**. Your
browser signs in; NCCd keeps the login in your login Keychain. Only the club's
groups come through the gate. If the gate keeps your club login too, the wiki
and the code open signed in, and NCC's login page never shows. To stop, select
the Signal pane (**via jasellite · press to sign out**).

## Is it safe?

- NCCd is a linked device of your Signal account, as Signal Desktop is.
  `signal-cli` does the encryption with Signal's own library, so your messages
  stay encrypted end to end. No Aesthetic Computer server is in the path.
- A linked device receives all the messages of your account. NCCd keeps and
  shows only the club's groups.
- NCCd encrypts the log of the club's chats that it keeps on your Mac. The key
  is in your login Keychain, as Signal Desktop keeps its key. Only your
  account can read the files.
- A disappearing message goes from the log when its time is up. A message that
  its sender deletes for everyone goes too.
- NCCd does not encrypt the pictures and files of the chats on your Mac. They
  are in a folder that only your account can read.
- You type your club password into the club's own login page. NCCd keeps the
  session that the wiki gives you, in your login Keychain.
- The app is signed and notarized by Apple. It has no analytics.
- NCCd is a beta, and it is not affiliated with Signal.

`SECURITY.md` has the detail: the code for each part, what we tested, and
where NCCd is behind Signal Desktop.

To remove it: in Signal on your phone, remove NCCd from Linked devices. Then
delete the app.

## Build it yourself

You need a Mac with the Xcode command line tools.

```
./build.sh --run
```

This builds `build/NCCd.app` and opens it.

## Help make it better

The club's copy of the code is on our Forgejo, in the `nccd/` folder of
jeffrey/aesthetic (the source of aesthetic.nela.computer):
https://git.nela.computer/jeffrey/aesthetic/src/branch/main/nccd

- **Fixes and patches.** We take pull requests there.
- **Ideas and problems.** Open an issue there if you want a change or have a
  suggestion. Feel free.

Two files help you find your way in the code:

- `DEVELOPING.md`: the fast loop, the release, tests and settings.
- `SCHEMA.md`: the map of the code.

We make releases from the Aesthetic Computer monorepo, in `slab/nccd`:
https://github.com/whistlegraph/aesthetic-computer

We carry a change that we take on Forgejo into the monorepo. It is then in the
next release.

Signal is a trademark of Signal Technology Foundation.

## Use NCCd from an MCP client

The hosted copy for members without a Mac (nccd-mcp.nela.computer) is offline for now; [mcp/HOSTED.md](mcp/HOSTED.md) says how to bring it back.

On macOS, run `./build.sh` in this directory and open `build/NCCd.app` to receive Signal messages. Register `node /absolute/path/to/slab/nccd/mcp/server.mjs` as a local stdio server named `nccd-mcp`. Set `NCCD_APP` if you move the rebuilt bundle.

Ask for **new** to get a briefing across your Signal circles and recently updated NCC Forgejo repositories. The default window is 24 hours. The client can request up to 30 days. Each circle includes a count and up to five recent excerpts. The client uses those excerpts to summarize the conversation. Use **transcript** with an exact circle name from **status** for more context. These tools read the messages NCCd has received or imported on this Mac. Copies returned to an MCP client follow that client's history and retention settings.

- **auth signal** opens the linked-device flow in NCCd. Scan the QR with your phone.
- **auth authentik** opens the club sign-in in NCCd. **wiki_search** uses the resulting wiki session.
- **auth forgejo** starts browser authorization when `NCCD_FORGE_CLIENT_ID` is set to a registered public Forgejo OAuth client. Register its redirect URI as `http://127.0.0.1:48639/callback`. The MCP process keeps the resulting access token in memory until expiry or exit. A seat can also supply `NCCD_FORGE_TOKEN` or set `NCCD_FORGE_CREDENTIAL` to a GPG-encrypted JSON file containing `host` and `token` for the NCC forge. Provide credentials through the local environment.
- **forge_repos**, **forge_readme**, **forge_issues** and **forge_set_star** search repositories, read README.md, inspect issues and pull requests, and manage stars on your own account. The wiki and Forgejo authorize access separately.
