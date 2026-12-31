# NCCd

A Mac app for the NELA Computer Club. It puts the club's Signal chats and
circles, the wiki and the code in one window. The d is for donut.

[Download NCCd](https://aesthetic.computer/nccd/). Choose the 0.5.0 Mac preview for Ask and the bundled MCP server.

There is a Linux version too, for Fedora: the same page has its package, and
[linux/README.md](linux/README.md) says how to install and build it.

## What you get

- **The donut.** The home page. Each chat is a token on the donut. A larger
  token has more members, and a token that beats had a message a short time
  ago. The newest message of each chat floats beside it. Select one to go in.
- **Chats and circles.** Read and write in the club's Signal groups. Type `@`
  to mention a member. Right-click a chat to give it a window of its own.
- **Wiki and code.** The club wiki and the club's Forgejo, each in its own tab.
- **Search / Ask.** Search the chats and wiki as you type. Switch to Ask to
  check Signal or review a question for Aesel. Each mode keeps its own draft.
- **[nccd-mcp](https://aesthetic.computer/nccd-mcp/).** The Mac app
  includes a local server. Link Aesel Pro or copy its configuration for
  another MCP client.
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

### Ask Aesel on Mac

Choose **Ask** in the bottom bar (⇧⌘A). **Is Signal working?** checks this
Mac for free. **What did I miss?** looks back 24 hours. **What’s the club
working on?** looks at a week of chats, the open wiki page and recent
repositories if Code is signed in. These are samples of what this Mac can
read. Missing or old history can leave gaps.

For a hosted answer, choose **Connect Aesel** to use the current AC desktop
login, or sign in through your browser. The meter shows free braincells,
their daily reset and any purchased balance. Aesel uses free braincells
first. Once they run out, requests can spend purchased braincells.

1. Pick **Question only** or a source, type a question and press Return.
2. Read the preview. Remove anything you don't have permission to share.
   Return again jumps to the controls at the end.
3. **Send to Aesel** shares the question and reviewed context with Aesel
   and its model provider, outside Signal. When the free allowance is
   already spent, the button says **Use purchased braincells**.
4. Follow numbered references to check the answer. **Clear** discards the
   question and answer on this Mac. **Search** (⌘F) returns to live search.

### Older messages

New messages arrive as soon as Signal is linked. For older messages,
right-click a chat and choose **Import History from Signal Desktop…**.
This reads up to 400 messages for that chat. It needs Signal Desktop linked
on this Mac, Node.js and SQLCipher. Imported attachments are stored unencrypted.

If macOS asks whether “security” can use “Signal Safe Storage”, **Deny** skips
the import. **Allow** grants access for this request. Avoid **Always Allow**.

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

- When this Mac is a linked device, Signal delivery uses Signal's own
  end-to-end encryption. Sending excerpts to Aesel is a separate action.
  Clearing an answer or deleting a message cannot recall copies already sent.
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
- The published Mac release is Developer ID signed and notarized. NCCd
  keeps no Ask transcript on disk. Aesel tracks usage to settle braincells.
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

Move the Mac app to Applications before linking it. Install Node.js 18 or
later. Open **NCCd → nccd-mcp…** to check the local server.

- **Link Aesel Pro** creates `~/.config/aesel/nccd/.mcp.json`. Start a
  new Pro session. Older versions can load this as a project with
  `cd ~/.config/aesel/nccd && aesel --pro`. Existing registrations take
  precedence in other projects. **Unlink Aesel** removes only this app’s
  unchanged link. Restart the client to disconnect.
- **Copy MCP Config** gives you a local stdio entry for other clients.
  Merge it into your existing settings. The command for a standard install
  is `/Applications/NCCd.app/Contents/MacOS/NCCd` with argument `--mcp`.
  Remove copied entries in each client separately.
- **Ask in NCCd** uses the bundled server for Signal status and recent chat
  samples, without requiring a client registration. It uses the open chats
  directly if the server is unavailable. External clients can request more
  data and can change stars on Forgejo. Check their sharing settings.

To check the server in a terminal, run
`/Applications/NCCd.app/Contents/MacOS/NCCd --check-mcp`. The same command
accepts `--install-mcp`, `--mcp-config` and `--uninstall-mcp`. Developers
can still register `node /absolute/path/to/mcp/server.mjs` from this
directory. That server follows `NCCD_APP`, the Aesel link or the local
`build/NCCd.app`, in that order.

The [hosted server](mcp/HOSTED.md) is offline.

Ask for **new** to get a briefing across your Signal circles and recently updated NCC Forgejo repositories. The default window is 24 hours. The client can request up to 30 days. Each circle includes a count and up to five recent excerpts. The client uses those excerpts to summarize the conversation. Use **transcript** with an exact circle name from **status** for more context. These tools read the messages NCCd has received or imported on this Mac. Copies returned to an MCP client follow that client's history and retention settings.

- **auth signal** opens the linked-device flow in NCCd. Scan the QR with your phone.
- **auth authentik** opens the club sign-in in NCCd. **wiki_search** uses the resulting wiki session.
- **auth forgejo** starts browser authorization when `NCCD_FORGE_CLIENT_ID` is set to a registered public Forgejo OAuth client. Register its redirect URI as `http://127.0.0.1:48639/callback`. The MCP process keeps the resulting access token in memory until expiry or exit. A seat can also supply `NCCD_FORGE_TOKEN` or set `NCCD_FORGE_CREDENTIAL` to a GPG-encrypted JSON file containing `host` and `token` for the NCC forge. Provide credentials through the local environment.
- **forge_repos**, **forge_readme**, **forge_issues** and **forge_set_star** search repositories, read README.md, inspect issues and pull requests, and manage stars on your own account. The wiki and Forgejo authorize access separately.
