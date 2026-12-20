# Rax on Discord

The local Linux service checks the [public Rax roster](https://aesthetic.computer/rax/people) every 15 seconds while Discord Desktop is running. It follows the configured AC handle across devices. It counts a player body on the stage or map and ignores spectators. A departure clears the activity. A missing roster gets up to 45 seconds of grace between checks. The Join Rax button opens [rax.ac](https://rax.ac/). It never shares coordinates or a private room.

The separate stdio MCP offers two tools. `rax_discord_status` reports the observed play state and configuration. `rax_discord_announce` previews a fixed invitation. Only `{"send":true}` posts, only when play is confirmed, and only to the configured channel. Discord mentions are disabled. Joining Rax does not send a message.

## Install

Run from the repository root with Node 22.13+ and a systemd user session. Replace `yourhandle` with your AC handle, without the @.

```sh
dir="$PWD/toolchain/mcp/rax-discord"
mkdir -p "$HOME/.local/bin"
ln -s "$dir/cli.mjs" "$HOME/.local/bin/rax-discord"
rax-discord install yourhandle
codex mcp add rax-discord -- "$(realpath "$(command -v node)")" "$dir/server.mjs"
rax-discord setup
```

Sign in to Discord Desktop and allow activity sharing. Create an application named Rax in the [Discord developer portal](https://discord.com/developers/applications). Enter the application ID under General Information in the setup prompt. The service starts at this point. To use only Rich Presence, leave the channel blank.

For announcements, open the invitation URL printed by setup. Choose a server you manage. Give the bot View Channel and Send Messages in the target text channel. Enable Developer Mode in Discord under Advanced, then right-click the channel and copy its ID. Enter that ID and the application's **bot token** in the terminal. Setup verifies the bot identity and channel with read-only requests. It never sends a test message.

The application ID and handle live in ~/.config/rax-discord/presence.json. Only the MCP needs the bot token and channel ID, stored in the private vault's git-ignored discord/.env with mode 0600. Use the vault's encryption workflow before moving the entry. Never put tokens in a prompt, Git, or MCP command arguments.

## Check or stop

Restart the Codex session inside Aesel to discover the new tools. Run `rax-discord status` to check configuration and the desktop socket. A null playing value means the roster could not be verified. `rax-discord preview` never sends. To verify Discord acknowledged an activity while playing, run `journalctl --user -u rax-discord -n 10` and check the profile from another account.

Use `rax-discord off` to stop and disable presence, `rax-discord on` to enable it again, and `codex mcp remove rax-discord` to remove the bot tools. Revoke a bot token in the Discord developer portal if retiring the bot.

Run `node --test toolchain/mcp/rax-discord/discord.test.mjs` for offline tests.
