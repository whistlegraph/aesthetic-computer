## YouTube, Twitch, TikTok and Instagram

Run `./rax-tv` here, or put a symlink to it on PATH. Use `--rent-gpu`
to show the real game. `--station` shows a simplified drawing of the bowl from
the existing DigitalOcean server, not the Rax client. That mode rents
nothing.

### The Roblox raX room

`roblox-camera.mjs` films the Roblox room through Roblox Web Play in headless
Chrome. It makes the same 720 × 1280 H.264 and stereo AAC in FLV as the Rax
camera. It publishes nothing yet: no relay, no key and no `/live` word.

| Command | Result |
| --- | --- |
| `rax-tv roblox-signin` | Open a Chrome window to sign in the camera's Roblox account. Web Play refuses a signed-out browser. |
| `rax-tv roblox-login` | Sign in with no window, from `ROBLOX_CAMERA_USERNAME` and `ROBLOX_CAMERA_PASSWORD` in the vault's `roblox/camera.env`. Run it on the machine that films: Roblox ends a session that moves to another address. |
| `rax-tv roblox-check [shot.png]` | Print one JSON line: signed in, the account's name and the WebGPU adapter. Exit 1 if either is missing. |
| `rax-tv roblox-preview /abs/out.flv [shot.png]` | Record ten seconds in private. Set `RAX_TV_ROBLOX_SECONDS` for 3 to 120. |

The profile is `~/.local/share/rax-roblox-camera`, or `RAX_TV_ROBLOX_PROFILE`.
The place is raX's, from `roblox/titles/rax/title.json`, or `RAX_TV_ROBLOX_PLACE`.
The camera's account is AestheticDotComputer. A room rated 16+ stays locked
until that account passes Roblox's age check.
Roblox supports Web Play in Chrome on macOS, Windows and Android only. A Linux
GPU is untested here.

### Timed GPU shows from Jasellite

Run `./install-server` from this directory once per release. It installs
private code on the relay and this computer. It opens no public port,
starts no stream and copies no account grants. On an installed seat
`studio-check --gpu` and timed `studio --publish 45m --rent-gpu` use
the same server path as these commands.

| Command | Result |
| --- | --- |
| `rax-tv server check --gpu` | Check the GPU plan, channel ownership and saved inputs without paying or going live. |
| `rax-tv server rehearse` | Verify both frame sizes and stereo timing in private on the VPS. |
| `rax-tv server --publish 45m --rent-gpu` | Rent once and go live on YouTube, Twitch and TikTok. Choose 3–120 minutes including setup. |
| `rax-tv server status` | Show packet flow, public confirmations, viewers, cutoff and any pending recovery. |
| `rax-tv server stop` | End the matching session and release its rental. Repeat after a lost connection. |

Append `--instagram` to both the check and publish commands for a fourth
output. The relay verifies the Instagram Live API Page grant before
ordering. `rax-tv server instagram-check` checks only that grant. A token
for publishing Reels cannot start an Instagram Live.

`rax-control` is the one switch for all four channels. `install-server`
puts it on PATH on this computer and on the relay, where it forwards one
JSON request back to this seat. Every answer is one JSON object.

| Command | Result |
| --- | --- |
| `rax-control live check` | Preflight TikTok, Twitch, YouTube and Instagram. Rents and publishes nothing. |
| `rax-control live on 45m --rent-gpu` | Rent once and go live on all four. `--title TITLE` names this show. |
| `rax-control live on 45m --rent-gpu --no-instagram` | The same show on TikTok, Twitch and YouTube only. The flag works with `live check` too. |
| `rax-control live status` | The operator status, plus Twitch as Helix confirms it, Instagram's live state, and the GPU camera's frame rate and audio. A reading that fails shows as `null`, never as offline. |
| `rax-control live off` | End the show and release the rental. Repeat after a lost connection. |

`rax-control live on 30m --rent-gpu --tiktok-only` is a TikTok show alone. It
uses the timed camera of `rax-tv remote`, so `live status` and `live off` also
read and end that show.

`install-server` also links the relay to the Rax station with the user service
`rax-live-switch` (`live-switch.mjs`). In the game, @jeffrey types
`/live tiktok 30`, `/live studio 45`, `/live all 45`, `/live` or `/live off`.
The relay turns each line into one `rax-control api` request. The service
holds no account and orders nothing until a line arrives.
`/live connect instagram` sends a Facebook Login code. `studio-instagram-connect.mjs`
trades it for Whistlegraph's Page token with the app secret in
`~/.cache/rax-ig-app-secret` (mode 600) and writes the two Live API lines of
`whistlegraph/instagram.env` in the relay's vault. Stop it with
`systemctl --user disable --now rax-live-switch` on the relay. Read its
requests with `journalctl --user -u rax-live-switch`.

A timed show's YouTube event has automatic stop enabled, so it ends when
the relay stops sending if the API cannot close it. YouTube chat is read
at most every 12 seconds, and chat and audience reads stop for the rest
of the show once the daily API quota is used up.

If the YouTube quota is used up when a show ends, `rax-tv server stop`
still deletes the rental, ends the other channels and closes the relay.
It then keeps the YouTube event alone in `youtube-pending.json`, and
status shows `youtubePending`. Any other failure keeps the whole show
for the next `rax-tv server stop`. While an event is parked no show with
YouTube starts. The TikTok camera of `rax-tv remote` can. Run
`rax-tv studio-stop --youtube` after the quota resets at midnight Pacific
time.

Jasellite runs the show, gates publication, routes both cameras and reads
chat. Keep this computer online. Its private user service retains the
billing account, the YouTube refresh token and the signed-in LIVE Center
profile. One SSH session authorizes a single timed rental and one new
YouTube event. The event uses a one-show stream key. No existing YouTube
stream or scheduled event is rebound. Closing the terminal is safe.
After a disconnect, check `server status` and repeat `server stop` if
cleanup is pending. An unfinished show blocks another rental on this seat.

Twitch goes live on RTMPS ingest. Its optional Helix grant belongs in
`whistlegraph/twitch.env` in the relay vault. Set
`WHISTLEGRAPH_TWITCH_CLIENT_ID` and `WHISTLEGRAPH_TWITCH_USER_TOKEN`.
The server verifies the token's login, client ID and broadcaster ID against
the saved destination. With `channel:manage:broadcast` or
`user:edit:broadcast` it sets and verifies the title, tags and Art category.
With `channel:read:stream_key` it also compares the key. Without a grant
the saved key and public viewer check still work. A configured but invalid
grant fails the check before a rental.

The desktop Producer, `until-cut` and `RAX_TV_SKIP=youtube` options stay on
the existing local operator. Use `studio-status` and `studio-stop` for
those shows. These commands also recognize an active server job.

### TikTok and local operator

TikTok holds a saved input at a ready preview, and it keeps a room open
for minutes after the feed stops. Every saved-input mode therefore presses
Go LIVE and End in LIVE Center from a headless browser. No window opens.
That browser uses the profile at `~/.local/share/rax-tiktok-center`. Run
`rax-tv tiktok-check` to see if it is signed in. If it is not, run
`rax-tv tiktok-signin`, sign in as @whistlegraph in the window, then quit
that Chrome. TikTok refuses a sign-in from a headless browser. If TikTok
stays at its preview, YouTube and Twitch still go live, and TikTok joins
when Go LIVE is pressed. The operator machine holds the YouTube grant and supervises startup
and cleanup. You can close the terminal. Keep that machine online.

| Command | Effect |
| --- | --- |
| `rax-tv studio-plan` | Print the public titles, description, tags and categories. |
| `rax-tv studio-rehearse` | Render six seconds of the live Rax world into three temporary files on the VPS and verify the picture, sound and packet timing. No keys or public output. |
| `rax-tv studio-key twitch` | Save the Whistlegraph Twitch key once on Jasellite from a hidden terminal prompt. Refuses to overwrite an existing key. |
| `rax-tv studio-check --station` | Check YouTube ownership, the reusable input, the relay, all saved destinations and the TikTok room without publishing. |
| `rax-tv studio --publish 45m --station` | **Go public** with the simplified station drawing, not the game. Uses both VPS cameras and all three saved inputs. Choose 3–120 minutes including setup. |
| `rax-tv studio-status` | Check each destination, current viewers, resolution, packet flow and cutoff. A null viewer count means the platform has no fresh reading. |
| `rax-tv studio-stop` | Stop the camera and end the show. Repeat after an interrupted cleanup. Saved keys remain on the relay. |
| `rax-tv studio-stop --youtube` | End a YouTube event that an earlier show left open. A show on air stays on air. |

Jasellite renders two camera angles from each Rax snapshot at 30 fps.
Both follow @jeffrey and show the bowl when the player is away.

| Destination | Shot | Render | Broadcast |
| --- | --- | --- | --- |
| TikTok | Face close-up and shoulder passes | 360 × 640 | 720 × 1280 |
| Twitch and YouTube | Full body and nearby skaters | 640 × 360 | 1280 × 720 |

The relay shares one widescreen encode between Twitch and YouTube.
All three receive the same stereo AAC bell soundtrack. The native cameras
exclude game audio, player voices, chat readers and desktop capture.
The VPS enforces a separate runtime limit if the operator loses its connection.
Check `studio-status` and run `studio-stop` after reconnecting.

If only YouTube refuses to end, for example because its API quota for the
day is used up, `studio-stop` still closes the camera, TikTok and the relay.
It keeps the YouTube event alone in `youtube-pending.json`, and
`studio-status` shows it as `youtubePending`. A show without YouTube can
start in the meantime. A show with YouTube waits. Run
`rax-tv studio-stop --youtube` when YouTube answers again. The quota resets
at midnight Pacific time. You can also end the stream in YouTube Studio.

Saved modes require all three inputs before scheduling a public YouTube
event. They keep the existing Twitch and TikTok metadata. YouTube gets
the configured title. TikTok may require a fresh key or a manual confirmation.
The operator waits for a public TikTok room before taking YouTube live and
opening Twitch. If startup fails, it stops the camera and tries to retire
its own unused YouTube event. Twitch packet flow alone cannot confirm
public playback. Check the players after launch and after disconnect.

### Full game camera

| Command | Effect |
| --- | --- |
| `rax-tv studio-check --gpu` | Check the remote GPU plan and saved inputs without renting. |
| `rax-tv studio --publish 45m --rent-gpu` | Rent a DigitalOcean GPU for a public show. The full client runs in remote headless Chromium. TikTok gets the 720×1280 view. YouTube and Twitch get a 1280×720 view of the same game. |
| `RAX_TV_GPU=l40s rax-tv studio --publish 45m --rent-gpu` | The same show on an L40S at up to $1.57/hour, for when DigitalOcean has no RTX 4000 to rent. `RAX_TV_GPU=rtx6000` is an RTX 6000 Ada at the same limit, for when it has no L40S either. Set it on `studio-check --gpu` too. `studio-stop` needs no setting. |
| `RAX_TV_SKIP=youtube rax-tv studio --publish 45m --rent-gpu` | The same show on Twitch and TikTok only. It makes no YouTube request, so it starts when the YouTube API quota is used up or an earlier YouTube event is still open. It works with `--saved-inputs` and `--station` too, and not with the signed-in dashboards. Set it on `studio-check --gpu` too. `studio-stop` needs no setting. |
| `rax-tv studio --publish until-cut --rent-gpu` | **Go public and rent until stopped.** No scheduled cutoff. Keep the operator online and use `rax-tv studio-stop` to end the show and release the GPU. Check `rax-tv remote-status` for cleanup. |
| `RAX_TV_WIDE=1 rax-tv preview /tmp/rax.mkv` | Record five seconds of both views privately on this machine. The file holds two pictures and one stereo track. |
| `rax-tv studio --publish 45m --saved-inputs` | Run the full local client using the saved inputs, with both views as above. Skip dashboard setup and player windows. LIVE Center still confirms and ends TikTok. |
| `rax-tv studio-check` | Check YouTube, the relay and TikTok before a local desktop show. |
| `rax-tv studio --publish 45m` | Run a public show on the local GPU using the signed-in creator dashboards. |
| `rax-tv studio-wall` | Open three signed-in Chrome players. Use the current or last YouTube video, or pass an eleven-character video ID. |

The full client runs one 720 × 1280, 30 fps camera and stereo encoder on
the selected NVIDIA GPU. Jasellite relays the same packets to all three
platforms. Only `--rent-gpu` places an order for a Studio show.
The shot shows the featured player's handle when visible. The mix includes
game sound, player speech and the bowl's radio: the tower speaker on
whichever of its three stations it is tuned to, and any wrist that plays
RAX RADIO out loud. KPBJ and r8Dio are other broadcasters' programmes, so a
platform can mute or flag a show that carries them. The mix excludes desktop
audio, microphones and the combined viewer chat.

For the local dashboard mode, use a Linux Wayland desktop with systemd, NVENC, FFmpeg, Node 24, SSH,
Google Chrome, Python with AT-SPI and Pillow, wl-clipboard and ydotoold.
Sign into Whistlegraph in Chrome. Keep the desktop unlocked and leave the
creator tabs in front while setup runs. The operator uses and clears the
clipboard for the two temporary keys. Check the selected Twitch and TikTok
accounts before starting. YouTube uses the private OAuth files in
`RAX_TV_YOUTUBE_DIR` and a dedicated reusable Rax input on Jasellite.
The relay needs its private eye key, Python environment, Node, npm and Chrome.
If setup stops after a channel opens, check `studio-status` and all three
dashboards. Review any warning from `studio-stop` before retrying.

Edit `studio-info.json` or point `RAX_TV_INFO` at an absolute JSON path.
The default title is **raX**. YouTube gets the description and hashtags,
Twitch gets Art and tags, and TikTok gets the title under Gaming | Others.
Profile pictures stay unchanged by default. Use `rax-tv studio-picture
--check /path/photo.png` for a local check. A square PNG or JPEG must be
98–4096 pixels and at most 4 MiB. To change an account, run
`rax-tv studio-picture --set twitch /path/photo.png` with `youtube`,
`twitch`, `tiktok` or `all`. Adding `--set-channel-picture /path/photo.png`
to the publish command updates all three. Changes persist across shows.
If one submission fails, check earlier submissions in their dashboards.

### Instagram Live

Instagram is optional on timed GPU shows. Choose one mode for Whistlegraph.

| Mode | Check without renting or publishing | Public show with a paid GPU |
| --- | --- | --- |
| Live API | `rax-tv studio-check --gpu --instagram` | `rax-tv studio --publish 45m --rent-gpu --instagram` |
| Live Producer | `rax-tv studio-check --gpu --instagram-producer` | `rax-tv studio --publish 45m --rent-gpu --instagram-producer` |

`rax-tv instagram-check` checks just the [Live API](https://developers.facebook.com/documentation/instagram-platform/live-api/get-started/).
It runs without a browser. In the private vault's `whistlegraph/instagram.env`,
set `WHISTLEGRAPH_IG_LIVE_PAGE_TOKEN` to a linked Page token with
`instagram_basic` and `instagram_content_publish`. For a Facebook User
token, also set `WHISTLEGRAPH_IG_LIVE_USER_ID` to the linked
`instagram_business_account.id`. A regular Instagram Login token cannot
start a Live API broadcast.

`rax-tv instagram-check --producer` checks the Instagram Login grant, saved
stream preset and desktop tools. Publishing opens signed-in Chrome on a
spare workspace and operates Live Producer automatically. Use Chrome on
X11 under Wayland with Python AT-SPI, `wmctrl`, `xprop`, `gdbus` and
`wl-clipboard`. Keep a plain text clipboard available for the title.
The operator checks the profile, public audience and preset before sending
the camera. It restores the clipboard if the title is still there.

The relay sends the same portrait H.264 and stereo AAC packets directly
to TikTok and Instagram. The Instagram badge appears after live confirmation.
Live Producer reads the number next to the viewer icon in the verified
broadcast dialog. When the number is missing the badge reads **LIVE**.
For an Instagram broadcast joined separately, the signed station accepts
`source: "instagram"` on a second connection. It supplies only that count
and disconnects with the primary station.
`studio-status` shows the phase and packet flow. `studio-stop` ends all
outputs. If Instagram drops out, the other channels continue.

Rax reads [public live comments](https://developers.facebook.com/documentation/instagram-platform/live-api/engagement-and-moderation/)
into the signed room. An empty API response can also mean missing access.
Live Producer can then read visible comment rows from its own live dialog.
The reader skips history, filters duplicates and sends guest labels only.
Check the `instagram` comments and delivered counts in the operator's
`Readers` log after a new comment. There is no transcript or reply to Instagram.

### Chrome players

Keep `wall/` in a stable directory. On `chrome://extensions`, enable
Developer mode and choose **Load unpacked** for that directory. Click
**raX Live** on a YouTube watch page to use that video, or run
`rax-tv studio-wall`. The extension fits three windows across the upper
display. Select a speaker to listen. Each window starts muted to avoid
echo. **Reply** opens that site's own chat with the browser's current
login. **Page** returns to the site's controls. The extension never sends
a message. Set `RAX_TV_WALL=0` to skip opening the players at startup.

The gold eye shows each confirmed destination. The signed-out title and
the periodic “come and play” sign show @whistlegraph once alongside the
live TikTok, Twitch, YouTube and Instagram destinations. Both hide the live listing
when the camera stops reporting. The signed-in Origin host
also sees per-platform viewer counts in the upper
right. **LIVE** means the current count is unavailable. A zero is the value
reported by the platform. The studio badges have no auto-start or stop controls.
A signed-out TV shows the same counts and the combined chat, as text only, on
its title and in attract mode (the TV wall in `rax/README.md`). The counts
reach Rax on the signed station connection (`studio-audience.mjs`), with no
change to the relay. The Twitch count needs `playwright-core` and Google
Chrome on the relay host. If the relay cannot read it, the service log says
`Twitch audience unavailable` once for the show.

For an open-ended rental the Linux operator reads YouTube's public Live
chat in Chrome on a private display. Install Google Chrome and `xvfb-run`
on that machine. The window skips chat history and loads no video. This
keeps API quota available for broadcast status and the manual stop.

Seated Origin players receive filtered comments and local
viewer voices. TikTok arrival notices stay silent. Use `/livevoice off`
or `/livevoice on` in Rax. On an older server, the local host can hear
the reader while playing. Viewers on one service never receive the other
services' chat through this camera.

## One remote show

```sh
rax-tv gpu-plan
rax-tv remote --publish 45m
rax-tv remote-wait 480 && rax-tv open
rax-tv remote-status
rax-tv remote-probe 12
```

Only the `--publish` line starts this paid show. The clock includes setup.
Use 2 to 120 minutes or an absolute cutoff such as
`rax-tv remote --publish '2027-01-15 20:30:00 PST'`. Use `./rax-tv` from
this directory if the launcher is outside your PATH. Run on a Linux operator
with Node 24, GNU date, a persistent systemd user session, authenticated
`doctl`, OpenSSH access to Jasellite, tar and flock. Check the selected
team and destination before publishing. Use a dedicated TikTok LIVE key.

The RTX 4000 renders the game and encodes 720 × 1280 at 30 fps with stereo
audio. Jasellite signs the camera, reads incoming TikTok chat and relays
the encoded stream. It needs the installed relay, Chrome, npm, Node 24 and
the private eye key. A new SSH key exists only for this rental. The operator
holds the DigitalOcean credentials and owns deletion. **Keep it online until
cleanup finishes.** Closing the terminal is safe. Losing the operator can
leave a billable GPU even after the relay stops sending video.

The launcher checks the provider and relay, then starts one transient
service. A running local show can hand off to the warm GPU. The operator
rechecks the local service identity and public room before switching.
An unavailable camera or missing public confirmation stops the rental.
It never places a second order to recover a failed one.

| Command | Script behavior |
| --- | --- |
| `rax-tv remote-wait 480` | Wait for relay video and public confirmation. A timeout exits 1 and leaves the original cutoff intact. |
| `rax-tv remote-status` | Print one JSON object with the phase, cutoff, public status, fps, audio and chat when available. `seconds` gives stage offsets from startup. `delete` measures deletion itself. An idle operator can expose the last timed run from journald and its compute estimate at the price cap. |
| `rax-tv remote-probe 12` | Read the public feed for 5 to 30 seconds using ffmpeg and ffprobe. Return JSON and exit 1 on quality warnings or unavailable playback. The CDN can send buffered media first. No video is retained. |
| `rax-tv remote-stop` | Stop the timed worker, wait for removal and check TikTok. Exit 3 means the operator finished but the room still needs a check in LIVE Center. Exit 1 indicates an operator error or pending order. |
| `rax-tv center` | Open LIVE Center. If it shows a disconnected Rax room, end that LIVE there. |
| `rax-tv public-status` | Read TikTok independently. Confirm `{"public":false}` after disconnect. A null result is inconclusive. |
| `rax-tv remote-cleanup` | After the service exits, reconcile an interrupted remote show on the same operator and team. The operator lock protects a running show. |

A remote show follows @jeffrey and waits for that host in Origin. Without
the host the camera stops before TikTok gets video. Set
`RAX_TV_UNATTENDED=1` on the `--publish` line for a show with nobody
hosting: the camera then films whoever is skating and tours the empty
bowl, as a studio show does.

Set `RAX_TV_CHAT=off` to disable the public reader. Set
`RAX_TV_DENSITY=auto` for a 1080p headroom check at startup. The default
skips the second page load. The playback probe checks packet timing, decoded
thumbnails and sound levels. Use the private cue test below for sync.

## Follow @jeffrey

The private relay stays on Jasellite. The camera can run on Jastow or a
disposable DigitalOcean GPU. Both modes start disabled. Use the matching Rax
server, Lith route, client and updated relay with its single-camera lock.
Run the operator commands from this directory with Node 24.

- `./rax-tv follow-check` checks for the private station challenge and returns
  JSON. A missing route exits 1. It never signs in or reserves the station.
- `./rax-tv follow` rehearses the presence changes in the foreground. It signs
  the connection through Jasellite. It never visits TikTok or opens the encoder.
  Stop the rehearsal with Ctrl+C.
- `./rax-tv check` checks the private destination and looks for an occupied relay.
- `./rax-tv gpu-plan` checks the DigitalOcean catalog and local camera archive
  without renting a GPU. `./rax-tv check --rtx` checks relay compatibility.
- `./rax-tv gpu-preview --rent /absolute/new.flv` is a **paid private trial**.
  It measures request, boot, setup, first encoded bytes and confirmed cleanup
  on one rental. It records a 27-second unsigned Rax spectator view over SSH.
  It never opens TikTok, the account profile, the chat bridge or a public relay.
  The trial aborts after eight minutes and still needs time to delete the GPU.
  Run it only with an authorized budget. A failed cleanup can extend billing.
- `./rax-tv follow --publish` arms a transient Jastow service that **can go public**
  when @jeffrey plays. It sends only to the configured TikTok destination.
  Check the account, key, audience and disconnect settings in LIVE Center first.
- `./rax-tv follow --remote --publish` arms **paid automatic shows** with the
  same remote camera, short-lived key and Jasellite relay as the timed command.
  This needs the matching private `/rax/tv` route, Rax server and owner UI.
  Rehearse with `./rax-tv follow` first. Until a signed play signal arrives,
  there is no order. Each future session can incur another charge. Use
  `./rax-tv unfollow` to disarm. Use `remote-cleanup` for interrupted rentals.
- `./rax-tv follow --rtx --publish` arms **paid, potentially public** sessions.
  This mode uses a pre-registered key and routes the camera through the
  operator. Keep only one operator armed. The relay signs a controller challenge on
  `/rax/tv` and a separate spectator challenge for the camera.
- `./rax-tv unfollow` stops this service and its camera. Verify the room has ended
  in LIVE Center. `./rax-tv status` shows service and relay state.

The operator waits for five seconds of fresh play signals. A verified @jeffrey
must control the body in Origin and have a movement or action accepted within
the last minute. Watching, signing in and a parked body do not count. After
signal loss the camera uses a standby view, disables chat and stops after
15 seconds. Each show stops after two hours. A failed or manually ended show
waits for a new session or an explicit resume.

In Rax, tap the badge or type `/tiktok` for private controls. `/tiktok off` pauses this
worker until `/tiktok on` or a new worker. `/tiktok center` opens LIVE Center.
The encoder can reach a preview that still needs **Go LIVE**. The worker checks
the public @whistlegraph room every 15 seconds. It stops after two minutes
without confirmation and checks for a room left live after disconnecting.
The public web page and chat UI can change. If status is uncertain, check
LIVE Center directly.

Public comments go into Origin only while the room is confirmed and the host
is present. The RTX camera supports incoming comments only. To also send
@jeffrey’s public room messages from the local camera, set both
`RAX_TV_CHAT=both` and `RAX_TV_CHAT_PROFILE` with a dedicated signed-in profile.
Use `RAX_TV_CHAT=off` to disable the bridge. Credentials stay outside Rax.

Run `node --test live-presence.test.mjs` and `node follow-browser.mjs` for the
private simulation. It uses temporary signing keys, a local server and a fake
camera, TikTok room and chat. Pass an existing directory to the browser test
to save desktop and phone screenshots.

### RTX 4000 Ada

Choose a Linux operator with a persistent systemd user session, Node 24,
`ws`, `doctl`, OpenSSH and the matching Rax camera files. On Jasellite itself
set `RAX_TV_ON_RELAY=1` so signing and remuxing stay local. For this setup
install `ws` in the operator checkout (`npm install --no-save --ignore-scripts ws@8`
in `~/rax-live`). From another operator, configure unattended SSH to Jasellite.
The relay requires the updated `relay.py`, its PyAV environment, the private
eye key and the TikTok destination. See the installation instructions below.

For `follow --rtx` and `gpu-preview`, select the right DigitalOcean team and an existing dedicated
key. Set `RAX_TV_GPU_KEY_ID` to the registered numeric key ID and
`RAX_TV_GPU_IDENTITY` to the absolute path of the matching private SSH key.
Restrict it to the operator and check that it works without a prompt.
Run `./rax-tv gpu-plan` to check the match. Keep doctl credentials, signing
keys and TikTok secrets off the Droplet and outside the repository.

The worker requests one `gpu-4000adax1-20gb` in Toronto at up to $0.76/hour.
It checks the catalog and team, writes a private order journal, then makes one
creation request. It checks the Droplet ID before installing the browser,
verifies NVIDIA rendering and NVENC, and sends compressed media back over
SSH. The relay confirms the first muxed picture. Rax then checks the public
room. The startup indicator advances on these events. Six minutes is the
worker's startup timeout. Availability and actual boot time vary.

Cancel during the first five seconds to avoid a rental. After ordering,
Cancel stops the camera and requests deletion. The compute estimate starts at
the order request and continues during cleanup. [DigitalOcean bills GPU
Droplets](https://docs.digitalocean.com/products/droplets/details/pricing/)
per second with a minimum of 60 seconds or $0.01, whichever is higher.
A powered-off Droplet still incurs charges. Billing ends upon destruction.

The worker checks its order against the team, random name, tag, plan, region
and ID. It waits for a 404 on that ID before clearing the order. If the
operator loses power, network access or its credentials, charges may continue.
After restoring the operator, stop the worker with `./rax-tv unfollow`, then
use `./rax-tv gpu-cleanup` on **the same operator and team**. This may delete
the exact GPU in `~/.local/state/rax-tv/order.json`. Verify removal directly in
DigitalOcean. Keep the journal until the order is resolved. A pending order
blocks another rental.

### Picture and sound checks

The follow camera uses a 48 kHz stereo sample clock and timestamped JPEGs.
At 30 fps the 720p follow and private GPU cameras send 3 Mbps of video.
The 1080p camera sends 6 Mbps. Both use 192 kbps stereo AAC.
At 30 fps the HD camera holds 188 ms of PCM history. It samples picture
history at 156 ms for 720p and 138 ms for 1080p to compensate for the
later timestamps on the larger canvas. An additional
two frames hold picture and sound together for transitions. An audio clock
slip above 12 ms can trim the rate by up to 0.5% until the clocks agree.
Above 24 ms, a short crossfade uses the same waveform match on both
channels to recover more quickly while keeping the pitch stable.
If the reserve runs low, the camera can wait up to 120 ms for the next
audio block and catch up on the same picture clock. An uninterrupted
worklet sample count distinguishes short timestamp delays from lost audio.
The follow output gets about 12 dB of gain with a stereo limiter and 3 dB
of headroom before AAC. These are internal buffer settings. A platform
player adds its own delay.

Tap the badge during preview or LIVE to see the latest three seconds of
camera output. The counter measures fresh frames per second. Audio gap
signals a buffer interruption. Audio peak signals a full-scale source
sample. Quiet means no nonzero PCM was observed. These readings expire
after eight seconds without an update.

For the private end-to-end check, use a full checkout on Linux with an
NVIDIA GPU, Vulkan, Chrome, Node 24, the repository dependencies, FFmpeg
with NVENC and AAC, and Python with PyAV 16.1.0, NumPy and SciPy. Install
the Playwright Chromium build from the repository root using
`node node_modules/playwright-core/cli.js install --no-shell chromium`.
Run the following from this directory. Choose a new output directory per
run and set `AV_PYTHON` if using a separate virtual environment.

```sh
export AV_PYTHON=python3
AV_SECONDS=120 AV_DENSITY=auto node av-check.mjs /tmp/rax-check
"$AV_PYTHON" av-check.py analyze /tmp/rax-check --check
ffmpeg -i /tmp/rax-check/received.flv -t 40 -c copy /tmp/rax-cues.mp4
./av-speaker /tmp/rax-cues.mp4 /tmp/rax-output
AV_SECONDS=45 node av-check.mjs /tmp/rax-clean --clean
ffmpeg -i /tmp/rax-clean/received.flv -t 40 -c copy /tmp/rax-clean.mp4
node av-player.mjs /tmp/rax-clean.mp4
```

The test moves a fixture player on a loopback server and runs the real
camera worker, encoder, relay and RTMP decoder. `--jasellite` adds a private
SSH round trip through the installed relay to stdout. To test the updated
local muxer without the installed relay's extra probe, use `--jasellite-echo`
instead. It opens SSH alongside the camera, as on a remote GPU, and sends
the test bytes out and back unchanged. Neither path reads stream keys or
sends to TikTok. Use `--clean` for viewing. The marked check
adds flashes, a picture clock and synthetic tones in a disposable copy.
Add `--paint` for a moving player who draws with a rainbow spray can
and jumps. The fixture uses the in-memory test room only.
Use `AV_SECONDS=35 node av-check.mjs /tmp/rax-shop --shop --clean` to
follow a player through both Gib Shop entrances and back to the Bowl.
Add `--relay-chat` to inject a private join, guest line and authenticated
fixture host line over the same signed spectator connection. The fixture
uses espeak-ng locally. `av-check.py analyze --check` compares its waveform
to the decoded recording and checks the four Origin receipts.
The check reads the camera's rendered phases. Each route must cross the
aisle and its exit. Use a new output folder and allow at least 30 seconds.
Use `--delay-pcm` on a marked run to hold audio packets for 210 ms
while video continues, then release the packets in order.
`summary.json` reports minimum, median, p95, p99 and maximum. Positive
`audio_minus_picture_ms` means late audio. Latency ends at the decoder.
Use `node av-check.mjs /tmp/rax-trial --preview-worker` to test the unsigned
preview command against this local game and GPU without placing an order.

The optional `av-speaker` check uses Linux bubblewrap, PulseAudio, pactl,
and FFmpeg's PulseAudio input to compare virtual speaker samples with
Chrome's expected display times. It isolates host audio and never opens
a hardware device. If PulseAudio is unpacked separately, point `PULSE_ROOT`
at the directory containing its `usr` tree. The check writes `playback.json`
and `playback.csv`. The file check measures playback separately from transport.

For a continuous test from the game through the player, add `--playout` to
a marked run of up to 100 seconds. This needs the same speaker dependencies.
The RTMP receiver also writes 125 ms fragmented MP4 chunks. An isolated
Chrome player starts with at least 500 ms of playable media and samples
the original game clock from each flash. `player/playback.json` reports
game-to-display and game-to-virtual-speaker latency, including network and
player buffering. These values are specific to the test player. TikTok and
physical output devices have their own buffering.

```sh
AV_SECONDS=60 AV_DENSITY=auto node av-check.mjs /tmp/rax-player --playout
"$AV_PYTHON" av-check.py analyze /tmp/rax-player --check
```

## Manual camera

Use `rax-tv start` on Jastow to stream the full Rax client. A dedicated Chrome instance tests native 1080×1920 and falls back to native 720×1280 at startup. TikTok uses NVENC at 30 fps and 6 Mbps. The camera follows active players in the origin bowl and sends the game view with the game’s own 48 kHz stereo audio, including the host’s Rax voice, through Jasellite. It captures no desktop or microphone. The browser uses an unsigned guest connection and signs the TikTok eye challenge on Jasellite. A local Playwright route selects the host in the production client's guest camera. The server and other players' clients remain unchanged.

The LIVE camera in `live-shot.mjs` uses the Rax film camera in `rax/film/camera.mjs`. Two cubic Bézier passes move behind opposite shoulders during a 26-second orbit. The first can move close to a steady artist away from the rim. The return leaves the scan pass clear. The lens shifts focus from the artist to the paint or the bowl ahead, varying aperture and field of view as it travels. A sprint or group keeps the wider view. Run `RAX_TV_PREVIEW_ORBIT=1 rax-tv preview /tmp/orbit.flv` to record 27 seconds and sample focal length, focus distance, depth of field and bokeh from the renderer. Paint takes priority over movement, then quiet shots. The lens pulls from the artist to the surface and holds briefly between strokes. Tracking shots lead the player along their path. During quiet shots a spoken host line cuts to @jeffrey. Group shots last three seconds per 26-second orbit, frame active players within an eight-metre cluster and ignore idle spectators. The lens tracks the action in metres. Check framing and bank clearance with `node --test toolchain/tv/rax-live/live-shot.test.mjs` from the repository root. Before a handoff the camera records a silent, player-free flyover of the painted bowl. During a reset a travelling ripple dissolves the last game frame into the flyover over 0.9 seconds. A synthesized stereo chord bends down, sustains under the flyover and rises as live picture and sound return. The effect runs in the encoder process, even during a full page reload. Four workers using the Node canvas package draw only the transitions. The encoder holds audio and video together for the transition. If a blend misses its deadline, it cuts to the current shot. After eight seconds without a healthy stage the camera reopens the spectator page, retrying after 15 seconds and then every 30 seconds. Video and audio packets continue on the same connection. Game audio resumes after stable stage updates and fresh frames return. Use `RAX_TV_PREVIEW_GAP=1 rax-tv preview /tmp/gap.flv` to simulate a short outage in a private recording. Set `RAX_TV_PREVIEW_RESET=1` instead to unload the private camera page for 14 seconds and test a complete reload in a 26-second recording.

When nobody is playing, `live-tour.mjs` takes the eye on an 80-second circuit. After the first painting the eye backs 87 metres from the centre of the raft, sweeps across the horizon, then flies low over the swell. An aerial pass rises 60 metres above the bowl. Each lap changes heading and reverses direction. It samples the bowl’s paint tiles once per lap, visits three separated patches, passes the screen and mirror, and spirals over the drain. On a clean bowl it visits the banks. The lens rises with the wash. A player coming back takes priority over the tour. Both portrait modes fill a square-pixel 9∶16 frame without padding.

While the camera tours an empty bowl, the broadcast page shows a sign set in type across the frame, with no panel behind it: “bowl is empty...”, “scan to enter” in the lamp colours, the `https://rax.ac` QR code shaded by cell in a pink and gold frame with a ring of chasing lamps, the raX mark, and “or type rax.ac”. Each letter has an ink edge and a hard drop shadow. The sign goes up after three seconds of touring and comes down when the camera finds a player. It fills a portrait frame from side to side, 13% down, below TikTok’s host row. A wide frame carries it smaller in the top left corner. Set `RAX_TV_BADGE=off` to leave it out. The broadcast browser also maps the same QR texture onto a curved patch on @jeffrey’s back. It follows the spine and can be occluded. The camera levels behind the standing host and rises above a prone host. While following a stationary, silent host between strokes the eye cuts to Rax’s first-person mirror for about one second every 26 seconds. The camera can show the active player's public handle above their head during a visit. It hides status messages, other name tags and chat overlays. The game’s spatial listener stays on the camera. Surf and immersion follow the eye. In first person the rider’s own movement and spray reach the normal game buses directly. Third-person shots position them at the rider and smooth the changes between network updates. The broadcast keeps @jeffrey’s spoken Rax and TikTok lines centered at the quiet voice setting even when the eye turns or goes underwater. Other players still speak from their positions. Motion, footsteps and spray follow the featured player. Only the broadcast skips the recurring drain, trims wave crashes by 12 dB and trims the paint hiss by 6 dB. Manual streams retain the original game level. Follow mode applies the broadcast gain and peak limiter.

Every two minutes the camera also calls the people watching into the bowl, whoever is playing. The sign comes up for 15 seconds, over a player too, and its first line then reads “come and play...”. The camera sings “scan to enter rax dot A C” once each time through its own small speaker: a take of jeffrey's voice chanted on an A major arpeggio with a whistle above it. The clip is `live-chant.mjs`, and `live-call.mjs` plays it on the game's protected output, so only the feed carries it and nobody in the bowl hears it. It waits while a viewer's comment is read or a player speaks, and a comment stops it. The first call comes 40 seconds after the page loads. Set `RAX_TV_CALL=off` on a camera that runs on this computer to leave the call out. `RAX_TV_BADGE=off` removes the sign and the call together. A rented GPU always carries both.

The directional pickup follows the lens axis, focal length and focus distance. Longer lenses narrow the listening area. Distant sounds in focus gain up to 15.6 dB before the limiter and take on a narrow radio sound. Off-axis sources recede. Racks and cuts glide between settings. This applies to motion, spray, positioned effects, radios, voices other than the host, held tones, boards and drones. First person and standby return to ordinary levels. The camera only processes existing game audio. The orbit preview reports peak pickup gain alongside lens settings.

For a live development note, ask the working session via `prox_send` for one sentence suitable for public chat. Read its reply in Aesel or via `prox_receive`. Review the wording before running `rax-tv note 'From &vek: ...'`. Only the supplied line goes to Origin. It appears as @jeffrey and can be spoken on the broadcast. The command uses Aesel's Rax connection and checks the room echo with a spectator. If delivery is uncertain, check the room before repeating the note.

Set `RAX_TV_DENSITY=1080` or `RAX_TV_DENSITY=720` to choose a fixed native resolution. At 30 fps the lower settings use CPU encoding. Choose `540` for Lanczos scaling or `240` or `180` for the pixelated look. Set `RAX_TV_FPS=60` to request 60 fps with NVENC. These settings work with preview, start and switch.

TikTok-only broadcasts and previews default to `RAX_TV_DENSITY=auto`. Before connecting, the camera samples the moving shot for 2.5 seconds. It selects 1080p if the picture is visible at native size, capture reaches 50 fps (57 for 60 fps output), and no frame gap exceeds 60 ms. Otherwise it reloads at 720p. The resolution stays fixed during a broadcast. The camera checks the picture and audio before taking over. A switch at 540p or higher also requires at least 93% of the requested frame rate during the standby flyover. The existing feed stays on if a check fails.

The eye follows a player through the red or blue “o” in Gib Shop, switches to the player's view inside the showroom and returns through the “o” in Bowl. The camera makes its own square sample from the public Bowl scene and uses the butterfly artwork if it joins mid-visit. Player photos, shopping controls and checkout stay off camera.

By default a signed-out Chrome viewer reads new public TikTok LIVE comments into Origin through the signed camera. It listens for verified host comments from the first page render, skips chat history, and delays guest comments until the initial batch has loaded. It reconnects independently of the encoder and never posts to TikTok. The local journal reports connection, submission to Rax, confirmation from Origin and receipt of host speech without recording message contents. Rax filters comments, limits their rate and suppresses recent duplicates. Set `RAX_TV_CHAT=off` to disable chat.

When TikTok reports a new viewer arrival, Origin shows `TikTok @name +1 👋` without reading it aloud. Host comments have priority, followed by guest comments, then arrivals. The camera drops stale notices after six seconds and suppresses repeat arrivals for two minutes per viewer.

For @whistlegraph and @rax.ac, the camera checks the account ID and reads the words from the same new TikTok chat event. When @jeffrey is signed in and seated in Origin, the room shows the line as @jeffrey and plays the words from the character. LIVE carries the same harmonized voice as typed Rax chat, centered even when the camera goes underwater. A line with only emoji may appear without speech. Display names alone stay guest comments. A verified host line starting with `aesel <request>` also creates a task and sends a private receipt to @jeffrey. Worker controls stay in Rax.

For two-way chat only, set `RAX_TV_CHAT_PROFILE` to the absolute path of a dedicated Chrome profile signed in as @whistlegraph before starting or switching. Close other Chrome windows using that profile first. Keep it outside the repository. The broadcaster checks the profile before opening the public LIVE chat. Only accepted @jeffrey public room messages typed in Rax go to TikTok. No drafts, incoming TikTok lines or other players’ chat are forwarded.

To resume after an outage with the original cutoff, pass `RAX_TV_STOP_AT='YYYY-MM-DD HH:MM:SS'` in local time to `rax-tv start`. The cutoff must be between 30 seconds and two hours away.

Run `rax-tv preview /tmp/rax.flv` first. Check the game, then start the encoder and check the preview in TikTok LIVE Center before going public. Confirm playback on the public page. End the LIVE in the dashboard and run `rax-tv stop` on the machine that started it. The local user service is `rax-full-live`. Keep the GPU, Chrome, SSH connection and user session available. Stage resets do not extend the original two-hour cutoff. The service still stops for an encoder or relay failure or if the spectator acquires a player seat. Check it with `journalctl --user -u rax-full-live -n 12`.

For initial server setup, run `toolchain/tv/rax-live/install jasellite` from the checkout. The Linux VPS needs Node 24 on the service PATH, Python 3 with venv, systemd user services with lingering, FFmpeg with x264, AAC and drawtext, and DejaVu Sans Bold. Installation leaves streaming off.

The operator command is `toolchain/tv/rax-live/rax-tv`. Run it locally with Node 24, Chrome, playwright-core and SSH access to jasellite. The VPS needs FFmpeg with libvpx for the monitor. You can symlink the command into your PATH.

| Command | Result |
| --- | --- |
| `rax-tv watch` | Open the simplified private 360×640 monitor at 20 fps. Close the window to disconnect. |
| `rax-tv chat` | Open the same view and listen for [TikFinity Desktop](https://tikfinity.com/) chat events at `ws://127.0.0.1:21213/`. The Windows app must be connected and its endpoint available locally. |
| `rax-tv verify` | Play the actual SSH feed headlessly and check synthetic comment handling. |
| `rax-tv status` | Check service state and destination configuration without printing credentials. |
| `rax-tv setup` | Enter the LIVE Center server URL and stream key privately on the VPS. |
| `rax-tv preview /tmp/rax.flv` | Record five seconds privately with the full client and stereo game audio. |
| `rax-tv start` | Start the full client on Linux with systemd, Chrome, FFmpeg and a GPU. |
| `rax-tv switch` | Warm up a replacement game camera, then reconnect the relay in the same LIVE. Playback may briefly buffer. The two local units alternate between `rax-full-live` and `rax-full-live-next` with the same end time. |
| `rax-tv stop` | Stop the publisher. |

For a private relay test, record the five-second preview and run `python -B test_simulcast.py /tmp/rax.flv` in this directory with PyAV 16.1.0. It verifies both compressed tracks and their timestamps, a broken destination, and recovery at a video keyframe. It opens no external connection.

The relay copies the same H.264 and stereo AAC packets to an independent writer for each destination. Each queue holds at most 384 packets or 3 MiB. A slow connection skips ahead at a keyframe. A lost connection retries at the next keyframe. The chat bridge stays on TikTok.

Before using YouTube, provision a separate @whistlegraph Rax stream and bind it to a private broadcast with automatic start disabled. Existing stream keys can start another show. Keep the dedicated RTMPS server and key in a mode 0600 JSON array `[server, key]` on the relay at `~/.config/rax-live/youtube-whistlegraph-rax.json`. The relay checks file permissions and the ingest host. It cannot verify the broadcast binding or privacy. Never put a key in a command or the repository.

Use `rax-tv start --whistlegraph` and `rax-tv switch --whistlegraph` for @whistlegraph on TikTok and YouTube. `--youtube` is an alias for this pair. Plain start and switch use only TikTok. Check both previews before publishing. The preflight requires the channel-specific relay before stopping an existing camera.


The following notes cover the older simplified monitor and renderers. In either monitor mode, paste one comment into the window to display it privately. The chat listener accepts one comment every three seconds. Comments are plain text, limited to 140 characters, and expire after eight seconds. They stay out of Rax, the broadcast, the agent and the logs. The camera runs separately from the publisher.

```sh
ssh jasellite 'cd ~/rax-live/toolchain/tv/rax-live && ./run preview'
scp jasellite:rax-live/toolchain/tv/rax-live/preview.mp4 .
ssh jasellite 'cd ~/rax-live/toolchain/tv/rax-live && ./test-stream'
```

The preview records ten seconds. The second test uses a private RTMP listener on loopback. It checks for 300 decodable frames after disconnect. FFmpeg may log an input/output error when the publisher closes the socket.

On Apple silicon, `./run feed 10` renders the spectator scene and music and writes H.264/AAC in FLV to stdout. It accepts 1–30 seconds and requires the host on stage. Use Node 24 or later and FFmpeg with VideoToolbox on PATH. Run from the station directory over a non-interactive SSH connection. Keep the same relative paths for the Rax dependencies listed in `install`. The Mac needs no Python environment or stream key.

For a private check, pipe the feed to a receiver and count decoded frames. Expect 30 video frames per second. Use a shell with `pipefail` so a dropped camera also fails the check.

```sh
set -o pipefail
ssh -T "$worker" 'cd ~/rax-tv-test/toolchain/tv/rax-live && ./run feed 10' |
  ffprobe -v error -count_frames -show_entries stream=codec_name,nb_read_frames -of compact -i pipe:0
```

The stage marks the camera with a TikTok note beside its gold eye during `./run live` or `./run feed 10 tiktok`. For an authorized TikTok relay, append `tiktok` after the feed duration. Private monitoring and ordinary feed tests leave the eye hidden. The icon identifies the camera even if the downstream platform is still connecting. Each worker signs a one-time challenge using its own Ed25519 key in `~/.config/rax-live/eye.pem`. Only its public verification key belongs in Rax.

Only for an authorized broadcast, the configured VPS can receive this pipe with `.venv/bin/python relay.py live` from the station directory. This bypasses the systemd service. The SSH pipeline must stay connected and the service status alone cannot confirm that the pipe has stopped.

Confirm external encoder access in [TikTok LIVE Center](https://livecenter.tiktok.com/activity/obs_onboarding). Enter the server URL and key only at the hidden prompts. Run setup again when TikTok changes the key. Setup stores the destination in a private file under `~/.config/rax-live/` on the VPS.

```sh
ssh -t jasellite ./rax-live/setup
```

Join the Rax main stage as @jeffrey. Start only when ready to send video to TikTok. Check the preview and publishing controls in LIVE Center. Stop there and on the VPS when done.

```sh
ssh jasellite systemctl --user start rax-live
ssh jasellite systemctl --user status rax-live
ssh jasellite systemctl --user stop rax-live
```

The camera uses the public Rax spectator mesh at 360×640 scaled to 720×1280 with a synthesized 120 BPM loop. It captures no desktop, chat or microphone. The stream ends after 12 seconds without @jeffrey, 3 seconds without stage updates, a disconnect or two hours. It never starts automatically.

Aesel shows LIVE beside Mail on Jastow. Click it to watch. The local rax-tv-status service checks the public TikTok room while the encoder runs. A confirmed stream refreshes a channel name in ~/.cache/rax-tv/tiktok-live. The badge expires after 45 seconds without confirmation.
