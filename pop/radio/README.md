# RAX RADIO

Run the station on a host with Node 22 or newer. Preparing the program also needs mpg123 and lame on PATH.

```sh
node pop/radio/station.mjs prepare
node pop/radio/station.mjs serve
```

Open [the mixer](http://127.0.0.1:8777/rax-radio/) or tune an MP3 player to [the live stream](http://127.0.0.1:8777/live.mp3). All listeners join the same point in the playlist. Each channel has volume, pan, bass, mid and treble. The guest crossfader blends KPBJ into r8Dio over the selected fade time. Replay plays the 12-second Jeffrey transition on the AC deck and returns it to live if it was playing.

Edit `playlist.json` with track slugs from the public Pop release catalog and short `dj` lines. Guest tracks use a public AC asset URL in `source`, with `title`, `artist`, and `credits`. Preparing non-MP3 masters also needs ffmpeg on PATH. Jeffrey delivers new station IDs as excited shouts using the existing ElevenLabs voice. Repeated lines and tracks reuse the local cache. Run `prepare` again and restart `serve` to switch programs. An alternate playlist can be passed to `prepare`.

A playlist entry such as `{"clock":"*sid9"}` plays a 24-second excerpt using the Clock scheduler and AC synth. It supports oscillator voices, rests, parallel parts and sequences. Speech, samples, GM instruments and live mutation need the interactive Clock player. The DJ credits the public handle when one exists and reads the Clock store’s hit count at preparation time. Hits count Clock accesses, including repeat accesses. A credits lookup leaves the count unchanged.

Clock entries and tracks marked `"aesel": true` get an Aesel-written listening cue during `prepare`. The default DJ is `@jeffrey`. A guest runs preparation with their own AC login and `AC_RADIO_DJ=@theirhandle`. `AC_RADIO_TOKEN_FILE` selects an alternate session on the same host. The verified account pays the braincells. `AC_RADIO_MODEL` overrides Aesel’s default hosted model. Other station IDs use their written scripts. Jeffrey’s synthesized station voice reads all of them, including guest-written cues.

The DJ works from the public release catalog or the parsed Clock score and credits. The private `/api/account-memory?scope=rax-radio` notebook holds the account’s last 32 prepared intros. Aesel sees the latest six for continuity. Preparing the same facts again on the same UTC day reuses the saved intro. A new day or a changed hit count gives the DJ a new turn. GET reads the notebook, POST adds a `{key, text}` note, and DELETE clears it. The bearer identifies the owner. The `aesel` and `bots` scopes have separate notebooks. Preparing needs the account-memory and Clock credits APIs. Serving a prepared program needs only its audio and manifest.

A track’s optional `mix` object sets its incoming transition. `fade` is the overlap length in seconds (0.25–6). `duckDb` lowers the music under a DJ (−24 to 0 dB). `bassDb` and `midDb` cut the music’s bass and speech frequencies during the transition. `voiceDb` adjusts the DJ level (−12 to +6 dB). `bedStart` selects the second of the incoming track to use under the voice. The resulting edit is on the broadcast itself, including for ordinary MP3 and world-space listeners.

Preparation targets −19 integrated LUFS and a −1.5 dBTP ceiling. The meter applies BS.1770 stereo K weighting and absolute and relative gating, with oversampled peak measurement. Song and voice masters use MP3 side-information gain steps. DJ overlaps use a lookahead limiter and are measured again after encoding. The manifest records the delivered levels for each track, link and clip.

The first DJ link supplies `/rax-radio/transition.mp3` (music and voice) and `/rax-radio/jeffrey.mp3` (voice alone). Their filenames in the prepared cache are `demoFile` and `voiceFile` in `program.json`. Release the manifest and all its referenced MP3s together. The player’s fader and EQ controls affect the listener’s own mix.

The station binds to loopback. On a VPS, run one station process, set `AC_RADIO_CACHE` to a persistent directory and point Lith and Rax at it with `AC_RADIO_ORIGIN=http://127.0.0.1:8777`. Each external station has one continuous upstream MP3 connection, a 16 KiB buffer, and reconnect backoff. RAX RADIO broadcasts its cached MP3 frames directly. The station clock starts with the process.

The listen paths are `/api/radio-live/rax`, `/api/radio-live/kpbj` and `/api/radio-live/r8dio`. Lith forwards them when a station origin is configured. Without an origin, the two external station paths redirect to the official feeds. The RAX RADIO title and credits are available at `/api/rax-radio-now-playing`.

On the VPS, run `node /opt/ac-radio/current/pop/radio/acjockey.mjs rundown` to see the on-air item, time remaining, next link and full rotation. The `next` command takes the next prepared transition immediately for everyone. These controls use the service’s private Unix socket.
