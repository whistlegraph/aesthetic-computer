@jeffrey sings the 20 [Whistlegraph marks](../../aesel/media/whistlegraph/examples/imab.whistlegraph) in [take 7335667959647456555](../../pop/imab/vocal-sets.json) of *Butterfly Cosplayer*. [AesthetiVox](../../system/public/aesthetic.computer/lib/aesthetivox.wasm) sings each syllable on its note of [the Notepat melody](../../pop/imab/melody.json): the take itself sits two to five semitones under it, in another key. Tapping plays the whole syllable. Holding repeats a cycle or two of its vowel on that note until the last foot lifts, then the word finishes. Two softer parts join a held vowel on the other chord tones.

Run `node rax/sounds/bake-imab.mjs [path/to/whistlegraph-7335667959647456555.wav]` with FFmpeg to rebuild `imab-pop.mp3`. The default input is the [local recording](../../pop/imab/README.md#where-the-work-lives). Only the processed mono bank ships with Rax. When changing the recording, update the cuts and vowel centers in the bake script. [obby-speakers.mjs](../obby-speakers.mjs) finds each vowel's loop itself when the bank loads.

Alex Freundlich sings [Sad Campfire](https://whistlegraph.org/fire). All 32 syllables, pitches and pen strokes come from [his lower-register take](https://assets.aesthetic.computer/whistlegraph/index/posts/6942774602644868357.mp4). [The score](../stone-glyphs.mjs) pairs each audio cut with its trace. AesthetiVox tunes the recorded voice for the pads.

Run `node rax/sounds/bake-fire.mjs` with FFmpeg to fetch that take from the Whistlegraph archive and rebuild `fire.mp3`. Add a local MP4 path to work offline. Run `node rax/sounds/trace-fire.mjs path/to/6942774602644868357.mp4` to trace the original gold captions into [the lettering](../fire-lettering.mjs).

Run `node rax/test/obby-voice-browser.mjs` to check both songs’ taps, holds and sung endings at 44.1 and 48 kHz. Run `node rax/test/obby-sonic-browser.mjs /tmp/obby` to record three controlled climbs (centers, rims and 120 ms taps) and one full game mix. In the game the server places the climber on each pad and Space triggers each jump. Append `score`, `edge`, `quick` or `jump` for a single recording. Append `hold` for a climb with eight vowels stretched beyond a second.

Set `OBBY_WHISPER=whisper` to check the recordings with the local OpenAI Whisper CLI. It transcribes each stereo WAV with small.en without a lyric prompt. Read the transcripts beside the recordings. The test checks the sixteen words in order, ignoring punctuation and case.

The guest alert in `handle-voice.mp3` sings “Get a handle!” in PruttiVox, the synthetic voice of @prutti. [AesthetiVox](../voice/avox.py) tunes the four syllables to A3, C♯4, E4 and C♯4 on the [alert’s](../handle-alert.mjs) 90 ms grid.

For the alphabet bowl, ElevenLabs recorded PruttiVox reading [the letters and examples](../tramp-alphabet.mjs). [AesthetiVox](../voice/avox.py) sings the 78 calls in A major. Only the mono bank `tramp-alphabet.mp3` ships with the game.

Run `node rax/sounds/bake-tramp-alphabet.mjs` to check the take cache. Add `--make` to request missing takes with the AC key and rebuild the bank. The script uses FFmpeg and the same Python environment as [the Rax voice generator](../voice/generate.mjs). Set `PYTHON` to override `pop/.venv/bin/python`.

No Paint plays the button and brush recordings from the [2021 Construct export](../../system/public/nopaint.art/media/). [The sound list](../no-paint-sound.mjs) maps each action to its original recording.

The Jungle’s tigers and panthers use two calls from [Short lion roars](https://freesound.org/people/craigsmith/sounds/675443/) by craigsmith, [CC0 1.0](https://creativecommons.org/publicdomain/zero/1.0/). The first 2.55 seconds of the [mono take](../../pop/marimba/samples/zoo/lion.wav) were filtered, faded and encoded as `jungle-roar.mp3`. Each species plays a different section at its own pitch.

The Flying Heads announcer uses six original calls synthesized locally with eSpeak NG.
Run `node rax/sounds/bake-heads-voice.mjs` with eSpeak NG and FFmpeg on PATH to rebuild `heads-voice.mp3`.

The screen pairing voice in `pair-voice.mp3` is the English alphabet and digits, synthesized offline with eSpeak NG. Rebuild with `node rax/sounds/bake-pair-voice.mjs` and FFmpeg on PATH.

Rocket Fight uses original eSpeak NG calls with a pitch bend, a lower double and a bowl echo.
Run `node rax/sounds/bake-rocket-voice.mjs` with eSpeak NG and FFmpeg to rebuild `rocket-voice.mp3`.

The 128 Freaky Flowers speak original lines synthesized locally with eSpeak NG.
Run `node rax/sounds/bake-flower-voices.mjs` with eSpeak NG and FFmpeg on PATH
to rebuild `flower-voices.mp3` and its [jaw animation](../flower-lines.mjs).
The [band and vocal reactions](../flower-music.mjs) play the [flower score](../flower-score.mjs) in Web Audio.

The seven [rail shooter scripts](../pieces/rail-radio.mjs) use local eSpeak NG voices and synthesized effects. Run `node rax/sounds/bake-rail-radio.mjs` with eSpeak NG and FFmpeg on PATH to rebuild the MP3s in `rail/`.

The crouched monowheel rev uses a 0.94-second excerpt of “Chainsaw” by AugustSandberg, recorded March 14, 2020. The Rax sample starts about 48.32 seconds into the recording and mixes it to mono, filters it and crossfades the loop. [Original recording](https://freesound.org/people/AugustSandberg/sounds/508846/) · [CC0 1.0](https://creativecommons.org/publicdomain/zero/1.0/)

The skateboard’s park-wheels.wav is the two-second wheel loop rendered from Oskiewar’s [native skate sound](../../xbox/runtime/include/ac/skate_sound.hpp) at 48 kHz. The wheel-roll mix and the monowheel’s four-note electric hum follow the park’s updateSkateAudio and updateMotorAudio in revision 345da52aff, with Rax’s room clock keeping the beat.

The water synth uses octave levels and timing measured from the reference file `water.mp3`. Rax generates the audio during play. The file combines mono excerpts from these [CC0 1.0](https://creativecommons.org/publicdomain/zero/1.0/) field recordings. The cuts were filtered, leveled and faded before encoding.

| Water | Recording |
| --- | --- |
| Shallow steps | [River footsteps](https://freesound.org/people/Webb-n-Flow/sounds/810481/) by Webb-n-Flow |
| Wading and swimming | [Walking in Water](https://freesound.org/people/craigsmith/sounds/480617/) and [Person Swimming](https://freesound.org/people/craigsmith/sounds/438845/) by craigsmith |
| Takeoff | [Hand splash](https://freesound.org/people/swordofkings128/sounds/398032/) by swordofkings128, plus the river and swimming recordings |
| Landing | [First jump](https://freesound.org/people/yurkobb/sounds/280219/) and [second jump](https://freesound.org/people/yurkobb/sounds/280220/) by yurkobb, [water splash](https://freesound.org/people/audiosmedia/sounds/243519/) by audiosmedia |
| Breaker | [Waves Crashing on shore](https://freesound.org/people/Tom_Kaszuba/sounds/659001/) by Tom_Kaszuba |
| Drain | [Bathtub draining](https://freesound.org/people/Andron827/sounds/774653/) by Andron827 |
