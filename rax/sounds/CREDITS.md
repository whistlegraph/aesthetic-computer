@jeffrey sings the 20 [Whistlegraph marks](../../aesel/media/whistlegraph/examples/imab.whistlegraph) in the same [AesthetiVox voice](../vox-line.mjs) used for Rax updates. Each landing plays one note from [the Notepat score](../../pop/imab/melody.json). Stone 3 sings the opening “buh” of “butterfly.” Stone 11 sings “just.”

Run `node rax/sounds/bake-imab.mjs` with FFmpeg on PATH to rebuild `imab-pop.mp3`. The script requests one timed take from AC and sings it locally with [AesthetiVox](../../system/public/aesthetic.computer/lib/aesthetivox.wasm). Only the mono notes ship with Rax. When changing the take, match the vowel loops in [obby-speakers.mjs](../obby-speakers.mjs) to the new recording and run `node rax/test/obby-voice-browser.mjs` to check the holds and reversals.

The 16 Freaky Flowers speak original lines synthesized locally with eSpeak NG.
Run `node rax/sounds/bake-flower-voices.mjs` with eSpeak NG and FFmpeg on PATH
to rebuild `flower-voices.mp3` and its [jaw animation](../flower-lines.mjs).
The [band and vocal reactions](../flower-music.mjs) play the [flower score](../flower-score.mjs) in Web Audio.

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
