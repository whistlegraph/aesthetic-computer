Obby samples the released chorus of Whistlegraph Dot Org’s [butterfly cosplayer pop!](https://assets.aesthetic.computer/pop/butterfly-cosplayer-pop.mp3), @jeffrey’s original [lead performance](../../pop/imab/boundaries-drawn-7311159624588070175.json) and the [Pop xylophone](../../pop/imab/samples/kit). The 20 stones pair the [Whistlegraph marks](../../aesel/media/whistlegraph/examples/imab.whistlegraph) with [Jeffrey’s Notepat melody](../../pop/imab/melody.json). Bends stay inside a stroke. The pickup “it’s” and “just” share stone 11.

To rebuild `imab-pop.mp3`, run `node rax/sounds/bake-imab.mjs <released-mp3> [source-checkout]` with FFmpeg and Rubber Band 3. The source checkout needs the Pop kit and the original `toolchain/whistlegraph/downloads/whistlegraph-7311159624588070175.wav`. Only the 20 mixed keys ship with Rax.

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
