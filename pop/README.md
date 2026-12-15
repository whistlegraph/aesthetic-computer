# AC Sound

A wristwatch in [Rax](../rax/drone-sfx.mjs) sings two notes. The studio renders them as a sample. In [gunrunmicro](gundrum/bin/gunrunmicro.mjs) the same “hello” lands on the second beat. On the wrist you decide when the second syllable starts. In the track it follows the first by 280 milliseconds.

[Signal paths](ac-sound.svg) · [Paper and measurements](../papers/arxiv-ac-sound/) · [Play notepat](https://aesthetic.computer/notepat) · [Catalogue](https://pop.aesthetic.computer/) · [Release ledger](RELEASES.md) · [Studio practice](SCORE.md)

Run `node pop/bin/feature-map.mjs` at the repository root and open `pop/out/ac-sound/index.html`. The [builder](bin/feature-map.mjs) reads these tables, the instrument menu and the public catalogue. The [local singer](lib/feature-map-voice.mjs), note data and synthesis supply the previews. The builder checks the sung lines against the [paper’s measurements](../papers/arxiv-ac-sound/measurements.json) without reading any listening history or private audio.

Try **Hel**, wait, then play **Lo**. Compare **First score** and **Rewrite**. The same marimba plays the low bells and chimes in both four-bar openings. Select **Marimbaba** to draw a melody at two tempos, **11 chapters** to compare tap timing, or **Clock** to hear two readings of the same pattern. Choose any instrument in **Diagram** to follow its signal path. In **Catalogue**, choose a `/pop/` folder to find the song’s source under its working name.

With headphones, try **Left to right** under **Keys or code**. Each tap uses a different pair of the browser’s ear filters. **Whistlegraph** sends two marks through the gesture reader and plays the resulting pitches on one synthesized vowel. **Menu Band** models a room microphone with a delayed copy of eight strikes. Under **Studio mix**, a deliberately inverted vocal cancels when you sum the channels. These are listening exercises. The previews use peak alignment and short fades. The paper compares the voice before those changes.

[![A sound travels between AC instruments, the studio and the radio. Each arrow names what travels.](connections.svg)](connections.svg)

## Across AC

Follow the object named in the middle column. A score can be played at another tempo. A take fixes a performance. A master keeps the mix. Each needs a different test.

| Start | What travels | Where it goes |
| --- | --- | --- |
| [Whistlegraph](../papers/arxiv-whistlegraph/whistlegraph.tex) | A mark times a syllable. In the digital score, a turn of at least 30° can begin another gesture within it. | [Gesture rules](../aesel/media/whistlegraph/format.mjs) → [pitch plan](bin/whistlegraph-plan.mjs) → [sung line](bin/whistlegraph-sing.py). The original drawn score can also be performed by hand. |
| [marimbagraph](../system/public/aesthetic.computer/disks/marimbagraph.mjs) | The other direction. The 50 melody cells of Marimbaba become 49 marks and a lifted pen. Each note’s envelope sets pressure and speed. | [Play the drawing](https://aesthetic.computer/marimbagraph) · [Render a still or movie](marimba/bin/render-whistlegraph.mjs) · [Whistlegraph recorder](../system/public/aesthetic.computer/disks/whistlegraph-recorder.mjs) |
| [notepat](../system/public/aesthetic.computer/disks/notepat.mjs) | Keys, pads and MIDI set pitch and duration. The instrument can use a synth, GM bank or painted sample. | [Controls](../system/public/aesthetic.computer/lib/notepat-controls.mjs) · [GM bridge](../system/public/aesthetic.computer/lib/notepat-gm-bridge.mjs) · [remote](../system/public/aesthetic.computer/disks/notepat-remote.mjs) |
| [Piece API](../system/public/aesthetic.computer/lib/disk.mjs) | Piece events and beat updates reach the browser audio engine. The output level and waveform can drive the picture. | [BIOS](../system/public/aesthetic.computer/bios.mjs) → [speaker worklet](../system/public/aesthetic.computer/lib/speaker.mjs) → [synth](../system/public/aesthetic.computer/lib/sound/synth.mjs) |
| [Interface sounds](../system/public/aesthetic.computer/lib/sound/ui-hrtf.mjs) | The browser places interface sounds with short filters drawn from the same KEMAR measurements as the six-seat studio print. | [Native impulse responses](../fedac/native/tools/hrir/) · [Output waveform](../system/public/aesthetic.computer/lib/output-waveform.mjs) · [Onboarding loop](../system/public/aesthetic.computer/lib/onboarding-audio.mjs) |
| [KidLisp](../system/public/aesthetic.computer/lib/kidlisp.mjs) | Pluck, bell, sub, flute, hat and voice call into AC audio. Mic and speaker signals return to the drawing. | [Language](../kidlisp/) · [synthesis](../system/public/aesthetic.computer/lib/sound/) |
| [Microphone](../system/public/aesthetic.computer/lib/microphone.mjs) | A recording, its pitch, or its envelope. Each piece chooses how much to keep. | [amp](https://aesthetic.computer/amp) monitors input. [whistle](https://aesthetic.computer/whistle) plays a contour back on sines. [baktok](https://aesthetic.computer/baktok) reverses speech. |
| [stample](../system/public/aesthetic.computer/disks/stample.mjs) | Three sample values fit in a pixel. Keep the sample length to exclude the last row’s padding. | [RGB converter](../system/public/aesthetic.computer/lib/pixel-sample.mjs) → stample, notepat or [Clock](../system/public/aesthetic.computer/disks/clock.mjs). A painting or KidLisp image can be a source. |
| [tracker](https://aesthetic.computer/tracker) | Pitches on a grid, individual tones, chords and drum hits form different ways to enter music. | [melody](https://aesthetic.computer/melody) · [chord](https://aesthetic.computer/chord) · [tone](https://aesthetic.computer/tone) · [bleep](https://aesthetic.computer/bleep) · [beat](https://aesthetic.computer/beat) · [drumkit](https://aesthetic.computer/drumkit) |
| [Clock](../system/public/aesthetic.computer/disks/clock.mjs) | A text pattern becomes timed notes through the shared [melody parser](../system/public/aesthetic.computer/lib/melody-parser.mjs). | [Offline scheduler](teknull/bin/clock-offline-scheduler.mjs) → [24-second radio excerpt](radio/clock.mjs). Speech and live mutation stay in the player. |
| [song](https://aesthetic.computer/song) | A pitch can carry a word or a syllable. Guided play and a singing character read different scores. | [sing](https://aesthetic.computer/sing) · [folk melodies](../papers/arxiv-folk-songs/folk-songs.tex) · [notepat charts](../papers/notepat-charts/) |
| [Tape](../system/public/aesthetic.computer/lib/canvas-tape.mjs) | Canvas frames and a soundtrack share a timeline. The mic is optional. | [Soundtrack timing](../system/public/aesthetic.computer/lib/sound-on-film.mjs) → [tapes](https://aesthetic.computer/tapes) → [replay](https://aesthetic.computer/replay) by `!code` |
| [Menu Band](../slab/menuband/) | Desktop keys and MIDI become recorded stems and `notes.mid` on the Mac. The [Windows port](../slab/menuband-win/README.md) puts the keyboard on the taskbar. | [Beat alignment](menuband/bin/take-quantize.py) → [arrangement](menuband/bin/take-arrange.py). [Conduct](../slab/menuband/bin/conduct.mjs) runs a shared stage score. |
| [Apple Watch](../apple/watch/AestheticWatch.swift) | The watch opens on notepat. Its [bundled scores](../apple/watch/watch-scores.mjs) and radio share the offline Clock scheduler. The watch reader accepts fewer oscillator types. | [Synth](../apple/watch/WatchSynth.m) · [Songs](../apple/watch/Song.swift) · [Clock](../apple/watch/NetworkClock.swift) · [Comparison](../papers/arxiv-ac-sound/measurements.json) |
| [TrackDrum](../slab/tracktramp/README.md) | Position, pressure and resting fingers shape a membrane on [Mac](../slab/menuband-trackpad/), [phone](../apple/trackdrum/Sources/TrackDrumPerformer.swift) and [AC Native](../fedac/native/pieces/notepat.mjs). The [watch version](../apple/watch/TrackDrum.swift) is shelved. | The [browser drum](../system/public/aesthetic.computer/disks/trackdrum.mjs) sounds local taps or remote strikes. The watch in Rax is a separate instrument. |
| [AC Native](../fedac/native/src/audio.c) | The native synth, SoundFont bank and USB MIDI play without the browser speaker. A shared time cue starts each seat’s part. | [GM](../fedac/native/src/gm_synth.c) · [DJ](../fedac/native/pieces/dj.mjs) · [spatial rehearsal](../fedac/native/pieces/spatial-rehearsal.mjs) · [room print](../fedac/native/tools/notespatial-native-render.mjs) |
| [Ableton Live](../ac-m4l/README.md) | Max for Live embeds notepat or relays events. The VST3 source has a separate WebView audio bridge. | [Device sources](../ac-m4l/) · [VST3 prototype](../ac-vst/source/acnotepat.cpp) · [metronome](https://aesthetic.computer/metronome) |
| [Game signals](../ac-m4l/README.md) | Oskiewar events map to MIDI notes 36–56 in Live. The musician puts a sound on each pad. | [Drum Rack](../ac-m4l/build-game-signals-rack.py) · [notenom](https://aesthetic.computer/notenom) turns a scale or chord into a game rule. [notepat TV](../system/public/aesthetic.computer/disks/notepat-tv.mjs) displays the last remote note. |
| [Strudel](../ac-strudel/README.md) | A translator carries the lead of [Marimbaba](marimba/marimbaba.np) into two editable patterns. | [56 BPM](../ac-strudel/marimbaba.strudel) · [84 BPM](../ac-strudel/marimbaba-orbit.strudel) · [play Orbit](https://pat.aesthetic.computer/marimbaba-orbit) |
| [AesthetiVox](../system/public/aesthetic.computer/lib/aesthetivox-worker.mjs) | Speech is analyzed and a syllable gets a pitch and length. Sources include generated phones, authorized takes and recorded voices. | [Prompt glyphs](../system/public/aesthetic.computer/lib/aesthetivox.mjs) · [live C singer](../live/) · [offline singing](../spinging/) · [vocal editing](../sylla-wizard/) |
| [Take editors](../wave-wizard/Sources/WaveWizard/AlignmentView.swift) | Wave Wizard fits words to a tune. [Narrator](../narrator-wizard/README.md) records line by line. [Sylla](../sylla-wizard/Sources/SyllaWizard/main.swift) marks boundaries. | [Chart](../chart-wizard/Sources/ChartWizard/ChartModel.swift) writes beat edits alongside the source. [Juke Wizard](../juke-wizard/Sources/JukeWizard/Model.swift) keeps ratings and timed comments beside the track. |
| [Rax](../rax/) | Movement and interface sounds, a speaking and singing drone, voice chat and room radio share a spatial scene. The listener can focus on a source. | [Sound sight](../rax/sound-sight.mjs) · [voice](../rax/voice.mjs) · [voice tape](../rax/voice-tape.mjs) · [radio field](../rax/radio-field.mjs) · [offline sounds](raxsfx/) |
| [Playback](../system/public/aesthetic.computer/disks/pop/README.md) | Public manifests describe audio, credits, art and optional sections. A wrapper and sections give a track its own piece. | [music](https://aesthetic.computer/music) shuffles the catalogue. [juke](https://aesthetic.computer/juke) also offers a signed-in personal library. [iPhone](../apple/aesthetic.computer/PopPlayer.swift) handles background playback. |
| [Turntable](../system/public/aesthetic.computer/disks/dj.mjs) | Scratch a dropped track on desktop or play prepared media on the [native deck](../fedac/native/pieces/dj.mjs). | [Collect a DJ set](bin/dj-usb-collect.sh) · [play](https://aesthetic.computer/play) opens a track or URL. [audio](https://aesthetic.computer/audio) has a waveform and subtitles. [synthtape](../system/public/aesthetic.computer/disks/synthtape.mjs) scrubs a synthetic loop. |
| [Broadcast](radio/README.md) | A station mixes prepared music and spoken links on one clock. Other productions turn text into readings or a web page into a broadcast. | [Rax Radio](../system/public/aesthetic.computer/disks/rax-radio.mjs) · [podcast](../marketing/podcast/) · [Klokkentales](../marketing/klokkentales/) · [TV](../toolchain/tv/) |

## Working in /pop

- **Write.** [Compare bare beds](bin/render-composition-beds.mjs) and choose one before arranging it. Bring in [MIDI](bin/midi_to_np.py), [MusicXML](bin/musicxml_to_np.py), [an OS score](bin/os_to_np.py) or [the rhythm of a take](bin/audio-to-rhythm.mjs). [Counterpoint](lib/counterpoint.mjs), [necklaces](lib/necklace.mjs) and [spatial rhythm](lib/necklace-space.mjs) give the score constraints.
- **Play.** [The menu](lib/menu.mjs) loads supersaw, sinepower, skrill, hoover, zitar and marimba. Its effects loader includes wobble, bitcrush, flange, ringmod, vocoder and the mastering stage softclip. The vocoder needs a second signal. The listening map uses the spoken “hello” to shape the supersaw. Other entries point into scores, scales, percussion, textures, modulation, voice, analysis and sample libraries.
- **Sing.** [Request a take](REQUEST-FOR-AUDIO.md) or use an authorized [voice](VOICE.md). [Align](bin/mfa-align.mjs) → correct by ear → [hold vowels](bin/vowel-hold.py) → [set pitch](bin/pitchsnap_world.py) → [check words against the beat](bin/lyricline.mjs). The [singing study](study/aesthetivox/README.md) covers the limits.
- **Render.** [The build driver](bin/pop.mjs) discovers `*.song.json`. Its three Marimba manifests cover two C builds and one separate vocal recipe. Most work uses its own Node, C, Python or shell entry point. [A C score reader](lib/c/ac_bake.h) and [material effects](lib/material.mjs) are reusable parts.
- **Listen back.** [Place stems around a head](bin/spatial-master.mjs) or mix directly to stereo. Compare to the [mastering targets](MASTERING.md), [audit the file](bin/master-audit.mjs) and [compare structure](study/compare.py). [Media backups](ASSETS.md) keep takes and finished prints separate from code.
- **Deliver.** [Record metadata](releases/README.md), [project the public fields](bin/publish-release-records.mjs) and check [release status](RELEASES.md) separately. A DDEX draft is an evaluation file. Preparing a packet never confirms store delivery. Public tracks, distributor submissions, private listening copies and physical editions have different inventories.

```sh
node pop/bin/play.mjs --notes "C5 E5*2" --instrument marimba --out /tmp/ac-sound.wav
node pop/bin/necklace.mjs son rumba --morph
node pop/bin/pop.mjs list
```

[AC Musicking](MUSICKING.md) traces the netlabel workflow. For the vocal research, follow the [first speech experiments](SPEECH-TO-SINGING.md), [second approach](SPEECH-TO-SINGING-V2.md) and [pitch correction comparison](AUTOTUNE-ALGORITHMS.md). The [research plan](RESEARCH-DIRECTION.md) and [menu wishlist](MENU-WISHLIST.md) include proposals.

## Directory index

The tables cover every non-hidden top-level folder in `pop/` on 15 December 2026. A row names a source or a working area. For publication status use the [ledger](RELEASES.md) and [public catalogue](../system/public/pop.aesthetic.computer/releases/catalog.json). The catalogue contains 17 entries, including two marked `ac`. The three full release records are a separate set. Use `--strict` with the builder to require even the in-progress sources named in this survey. Without it, the map labels absent local work and keeps the saved musical comparisons playable.

### Tools and research

| Folder | Feature | Start here |
| --- | --- | --- |
| [bin](bin/) | Shared commands for composition, voice, rendering, review and delivery | [Audition notes](bin/play.mjs) |
| [lib](lib/) | Reusable rhythm, counterpoint, sound, metering, mastering and video code | [Menu](lib/menu.mjs) |
| [dsp](dsp/) | C compressors and an EQ reference for the mix bus | [Processor guide](dsp/README.md) |
| [demos](demos/) | Examples of effects, analysis and musical structure | [Audition page](demos.html) |
| [voice](voice/) | Diphone speech research and Pink Trombone experiments with sustained vowels | [Voice study](voice/README.md) |
| [study](study/) | Measure a finished master, find sections and estimate instrumentation and key | [Analysis](study/study.py) |
| [stem-to-score-mapper](stem-to-score-mapper/) | Estimate notes, attacks and a beat grid from aligned stems. Check against the take. | [Local prototype](stem-to-score-mapper/README.md) |
| [samples](samples/) | Index source material, chops, loops and stems. Reference access grants no release rights. | [Sample index](samples/README.md) |
| [references](references/) | Rules for private reference material | [Boundary](references/README.md) |
| [tests](tests/) | Library selection, Juke cache checks, map coverage and sound comparisons | [Library](tests/pop-library.test.mjs) · [Map](tests/feature-map.test.mjs) |
| [synctest](synctest/) | Alternating and simultaneous clicks expose timing differences between speakers | [Stereo test](synctest/bin/render-sync-beat.mjs) |
| [out](out/) | Local listening index, review files and draft packets. Treat generated paths as private. | [Index builder](bin/pop-library.mjs) |

### Instruments and performance

| Folder | Feature | Start here |
| --- | --- | --- |
| [accordion](accordion/) | Air drives a modeled free reed | [C model](accordion/c/accordion.c) |
| [bell](bell/) | Solve a shell’s vibration, then reuse the strike across arrangements | [Bell voice](lib/bell.mjs) |
| [guitar](guitar/) | A physical model of six strummed strings | [C model](guitar/c/strum.c) |
| [explosion](explosion/) | Simulate a transient and its surroundings for sound design | [Renderer](explosion/bin/explode.mjs) |
| [novelizer](novelizer/) | Test experimental tonal and percussion voices against common phrases | [Two batches](novelizer/REPORT.md) |
| [raxsfx](raxsfx/) | Render movement cues and spoken or sung phrases from Rax into mono WAVs | [Working adapter](raxsfx/index.mjs) |
| [realtime](realtime/) | CoreAudio prototype swaps a queued measure on a bar line and falls back locally | [Three clocks](REALTIME-COMPOSITION.md) |
| [menuband](menuband/) | Quantize desktop takes, arrange stems, rehearse waltzes, variations and jingles | [Take editor](menuband/bin/take-quantize.py) |
| [notespatial](notespatial/) | Six-seat suite, binaural release edit and a separate club arrangement of two chapters | [Room print](notespatial/README.md) |
| [eightgigabytes](eightgigabytes/) | The MacNeoPolitan ballad as a single and a live singer with captions | [Stage version](eightgigabytes/live/README.md) |
| [moonbattle](moonbattle/) | Five themes change with lunar phase | [Score](moonbattle/bin/moonbattle.mjs) |
| [hum](hum/) | A sixteen-note melody tests the request-for-audio workflow | [Take exercise](hum/README.md) |

### Scores and arrangements

| Folder | Feature | Start here |
| --- | --- | --- |
| [big-pictures](big-pictures/) | Turn project ideas into rap, then follow Amazing Grace through hymn and dance arrangements | [Format](big-pictures/README.md) |
| [dance](dance/) | Trance themes, supersaw leads, sidechain, build and drop. Includes trancepenta and trancenwaltz. | [Synths](dance/synths/) |
| [chillwave](chillwave/) | Ocean noise, filter sweeps and a bell lead under helpabeach | [Bed](chillwave/bin/render.mjs) |
| [jungle](jungle/) | Synthesized breaks, dub bass and space for a live MC | [Grooves](jungle/README.md) |
| [hippyhayzard](hippyhayzard/) | Chorale harmony, high-speed bass voices and a sung lead | [Voices](hippyhayzard/synths/) |
| [booch](booch/) | Move between swinging boom-bap and sparse percussion | [Bed](booch/bin/render.mjs) |
| [hopehop](hopehop/) | Shuffle, walking bass, flute and formant chops | [C arrangement](hopehop/c/hopehop.c) |
| [emotrib](emotrib/) | A bell and piano motif over a gliding trap bass | [C arrangement](emotrib/c/emotrib.c) |
| [emotribtranse](emotribtranse/) | Keep that motif, change the drums and add marimba echoes | [C arrangement](emotribtranse/c/emotribtranse.c) |
| [gecs](gecs/) | Rap verses and an octave lift in a hyperpop score | [Syllable score](gecs/gecs.np) |
| [maytrax](maytrax/) | Breakbeat techno, acid and orchestral accents. Includes Femrag++. | [Renderer](maytrax/bin/render-femrag-plusplus.mjs) |
| [marimba](marimba/) | Modal mallets, Marimbaba, the Flutterbap family and the Fluttabap360 C build | [Lullaby score](marimba/marimbaba.np) |
| [momboba](momboba/) | Extend Marimbaba into a long nocturne and a chorale remix | [Score builder](momboba/bin/build-score.mjs) |
| [gradus](gradus/) | Two independent voices, note against note in D Dorian | [Composer](gradus/bin/compose.mjs) |
| [minitek](minitek/) | Nine techno studies include rhythm geometry and dub | [Engines](minitek/c/) |
| [bracelet](bracelet/) | Place each pulse around the listener and hear a rhythm reflected | [Binaural score](bracelet/c/bracelet.c) |
| [teknull](teknull/) | Clock patterns, orchestral layers, canon and moving binaural sources | [Taksmukkeklokken](teknull/TAKSMUKKEKLOKKEN.md) |
| [wattajetta](wattajetta/) | Water and stone textures, separate club edits and an event-driven C engine | [Cutie driver](wattajetta/c/run-cutie.mjs) |
| [gundrum](gundrum/) | A fugue, Gundrumbasic and the 12/8 gunrunmicro arrangement. Its Rax edit adds movement sounds and a singing watch. | [Working score](gundrum/bin/gunrunmicro.mjs) |
| [tombomb](tombomb/) | Struck and rubbed toms carry the melody and a variable tempo | [Renderer](tombomb/bin/tombomb.mjs) |
| [hellsine](hellsine/) | Start with a sine-only orchestra and shape the kick by saturation | [C engine](hellsine/c/hellsine.c) |
| [sleephellsine](sleephellsine/) | Stretch the Hellsine material into a 15-minute sleep mix | [Score](sleephellsine/bin/gen-score.mjs) |
| [nullabye](nullabye/) | Cancel paired noise streams and use EQ to reveal notes. Includes Special Sign. | [Noise engine](nullabye/c/nullnoise.c) |
| [cutezen](cutezen/) | Reuse the Nullabye noise engine for meditation variations | [First render](cutezen/bin/render-cutezen.mjs) |
| [novelette](novelette/) | Build a piece exclusively from the Novelizer experiments | [C score](novelette/c/novelette.c) |
| [goatshard](goatshard/) | A two-mass vocal model answers glassy FM and bowed percussion | [C score](goatshard/c/goatshard.c) |
| [americomputadora](americomputadora/) | A chopped vocal hook becomes bubblegum pop | [Arrangement](americomputadora/bin/render.mjs) |
| [boombaboom](boombaboom/) | Fit a voiced rhythmic chant to a techno score | [Score](boombaboom/bin/gen-score.mjs) |
| [afternoon-study](afternoon-study/) | Reuse voice banks and piano across morning, afternoon and nighttime studies | [Variants](afternoon-study/README.md) |
| [blackboard](blackboard/) | Turn a lecture passage into a pitched performance | [Vocal score](blackboard/bin/score.mjs) |
| [frothyscreama](frothyscreama/) | Alternate delicate guitar writing with dense ensemble and a held scream | [Arrangement](frothyscreama/bin/render-frothyscreama.mjs) |
| [not-a-bricker](not-a-bricker/) | Repeat and compress a lyric against a sine invention | [Invention](not-a-bricker/bin/sine-invention.py) |

### Takes and remixes

| Folder | Feature | Start here |
| --- | --- | --- |
| [imab](imab/) | The Butterfly Cosplayer material moves into a club mix with word timing and vocal review | [Hit builder](imab/bin/hitbaker.mjs) |
| [loner](loner/) | Camille Klein’s Loner becomes a club arrangement in three passes | [Arrangement critique](../papers/arxiv-loner-arrangement-critique/) |
| [factory](factory/) | Cut and rearrange the Factory whistlegraph against a new backing | [Remix](factory/README.md) |
| [season](season/) | Arrange the call and response of the Season chant | [Remix](season/bin/render.mjs) |
| [cult](cult/) | Test vocal flow, guitar and mix changes on the Cult whistlegraph | [Guitar critique](cult/GUITAR-CRITIQUE.md) |
| [cornerfive](cornerfive/) | Synchronize the Five in the Corner performance to a new arrangement | [Score](cornerfive/bin/cornerfive.mjs) |
| [heartshard](heartshard/) | Lay the What’s Inside Your Heart round over the Goatshard engine | [Vocal map](heartshard/VOCAL-MAP.md) |
| [flwe](flwe/) | Prepare Flower Eater takes for an emo-rock arrangement | [Take study](flwe/README.md) |
| [xpld](xpld/) | Prepare Explody Head performances for a pop arrangement | [Take study](xpld/README.md) |
| [aesthetina](aesthetina/) | Treat a keyboard like an ocarina, then place its parts in space | [Arrangement](aesthetina/ARRANGEMENT.md) |
| [sailor-song](sailor-song/) | Separate and rejoin voice and guitar, review word boundaries and hold vowels over cuts | [Edit sequence](sailor-song/README.md) |
| [jade-bonfires](jade-bonfires/) | Derive a short remix from a Menu Band take’s MIDI | [Remix](jade-bonfires/bin/remix.py) |
| [blaabaand](blaabaand/) | Align multitrack tape to a beat grid before arranging it in C | [Local grid](blaabaand/bin/grid.py) |
| [yc-2018](yc-2018/) | Resing a spoken introduction over house music with captions on the beat | [Beat captions](yc-2018/bin/beatcaps.mjs) |

### Release, listening and pictures

| Folder | Feature | Start here |
| --- | --- | --- |
| [releases](releases/) | Structured release records, public projection and test DDEX packets | [Record format](releases/README.md) |
| [artist](artist/) | Whistlegraph Dot Org artist identity and image materials | [Art direction](artist/whistlegraph-dot-org/ARTIST.md) |
| [physical](physical/) | Sequence and prepare the nine-track Pixsies CD and cassette | [Mastering and kits](physical/README.md) |
| [radio](radio/) | Prepare tracks, DJ speech and Clock excerpts, serve synchronized MP3 frames and mix guest stations | [Station](radio/README.md) |
| [viz](viz/) | Loudness visualization and word-timed vertical video | [Lyric reel](viz/lyric-reel.py) |
| [slippy-fish](slippy-fish/) | Render cover art from the AC fish piece for an Oskie single | [Cover renderer](slippy-fish/bin/render.mjs) |
| [gunbunnies](gunbunnies/) | Felt-diorama short films associated with the music | [Storyboard](gunbunnies/README.md) |

## What the directories leave out

The paths below describe a studio checkout. The [four-bar replay](../papers/arxiv-ac-sound/opening.mjs) and [listening map](bin/feature-map.mjs) also run without the local baker, arranger or C renderer.

A title can have more than one print. The release ledger records a v3 candidate for *gunrunmicro*. The working tree also has the shorter edit and a Rax arrangement. The latter’s custom sung line needs its own bake. Keep its source, phonemes and exact master settings with any chosen print.

| Stage of the Rax edit | What changes hands |
| --- | --- |
| [Wrist score](../rax/drone-sfx.mjs) → [voice baker](raxsfx/bin/bake.mjs) | The same phones, pitches and lengths pass through AesthetiVox. [raxsfx](raxsfx/index.mjs) supplies the resulting WAVs to the arrangement. Some movement effects use new offline implementations. |
| [Arrangement](gundrum/bin/gunrunmicro.mjs) → [score writer](gundrum/c/bake.mjs) | JavaScript places the events, sets the feel and gathers the sample bank. [The opening](../papers/arxiv-ac-sound/opening.json) keeps both bell parts and the first version’s six sung cues. With the release edit selected, `GUNDRUM_RAX=v1` names that first version and `GUNDRUM_RAX=1` selects the [rewrite](gundrum/bin/gunrunmicro-rax.mjs). |
| [C renderer](gundrum/c/render.mjs) ↔ [JS reference](gundrum/bin/gunrunmicro-js.mjs) | On this checkout the default engine is C. `GUNDRUM_ENGINE=js` selects the reference. [Compare](gundrum/c/compare.mjs) checks the preview and stems. The paper’s voice comparison stops before these engines. |
| [Stem placement](bin/spatial-master.mjs) → [master audit](bin/master-audit.mjs) | The spatial pass has a separate [C option](lib/c/spatial.c). Compare the same score and samples before drawing conclusions about render speed or mix differences. |

The second studio score matches the map’s rewrite on 15 low-bell and 18 chime events in the opening. The test checks positions and pitches. Edits outside these bars can change the arranger’s file digest while the opening still matches. To check another render with the same arranger, run `node papers/arxiv-ac-sound/opening.mjs --replay --verify-rewrite <score.json>`. To test the map without changing the page, run `node --test pop/tests/feature-map.test.mjs`.

The [research platter](https://papers.aesthetic.computer/platter.html) includes composition (local), [rhythm](../papers/rhythm-platter/), [bass](../papers/bass-platter/), [chamber music](../papers/chamber-platter/) and [laptop performance](../papers/laptop-platter/). [Source and measurements](../papers/arxiv-ac-sound/README.md) document which connections were tested.
