# butterfly cosplayer pop! — DistroKid upload set

Delivery file for the English single (@jeffrey 2026-12-04: "cut our final english
distrokid pop master"):

**Status 2026-12-07: SUBMITTED** (DistroKid uuid `CC93FCF5-2FE6-44E9-94B09A7433020CAE`, release date
2026-12-07, "Hooray, your music is on its way!"). @jeffrey: "lets do the distrokid release now".
v47 is the release master, uploaded as `butterfly cosplayer pop - Whistlegraph Dot Org.flac`
("use our master!"; DistroKid's Mixea step answered "Use my originals", $0).
The cover is the remastered paper score (`cover.jpg`).

- Master: **v47, the release candidate** (2026-12-06; `IMAB_NAME=imab-words-0 node
  pop/imab/bin/hitbaker.mjs --reveal --words 0`; local copies in `pop/imab/out/versions/`,
  git-ignored). The DistroKid WAV in this folder is v47 (48 kHz, 24-bit). It is not in git. The
  v3 cut that was here before is `out/versions/imab-v3.wav`. v31 (2026-12-05) was the candidate
  before; `--no-pop` still bakes v10's mix, and the study behind the pop mix is
  `pop/imab/bin/mixstudy.py`.
- Cover: `cover.jpg`, the paper score "Butterfly Cosplayer [IMAB]", remastered (@jeffrey
  2026-12-07: "i like my cover", "the true remaster"). 3000×3000 RGB JPEG. The source is a frame of
  the whistlegraph video (`pop/imab/cover/refs/score-original.jpg`, about 600 px of real detail);
  the remaster is a gpt-image-2.6-sunburst edit (`pop/imab/cover/remaster.illy.txt`) that keeps the
  drawings, the lettering, the colours and the top strip (red marker, his two motion-blurred
  fingers) and sharpens the rest. On top of it, the stroke each drawing adds to the one before is
  inked hot pink (a flat, fully saturated magenta, brightened for contrast against the black) and the rest stays black (@jeffrey 2026-12-07, picking the magenta sheet: "definitely
  the last one newstroke contact sheet no. 1 is my fav"); `pop/imab/cover/bin/new-stroke.py` makes it
  from `cover/gens/remaster-gptimage.png` (`cover/gens/newstroke-hot-3000.jpg`). The form's artwork question asks whether it is *mostly*
  AI-generated content; it is answered No (@jeffrey 2026-12-07: "i dont think we need to say ai
  artwork"), since the drawings, lettering, layout and props are his photo and the model only
  cleaned and enlarged it. A cool recolour and the neon floor-butterfly grades were the other
  candidates (`~/Desktop/imab choices/covers/` on blueberry).
- Upload file: `butterfly cosplayer pop - Whistlegraph Dot Org.flac`, next to the WAV of the same name
  (44.1 kHz, 16-bit, dithered from the v47 WAV; −9.7 LUFS). Both were renamed from "i'm a butterfly -
  Whistlegraph Dot Org" on 2026-12-07.
- Material: cd, as v47 bakes. A batch of the other materials (none, vinyl, vinyl-sharp, tape;
  `hitbaker.mjs --material NAME`, `pop/imab/out/imab-v47-material-*.wav`) was compared first; cd
  kept the most air for Spotify's lossy, normalized playback (@jeffrey: "do it").

Suggested release fields:

- Artist: Whistlegraph Dot Org
- Title: **butterfly cosplayer pop!** (@jeffrey 2026-12-07, after trying "i'm a butterfly",
  "butterfly cosplayer" and "imab utterfly"; lowercase, so tick "preserve non-standard
  capitalization" if the form asks)
- Featured artist: none. DistroKid only sends a featured artist when it is shown in the title
  ("No, don't show any other artists in song title" disables the field, so it is never
  submitted), and @jeffrey did not want "(feat. …)" in the title. A collaboration artist
  ("Whistlegraph Dot Org & Aesthetic Dot Computer") would put the link in the byline, but it
  skips DistroKid's profile mapping, so he chose the single artist, mapped ("You're all set") on
  Spotify, Apple Music and YouTube Music.
- Credits on the form: performer (Singing & vocals) and producer, both under his real name
- Song AI question: Yes → Part of the audio → Vocals, for the Pruttivox ad-libs (an ElevenLabs
  clone of Prutti's voice) (@jeffrey 2026-12-07: "yes for pruttivox"). Lyrics and music: not
  AI. Upload the v47 master as it is ("dont rebake … use our master!").
- Genre: Electronic, subgenre Indie Dance / Nu Disco (DistroKid requires one); secondary Dance
- Label: Aesthetic Dot Computer · language English · not explicit · price $0.99 · no paid extras
- Release year: 2026
- Songwriter/rights fields and the attestations: @jeffrey fills and ticks these himself.

Credits to carry (liner notes, Bandcamp, the AC page):

- Voice, piano, composition: Whistlegraph Dot Org (Jeffrey Scudder).
- Choir: six whistlegraph.org takes of the butterfly cosplayer whistlegraph (Camille Klein,
  Alex Freundlich and friends), aligned and arranged into SATB.
- Ad-libs: **Pruttivox**, a synthetic voice of Prutti, used with his OK (never an
  endorsement); the girl's lines: Fia, her own takes, tuned by `pop/imab/bin/syllablevox.py`
  (earlier versions used an ElevenLabs library voice, Laura, made younger). The ElevenLabs stamp
  is no longer in the mix.
- Rock kit: DrumGizmo (CC BY 4.0) — attribution required.
- CC0 samples: Notre-Dame de Paris bells (Mxsmanic, Freesound 139109, 139110); C harmonica
  (Sadiquecat, Freesound 792605); Meta Piano upright (Meta-open-sound); Salamander grand
  (Alexander Holm).

Master QC (the v47 WAV here): 2:00.100, −9.7 LUFS integrated, 6.9 LU loudness range,
−2.3 dBTP peak. Mono fold: −13.9 LUFS, −2.4 dBTP. sha256 `5a9d014358b095ef…`.
(Before: v3 1:59.000, −10.6 LUFS, 7.5 LU, −2.6 dBTP, sha256 `bab6ce3e4c18f5bc…`; v10 1:59.2,
−10.6 LUFS, 7.3 LU, −2.6 dBTP; v31 1:59.2, −9.7 LUFS, 9.2 LU, −2.1 dBTP.)

Other languages bake from the same score: `--lang da` (jeg er sommerfugl), `--lang es`
(soy mariposa); check each with `node pop/imab/bin/hearing.mjs <lang>`.
