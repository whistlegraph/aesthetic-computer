# i'm a butterfly — DistroKid upload set

Delivery file for the English single (@jeffrey 2026-12-04: "cut our final english
distrokid pop master"):

**Status 2026-12-06: release candidate v47.** @jeffrey: "mark this as the release candidate".
The cover is still not chosen.

- Master: **v47, the release candidate** (2026-12-06; `IMAB_NAME=imab-words-0 node
  pop/imab/bin/hitbaker.mjs --reveal --words 0`; local copies in `pop/imab/out/versions/`,
  git-ignored). The DistroKid WAV in this folder is v47 (48 kHz, 24-bit). It is not in git. The
  v3 cut that was here before is `out/versions/imab-v3.wav`. v31 (2026-12-05) was the candidate
  before; `--no-pop` still bakes v10's mix, and the study behind the pop mix is
  `pop/imab/bin/mixstudy.py`.
- Cover: not chosen. The candidates are cyberpunk grades of the finished butterfly drawn on the
  floor, the last frame of the 2021 whistlegraph TikTok 6922582753372392710. They are on
  blueberry in `~/Desktop/imab choices/covers/`. DistroKid wants a 3000×3000 RGB JPEG.

Suggested release fields:

- Artist: Whistlegraph Dot Org
- Title: i'm a butterfly (lowercase; tick "preserve non-standard capitalization")
- Genre: Electronic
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
