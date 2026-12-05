# i'm a butterfly — DistroKid upload set

Delivery file for the English single (@jeffrey 2026-12-04: "cut our final english
distrokid pop master"):

**Status 2026-12-04: not ready to upload.** The master is being re-cut and the cover is not chosen.

- Master: the current candidate is v31, the pop pass of 2026-12-05 (`node pop/imab/bin/hitbaker.mjs --reveal`;
  `--no-pop` bakes v10's mix; the study behind it is `pop/imab/bin/mixstudy.py`; local copies in
  `pop/imab/out/versions/`, git-ignored). The DistroKid WAV in this folder is still the older v3
  cut; re-cut it from the chosen version before uploading. The WAV is not in git.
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
  endorsement); the girl's lines: an ElevenLabs library voice (Laura), made younger; the stamp:
  an ElevenLabs library voice.
- Rock kit: DrumGizmo (CC BY 4.0) — attribution required.
- CC0 samples: Notre-Dame de Paris bells (Mxsmanic, Freesound 139109, 139110); C harmonica
  (Sadiquecat, Freesound 792605); Meta Piano upright (Meta-open-sound); Salamander grand
  (Alexander Holm).

Master QC (the v3 WAV here): 1:59.000, −10.6 LUFS integrated, 7.5 LU loudness range, −2.6 dBTP peak. (v10: 1:59.2, −10.6 LUFS, 7.3 LU, −2.6 dBTP.)
(v31: 1:59.2, −9.7 LUFS, 9.2 LU, −2.1 dBTP; not yet approved by @jeffrey.)
Mono fold: −14.2 LUFS, −2.6 dB peak. sha256 `bab6ce3e4c18f5bc…`.

Other languages bake from the same score: `--lang da` (jeg er sommerfugl), `--lang es`
(soy mariposa); check each with `node pop/imab/bin/hearing.mjs <lang>`.
