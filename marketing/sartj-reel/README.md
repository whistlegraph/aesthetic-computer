# Self-Actualization Replaces the Journey reel

Vertical 1080×1920 reel / story about Jeffrey's Yale MFA thesis (2013): four
copies of Grand Theft Auto 4 on four PlayStation 3s, one multiplexed
controller, the display fading between them.

```fish
node marketing/sartj-reel/tts.mjs      # Jeffrey PVC narration + exact word times
node marketing/sartj-reel/render.mjs --open
```

`narration.txt` is the script. `render.mjs` holds the scene table: each scene
starts on a spoken phrase and names its source and in-point.

## Sources

All media comes from the project's own archive and lives in ignored `out/src/`:

`https://bin-sc.jas.life/Projects/Self-Actualization%20Replaces%20The%20Journey/`

- `01.island` `02.drive` `03.sunset` `04.etc` `.m4v`: unprocessed gameplay recordings
- `19.The.Journey.mp3` (173 MB, 3 h 16 min): the radio station recording. `journey-bed.mp3` is
  a 70 s speech-free stretch, fetched by byte range:
  `curl -r 45000000-46300000 "$ARCHIVE/19.The.Journey.mp3" -o journey-bed.mp3`
- `06.png` `07.png`: the cart and the installed work
- `08.manual.pdf`: the instruction manual (created 2013-04-22): controller diagrams on the
  front, The Journey's monologue signed "A computer" on the back. `render.mjs` uses two
  300 dpi crops of it, `manual-front-controls.png` and `manual-back-journey.png`:

  ```fish
  cd marketing/sartj-reel/out/src; pdftoppm -r 300 -png 08.manual.pdf manual
  magick manual-1.png -background white -flatten -crop 2550x1434+0+82 +repage manual-front-controls.png
  magick manual-2.png -background white -flatten -crop 982x552+873+518 +repage manual-back-journey.png
  ```
- `readme-sartj.md`: the work's own description and the origin of its title
- `21.summary.jpg`: exhibition text (hardware list: four PS3s, a computer, a video mixer)
- `https://rey-sc.jas.life/selected.html`: 2014 project text and a player's account

- `Self-Actualization Replaces The Journey - Software.gz` (6.2 GB tar): the Linux
  machine's `~/Desktop/Software`. Only `emuclient(.)/config/*.xml` and `macros/*.txt` are
  extracted, to `out/src/software/` (they sit in the first 60 MB of the stream). The rest is
  a GIMX checkout (third-party controller multiplexer), a 16 GB Windows 8 VM image and
  Windows tools; `out/software-listing.txt.gz` lists it all.

Photographs with identifiable people (`15`, `16`, `18`, `20.Norm`) are left out.

## Claims and where they stand

| Narration | Source |
| --- | --- |
| four copies, one controller, slow fades | readme, selected.html |
| four PS3s, a computer, a video mixer, one cart | 21.summary.jpg, 06.png |
| brick wall, canal | the player's account on selected.html |
| The Journey replaced by Self-Actualization FM in an expansion | readme |
| MFA, 2013 | grants/ssrc-just-tech-2026/cv.tex; manual signed "2013 – Jeffrey Alan Scudder" |
| Sculpture Department, first ThinkPad bought to run Linux, Bluetooth controller | Jeffrey, 2026-11-20; the archive shows a Linux home directory and GIMX but names no ThinkPad |
| one controller multiplexed to four consoles | `PS3_LINUX_sixaxis_usb_x4.xml`: four `<controller>` blocks fed by one Sony PLAYSTATION(R)3 Controller |
| a script starts a multiplayer match and invites the other three | `macro.txt` comments: PS3-1 STARTS MULTIPLAYER GAME, INVITES OTHERS, EVERYONE PRESSES X TO START MATCH |
| "In 2012 … I started building" | Jeffrey's opening line; the archive's own files date from March–April 2013 |
