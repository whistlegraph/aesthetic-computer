# @oskie on RAX RADIO

Broadcast-safe notes. No contact details, home or school names, or private
messages are included. Items marked *(unsure)* need @jeffrey's confirmation
before they go on air.

## Timeline

- **2025-03-18**: `wipppps` starts as an AC piece, "Visualizations for
  `wipppps` musical tracks." (`system/public/aesthetic.computer/disks/neo-wipppps.mjs:1`)
- **2025-03-25**: First "wipppps wip" commit. (`1f04b3343b`)
- **2025-06-25 to 06-29**: The piece becomes `wipppps.world`, with `nolabel`,
  `nohud`, `nogap` and a logo. (`fcb9e99185`, `ce5fc1a7be`, `953084adcb`,
  `617db09655`; redirect in `system/netlify.toml`)
- **2025-07-12**: `zzzwap.mjs`, an A* pathfinding visual "for the wipppps
  zzzzwap track." (`system/public/aesthetic.computer/disks/zzzwap.mjs:1`)
  The main piece opens with the comment `// Oskie - zzzZWAP` and reads the
  tracks, clips, notes and locators of an Ableton set to draw in time with
  the music. (`system/public/aesthetic.computer/disks/wipppps.mjs`)
- **2026-01-30**: kidlisp.com gets a jukebox of the eight wipppps tracks,
  each credited "oskie," with the wipppps cover art. (`17d36aeee2`;
  `system/public/kidlisp.com/index.html`)
- **2026-05-28**: `oskie-bounce`, a granular jam built from a phone recording
  Oskie sent (about 101 BPM). (`1384dbb44a`)
- **2026-08-04**: OSKIEWAR, the fighting game, gets an Ableton bridge on its
  first day in the log. (`9ed9013714`, `d327e3868e`)
- **2026-08-08**: Every game signal goes out as MIDI so Oskie can score the
  fight in Ableton while he plays at oskiewar.com. The sample bank that would
  make it the soundtrack for everyone has not been built yet. (`b9b892c65a`;
  memory `project_oskiewar_daw_soundtrack.md`)
- **2026-10-24**: Oskie gets an AC OS boot stick and a one-page brief for his
  ThinkPad 11e. The `oskey` sampler piece lands that day. His own Claude then
  sends back a USB MIDI input patch for the OS. (`29c6049939`, `529d487f29`;
  `papers/arxiv-plork/plork.tex` §4)
- **2026-11-04**: Fashion work starts. Oskie photographs garments, and
  @jeffrey cleans them into Instagram frames. The first was a Yohji Yamamoto
  jacket. (memory `project_oskie_fashion_client.md`)
- **2026-11-19**: `acid`, Oskie's groovebox, enters the OS tree. It has ten
  lanes, six grooves, 60 to 200 BPM and every sound modelled on a Roland
  MC-909, which was his choice. Until that day it lived only in the laptop's
  memory and was lost at every restart. He also heard hits landing late about
  every three seconds, which led to the fix for a ~120 ms display-probe stall.
  (`7dabb07c5b`, `9596d73ce9`, `a4819b0a6f`; `fedac/native/pieces/acid.mjs`)
- **2026-11 (PLOrk paper)**: Of 1,088 commits to the OS between March 1 and
  November 20, 2026, one is by someone else: Oskie's groovebox. The paper
  calls it "the participatory moment so far." (`papers/arxiv-plork/plork.tex`)
- **2026-12-03**: Eight wipppps tracks and "Tokyo 90 BPM" join the RAX RADIO
  rotation. (`b0e72228f1`; `pop/radio/playlist.json`)

## Songs on the station

All are hosted at `assets.aesthetic.computer/oskie/` and credited "Music by
@oskie." In playlist order:

| # | Title | Credit | Known |
|---|---|---|---|
| 1 | zzzZWAP | From wipppps | The track `wipppps.mjs` is named for. It has its own A* pathfinding visual, `zzzwap.mjs` (2025-07-12). |
| 2 | BLuRP | From wipppps | On the kidlisp.com jukebox since 2026-01-30. |
| 3 | GrRr | From wipppps | Same. |
| 4 | HoNK | From wipppps | Same. |
| 5 | KLOnK | From wipppps | Same. |
| 6 | PaFf | From wipppps | Played from `PaFf_master.wav`, the only wipppps file named as a master. |
| 7 | WHoOSh | From wipppps | Same as BLuRP. |
| 8 | Tokyo 90 BPM | Music by @oskie | An M4A, not part of wipppps. Nothing else in the repo describes it. *(unsure: date, origin, whether 90 BPM is its real tempo)* |
| 9 | ARrrGh | From wipppps | Same as BLuRP. |

Every wipppps title is an onomatopoeia with irregular capitals. On air,
treat the capitals as typography and say each title as a sound.

## Prose (in @jeffrey's voice)

Oskie makes music in Ableton. I make computers. In the spring of 2025 I
wanted to see his record, so I wrote a piece that reads his Ableton set
(every clip, every note, every locator) and draws along with it. The record
is called wipppps. The tracks are named for the noises they make: zzzZWAP,
BLuRP, GrRr, HoNK, KLOnK, PaFf, WHoOSh, ARrrGh.

Since then his name keeps turning up in my commit log. When I built a
fighting game I gave it a MIDI port so he could score the fight live from
Ableton. When I put AC OS on a school-surplus ThinkPad, he took the brief and
wrote a groovebox for it, with ten lanes and every sound modelled on the
MC-909. It lived in the laptop's memory and vanished at every restart until
I gave it a place on the drive. He also heard a stutter my tests had missed.

Of more than a thousand commits to the OS this year, one is by someone
else, and it is his. That one commit means the instrument is no longer only
mine.

So now he's on the radio. This is wipppps, plus a track called Tokyo 90 BPM.

## DJ intro lines

1. Here's zzzZWAP by @oskie. It's the first track from wipppps, and an AC
   piece draws pathfinding mazes to it.
2. This is @oskie. Every track on wipppps is named after the sound it makes.
   This one is BLuRP.
3. GrRr, by @oskie. He made it in Ableton, and there's an AC piece that reads
   his whole project file just to draw along with it.
4. Next up is HoNK by @oskie, from wipppps.
5. KLOnK, by @oskie. Before he wrote a line of code for Aesthetic Computer,
   there was this record.
6. This one's PaFf, the master, by @oskie, off wipppps.
7. WHoOSh, by @oskie. He also hooked a fighting game up to Ableton so he
   could score it while he played it.
8. Here's @oskie with Tokyo 90 BPM.
9. ARrrGh, by @oskie. He writes grooveboxes for old ThinkPads too. His runs
   ten lanes and sounds like an MC-909.
10. Of more than a thousand commits to AC OS this year, one is by someone
    else, and it's this guy's. This is @oskie, from wipppps.
11. @oskie heard a stutter in our operating system that my tests missed, so
    listen to him. This is wipppps.
12. That was @oskie. The whole record is wipppps, and you can play it on the
    jukebox at kidlisp.com.

## Unsure

- Whether OSKIEWAR is named after Oskie, and how much of it he made. The
  repo shows the name and the Ableton scoring bridge, nothing more. The intro
  lines say only that he scores it.
- The release date of wipppps. The repo dates are when the AC visual pieces
  were written (from March 2025). The music may be older.
- Anything about Tokyo 90 BPM beyond its title and file.
- Whether "wipppps" is said "whips" or spelled out. Ask Oskie.
- `oskie-bounce` (2026-05-28) is @jeffrey's remix of an Oskie recording. It
  is not on the station.
