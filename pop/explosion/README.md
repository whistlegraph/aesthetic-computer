# explosion

An explosion, simulated and then recorded. No samples, and no shaped noise
standing in for any of it.

- [`../lib/explosion.mjs`](../lib/explosion.mjs): the blast (a solve of the
  gas), the microphone, the mix.
- [`../../rax/smash.mjs`](../../rax/smash.mjs): the world. What the blast
  breaks, how the pieces fly and ring, the fire, the echoes. It uses rax's
  boxes and runs under node, so the same code can run in the game.

```bash
node pop/explosion/bin/explode.mjs            # five scenes, each whole and as wreckage alone
node pop/explosion/bin/explode.mjs --fire     # five with a lot of petrol
node pop/explosion/bin/explode.mjs --chain    # chains: things that explode in turn, on a beat
node pop/explosion/bin/explode.mjs --mic      # the microphone thrown, or swaying
node pop/explosion/bin/explode.mjs --check    # the blast solve against Kinney & Graham
node pop/explosion/bin/explode.mjs --kg 5 --metres 30 --scene yard --name mine --play
```

WAVs and a JSON report of each set go to `out/`.

## Steam piston farter

`node pop/explosion/bin/explode.mjs --piston --play` plays one stroke, a
three-stroke burst, and a long squeeze. Air builds behind the flap until
it lifts, vents and slaps shut. The short hiss follows the escaping air.
Use `--pressure` (0–1, default 0.78) for the push and `--flap` (0–1,
default 0.4) for stiffness. The take is saved to `out/steam-piston-farter.wav`.

`--rail` plays a short metallic pitch dive over the flap. `--rocket` holds a
stream of air past it. Each voice pushes a spring-loaded slug of liquid. The
slug can rebound at the end of its travel, and the flow entrains air pockets
whose size sets their ringing pitch. `--wet` blends in that sound (0–1,
default 0.7). `--viscosity` damps the movement and bubble ringing (0–1,
default 0.6).

The rail rings in a tunnel, the rocket in a hangar, and the piston in a
workshop. Use `--room tunnel|hangar|workshop|dry` to move a voice. Each
space has different reflection times, wall damping and stereo returns.
The renderer leaves 6 dB of sample headroom using one gain for the whole
take, including the tail.

Add `--aftermath` for a lower shell resonance and a loose cover striking a
tray. The impact lofts seven washers. Each one rings at its own pitch and
excites the tray again on every bounce. Use `--tail pipes` for a swinging striker or `--tail grate` for a grate and dripping oil. Both add a descending boom and a stereo rasp that opens after the attack. Try `--rocket --aftermath --play`.

```js
import { explosion } from "../../lib/explosion.mjs";
const { L, R, onset, report } = explosion({ kg: 5, metres: 30, scene: "yard" });
```

`onset` is the sample the shock lands on. The first call takes about seven
seconds (the blast solve); a scene takes two to twenty more.

## What is modelled

| Part | Model |
|---|---|
| blast | The Euler equations in spherical symmetry: 1 kg of TNT's energy in a 10 cm sphere, let go in still air (2,100 cells of 1 cm, MUSCL, HLLC, Heun). Any other charge is the same wave scaled by ∛kg. Past 12 m/kg^⅓ it travels as a weak shock. |
| what breaks | A plate breaks when the reflected pressure bends it past its strength: p = σ·h²/(0.287·a²). That puts a 4 mm window at 2 kPa, 12 mm plywood at 15, a brick wall at 35 and 20 cm of concrete at 140, as the damage tables do. |
| the pieces | Grady's law gives their size from how fast the thing is pulled apart; sizes run from twice that to an eighth, the small ones many. A few thousand are flown and each stands for its share. Dust, chips and gravel from the ground go too. |
| flight | Gravity, drag, the ground, the scene's boxes, what still stands, and each other. A bottle that lands hard breaks there. What the blast only loosened lets go later. |
| ringing | A struck body sounds at its own modes: a free plate's, a bar's, a solid's, or forty of a shell's hundreds. How long the two touch (Hertz, on the patch Zener says takes part) decides which modes are reached. All its modes together get no more than a third of the energy the blow lost. |
| clicks | Each collision is also a click: the piece stopped short, pushing the air (acceleration noise). For small debris this is most of the sound. |
| settling | A flat piece lands on a corner, falls flat and rattles to rest. A disc wobbles round its rim faster and faster until it stops (Euler's disk). |
| air | A fast piece sheds eddies: a whoosh at a fifth of its speed over its width. A holed tyre, can or cylinder vents as a jet (Lighthill's eighth power), sinking as it empties. |
| fire | The fuel as about 4,200 pockets of vapour, each lighting when the flame reaches it and swelling to seven times its volume. The swelling is the sound. |
| chains | A thing may be explosive: set off by a blast, a blow, or a fuse. Each is its own blast and throws again what had landed. |
| the place | 150,000 rays off the scene's boxes are the near echoes; the country round it is a wash that dies away over one to four seconds. |
| the microphone | Hears nothing under 65 Hz and flattens past 128 dB SPL. A 4,000 Pa shock is 166 dB, so the bang is clipped, as every recorded one is. It can be a thing in the scene, thrown by the blast (Doppler, wind across it, its own landings), or stand on a pole each blast shoves. |

Scenes: `greenhouse`, `yard`, `scrapyard`, `street`, `scaffold`, `armoury`
(fuses on a beat: `sceneOptions: { beat, seconds, busy }`), `fireworks`.

## Checked against real recordings

Eleven CC0 recordings from Freesound (demolitions, street explosions, a
cannon, glass, falling debris, a fire blast), compared by where their energy
sits.

| | Real | Before the microphone | Now |
|---|---|---|---|
| The bang, first 0.3 s, under 80 Hz | 2–23 % | 77–88 % | 36–44 % |
| The bang, first 0.3 s, 80 Hz–1 kHz | 60–90 % | under 25 % | 47–72 % |
| Fire, 80 Hz–1 kHz | about 70 % | about 12 % | 73 % |
| Tail | 10 dB in 2–4 s | gone in under 1 s | 10 dB in 1–2 s |
| Breaking glass, over 3 kHz | 80 % and more | about 1 % | about 25 % |

Glass is still duller than a recording of it, and the bang still has more
under 80 Hz than a real one.

## The blast solve, checked

Against Kinney & Graham's fits to measured TNT (1985).

| Scaled distance | Peak | K&G | Off | Positive phase | K&G | Off | Second shock, after |
|---|---|---|---|---|---|---|---|
| 1.5 m/kg^⅓ | 300.5 kPa | 406.1 | −26 % | 0.91 ms | 0.88 | +3 % | 27.1 kPa, 2.5 ms |
| 3 | 67.5 | 82.3 | −18 % | 1.85 | 1.68 | +10 % | 9.6 kPa, 4.0 ms |
| 6 | 20.9 | 21.3 | −2 % | 2.76 | 2.76 | 0 % | 3.2 kPa, 5.4 ms |
| 12 | 7.7 | 7.9 | −3 % | 3.5 | 3.65 | −4 % | 1.1 kPa, 6.7 ms |

Nothing places the second shock: it is the rarefaction falling in on the
centre and bouncing.

## Chosen, not derived

- The weak shock's lengthening is 0.35 of Landau's (fitted to Kinney & Graham).
- A third of a blow's lost energy goes into ringing; a fiftieth of the strain
  a thing broke under rings its pieces.
- A twenty-fifth of a broken thing goes as dust; the charge throws 25 kg of
  ground a kilogram.
- The country's wash: how strong and how long, by kind (`AROUND`).
- A fuse's time. In the armoury they are put on a beat on purpose.
- The microphone's 128 dB and 65 Hz.

Not modelled: wind and temperature bending the path, pieces spinning, rolling
and scraping, the microphone turning as it flies.

## Sources

- Kinney & Graham, *Explosive Shocks in Air* (1985).
- Rigby et al., [the secondary shock](https://link.springer.com/article/10.1007/s00193-024-01208-y) (2024).
- Chadwick, Zheng & James, [Precomputed Acceleration Noise](https://www.cs.cornell.edu/projects/Sound/impact/PrecomputedAccelerationNoise2012.pdf) (2012): modal sound alone is muffled; the click is what small debris sounds like.
- Zener, [plates struck for a short time](https://journals.aps.org/pr/abstract/10.1103/PhysRev.59.669) (1941); Stoelinga & Lutfi, [manner of contact](https://pubs.aip.org/asa/jasa/article/130/2/EL62/957712/Modeling-manner-of-contact-in-the-synthesis-of) (2011).
- Villanueva & Epstein, [Vibrations of Euler's disk](https://doi.org/10.1103/physreve.71.066609) (2005).
- Liu, Dowling et al., [combustion noise](https://hal.science/hal-00811265/document) (2012); Roberts, [fireballs](https://www.icheme.org/media/10224/xv-paper-09.pdf).
- Young, Gee et al., [outdoor shock decay](https://pubs.aip.org/asa/jasa/article/138/3/EL305/680332/Outdoor-measurements-of-spherical-acoustic-shock) (2015).
- Farnell, *Designing Sound* (2010): the noise-and-filter explosion this is not.
