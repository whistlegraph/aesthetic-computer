// raxsfx: Rax's sounds for pop tracks. `bin/bake.mjs` renders them from rax's own code into out/; a track asks
// for one by name here and gets its file, baked first if it is missing.
//
//   import { raxsfx, RAXSFX } from "../../raxsfx/index.mjs";
//   const file = raxsfx("rax-smg-pipe");   // → /…/pop/raxsfx/out/rax-smg-pipe.wav
import { existsSync } from "node:fs";
import { execFileSync } from "node:child_process";
import { resolve, dirname } from "node:path";
import { fileURLToPath } from "node:url";

export const DIR = resolve(dirname(fileURLToPath(import.meta.url)), "out");

// What each is (rax/sfx.mjs and rax/drone-sfx.mjs say where it plays in rax).
export const RAXSFX = {
  "rax-smg": "the automatic's shot: a 1.1 g report and a hiss",
  "rax-smg-pipe": "the arpeggiated SMG: rax steps it 0, 3, 7, 3 semitones a shot (pitch it per note)",
  "rax-smg-grate": "the scattergun's rack, the same way",
  "rax-pistol": "the pistol: 2.6 g report, a crack and a falling triangle",
  "rax-shotgun": "7 g report, a square thump, the slide worked back and forward",
  "rax-rail": "the railgun: crack, falling zap, coil body, chest thump, a beating ring",
  "rax-blast": "a rocket's charge, 0.4 kg heard 8 m off",
  "rax-frag": "a frag's thud", "rax-ricochet": "a hat tick and a high ping", "rax-headshot": "two square notes falling",
  "rax-jump": "a sine leaping up 2.7×", "rax-crouch": "down", "rax-stand": "up", "rax-slide": "a run of slide scuffs", "rax-scuff": "one scuff", "rax-flap": "a wing flap",
  "rax-wrist-up": "the watch raised", "rax-wrist-down": "the watch lowered", "rax-dock": "the drone seating on the wrist",
  "rax-spin": "rotors spinning up", "rax-vent": "the vent", "rax-brake": "the brake",
  // voice-<line>: the wrist drone speaking; sung-<line>: AesthetiVox singing it. Lines: rax/drone-sfx.mjs LINES
  // (hello, goodbye, letGo, holdOn, approach, giving, resupply, positioning, rebuild, attack, won, lost, follow,
  // fly, home, hurt), and any baked with --say.
};

export function raxsfx(name, ...lines) {
  const file = resolve(DIR, `${name}.wav`);
  if (!existsSync(file)) execFileSync(process.execPath, [resolve(DIR, "../bin/bake.mjs"), "--missing",
    ...lines.flatMap((line) => ["--say", line])], { stdio: "inherit" });
  if (!existsSync(file)) throw new Error(`raxsfx: no sound called ${name} (bake it with --say for a line of your own)`);
  return file;
}
