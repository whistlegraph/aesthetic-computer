// node toons/backdrops.mjs [out.jpg]
// A sheet of every backdrop kind the player knows, so a new one can be checked by eye.
import { createCanvas } from "canvas";
import { writeFileSync } from "node:fs";
import { stage } from "../system/public/aesthetic.computer/lib/toon.mjs";
import woofbark from "./episodes/woofbark.mjs";

const samples = {
  fill: [{ kind: "fill", color: "lilac" }],
  sky: [{ kind: "sky", colors: ["blue", "sky", "pink", "gold"], y: 460 }, { kind: "ground", y: 460, color: "mint" }],
  paper: [{ kind: "paper" }],
  ground: [{ kind: "fill", color: "sky" }, { kind: "ground", y: 420, color: "leaf" }],
  room: [{ kind: "room", wall: "pink", stripe: "peach", floor: "teal", y: 440 }],
  hills: [{ kind: "sky", colors: ["sky", "milk"], soft: true }, { kind: "hills", y: 380, color: "teal", depth: 0.4, seed: 4 }, { kind: "hills", y: 460, color: "mint" }],
  clouds: [{ kind: "fill", color: "sky" }, { kind: "clouds", y: 200, spread: 300, count: 5 }],
  stars: [{ kind: "fill", color: "ink" }, { kind: "stars", tints: ["milk", "gold", "pink"] }],
  dots: [{ kind: "dots", under: "gold", color: "orange" }],
  stripes: [{ kind: "stripes", color: "hot", other: "pink", speed: 1 }],
  speed: [{ kind: "fill", color: "blue" }, { kind: "speed", tints: ["milk", "sky"] }],
  rain: [{ kind: "fill", color: "grape" }, { kind: "rain" }],
  confetti: [{ kind: "fill", color: "milk" }, { kind: "confetti" }],
  burst: [{ kind: "burst", color: "red", flash: "orange" }],
  spiral: [{ kind: "spiral", color: "hot", other: "gold" }],
  air: [{ kind: "air", color: "#c9c4d6", tints: ["pink", "sky", "gold", "mint"] }],
  scribble: [{ kind: "scribble", under: "milk", color: "sky" }],
  checker: [{ kind: "fill", color: "peach" }, { kind: "checker", y: 400, color: "milk", other: "red" }],
  grid: [{ kind: "sky", colors: ["ink", "grape", "hot", "orange"], y: 400 }, { kind: "grid", y: 400 }],
  waves: [{ kind: "sky", colors: ["sky", "milk"], soft: true }, { kind: "waves", y: 400 }],
  tile: [{ kind: "tile", under: "mint", use: "ant", step: [120, 90], scale: 1.3, drift: [0.6, 0] }],
  spot: [{ kind: "paper" }, { kind: "ground", y: 470, color: "mint" }, { kind: "spot", at: [320, 380], radius: 170 }],
  mountains: [{ kind: "sky", colors: ["sky", "milk"], soft: true }, { kind: "mountains", y: 440, depth: 0.3 }, { kind: "ground", y: 470, color: "mint" }],
  trees: [{ kind: "fill", color: "sky" }, { kind: "trees", y: 470, depth: 0.8 }, { kind: "ground", y: 470, color: "mint" }],
  grass: [{ kind: "fill", color: "sky" }, { kind: "ground", y: 440, color: "mint" }, { kind: "grass", y: 470, height: 44 }],
  rays: [{ kind: "fill", color: "blue" }, { kind: "rays", at: [320, 60], color: "gold", strength: 0.4 }],
  rainbow: [{ kind: "fill", color: "sky" }, { kind: "rainbow", at: [320, 470], radius: 250 }, { kind: "ground", y: 470, color: "mint" }],
  fence: [{ kind: "fill", color: "sky" }, { kind: "ground", y: 470, color: "mint" }, { kind: "fence", y: 480 }],
  path: [{ kind: "fill", color: "sky" }, { kind: "ground", y: 400, color: "mint" }, { kind: "path", y: 400, speed: 0.03 }],
  city: [{ kind: "sky", colors: ["ink", "grape", "hot"], y: 470 }, { kind: "city", y: 470, depth: 0.6 }, { kind: "ground", y: 470, color: "teal" }],
  focus: [{ kind: "paper", depth: 0.06 }, { kind: "clouds", y: 150, depth: 0.18 }, { kind: "mountains", y: 430, depth: 0.3 }, { kind: "hills", y: 450, color: "teal", depth: 0.5 },
    { kind: "trees", y: 470, depth: 0.8 }, { kind: "ground", y: 470, color: "mint" }, { kind: "grass", y: 660, height: 90, depth: 1.5, step: 30, width: 5 }],
  light: [{ kind: "paper" }, { kind: "hills", y: 450, color: "teal", depth: 0.5 }, { kind: "ground", y: 470, color: "mint" }],
};
const extras = {
  focus: { aperture: 16 },
  light: { ambient: "#4a3aa0", lights: [{ at: [420, 300], radius: 260, color: "#ffe9a0", glow: 0.35 }] },
};

const cell = 300, cols = 6, names = Object.keys(samples);
const sheet = createCanvas(cols * cell, Math.ceil(names.length / cols) * cell), sg = sheet.getContext("2d");
const page = createCanvas(cell, cell), g = page.getContext("2d");
names.forEach((name, i) => {
  const cat = { id: "cat", use: "cat", shadow: { size: 70 }, keys: [{ f: 0, x: 320, y: 560, scale: 0.9 }] };
  const show = stage({ ...woofbark, shots: [{ name, len: 60, back: samples[name].filter(b => b.kind !== "spot"),
    front: samples[name].filter(b => b.kind === "spot"), cast: [cat],
    camera: [{ f: 0, x: 320, y: 320, zoom: 1 }, { f: 60, x: 420, y: 300, zoom: 1.25, turn: 0.06 }], ...extras[name] }], lines: [], cues: [] }, { canvas: createCanvas });
  show.draw(g, Number(process.argv[3] ?? 30));
  sg.drawImage(page, (i % cols) * cell, Math.floor(i / cols) * cell);
  sg.fillStyle = "#000";
  sg.fillRect((i % cols) * cell, Math.floor(i / cols) * cell, 90, 22);
  sg.fillStyle = "#fff";
  sg.font = "16px Helvetica";
  sg.fillText(name, (i % cols) * cell + 5, Math.floor(i / cols) * cell + 16);
});
const out = process.argv[2] || "toons/out/backdrops.jpg";
writeFileSync(out, sheet.toBuffer("image/jpeg", { quality: 0.85 }));
console.log(out, names.length, "kinds");
