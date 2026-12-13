// Ground Glass, eight bars at 120 BPM. Opening arpeggios from BWV 1007,
// mm. 1–4 (artery/test-data/bwv1007-01.krn), two octaves above the cello.
// Four-bar variation form from papers/chamber-platter/digest/01-tonal-forms.md.
// The second four bars fill in the sixteenths above the returning ground.
const figures = [
  [67,74,83,81,83,74,83,74],
  [67,76,84,83,84,76,84,76],
  [67,78,84,83,84,78,84,78],
  [67,79,83,81,83,79,83,79],
];
const melody = figures.flatMap(([root, fifth, high, turn]) =>
  [root,-1,fifth,-1,high,-1,0,0, 0,fifth,high,turn,high,-1,0,0]);
for (const [i, figure] of figures.entries()) {
  melody.push(...figure, ...figure);
  if (i === 3) melody.splice(-4, 4, 79,-1,-1,0);
}

// papers/bass-platter/digest/01-dub-bass.md: a delayed answer to the kick.
// Keep the G–C–D–G ground
// audible on its second pass while the pickups and note lengths change.
const bass = [
  [0,43,-1,-1,0,0,50,0, 0,43,-1,0,0,0,47,0],
  [0,36,-1,-1,0,0,43,0, 0,48,-1,0,0,0,40,0],
  [0,38,-1,-1,0,0,45,0, 0,42,-1,0,0,0,45,0],
  [0,43,-1,-1,0,0,0,0, 0,0,0,0,0,0,38,42],
  [0,43,-1,0,0,50,0,47, 0,43,-1,0,0,45,47,0],
  [0,36,-1,0,0,43,0,47, 0,48,-1,0,0,47,43,40],
  [0,38,-1,0,0,45,0,42, 0,50,-1,0,0,48,45,42],
  [0,43,-1,-1,0,0,50,0, 0,43,-1,-1,0,0,0,0],
].flat();

export const groundGlass = {
  quill: {bars:8, part:"top", notes:melody},
  root: {bars:8, part:"bass", notes:bass},
  reedrim: {bars:8, part:"kit", percussion:"rim"},
  heel: {bars:8, part:"kit", percussion:"kick"},
};

// Each mask is one bar, step zero at the left. The kick leaves space in
// bar four, adds pickups in the second phrase, then clears the turnaround.
const kickBars = [
  "X.......X.......", "X.......X....x..", "X...X...X.......", "X..............x",
  "X...X...X...X...", "X...X...X..xX...", "X...X...X...X.x.", "X.......X.......",
];

export function groundKickAt(step) {
  const index = ((step % 128) + 128) % 128;
  return kickBars[index >> 4][index & 15];
}

export function renderGroundDrums(instrument, pcm, rate) {
  const stepLength = rate / 8;
  for (let step = 0, start = 0; start < pcm.length; step++) {
    const bar = Math.floor(step / 16) % 8, slot = step % 16;
    const end = Math.min(pcm.length, Math.round((step + 1) * stepLength));
    const kick = groundKickAt(step);
    const rim = slot === 4 || slot === 12 || (bar % 4 === 3 && slot === 14);
    // Rotate the three-on-eight pattern from the rhythm platter (02-evenness).
    const accent = [0,3,6].includes((Math.floor(slot / 2) + (bar >= 4 ? 1 : 0)) % 8);
    const hat = slot % 2 === 0 || (bar === 6 && slot >= 12);
    let noise = 37 + step % 128, last = 0;
    for (let i = start; i < end; i++) {
      const t = (i - start) / rate;
      let v = 0;
      if (instrument === "kick") {
        if (kick !== ".") v = (kick === "X" ? 0.85 : 0.38) * Math.exp(-t * 25) *
          Math.sin(2 * Math.PI * (49 * t + 1.65 * (1 - Math.exp(-55 * t))));
      } else {
        noise = (Math.imul(1664525, noise) + 1013904223) >>> 0;
        const n = noise / 2147483648 - 1;
        if (hat) v += (accent ? 0.26 : 0.10) * (n - last) * Math.exp(-t * 105);
        if (rim) v += 0.38 * Math.exp(-t * 50) * (0.45 * n + Math.sin(2 * Math.PI * 410 * t));
        last = n;
      }
      const gate = Math.min(1, t * 750, (end - 1 - i) / (rate * 0.005));
      pcm[i] = Math.tanh(v) * gate * 32767;
    }
    start = end;
  }
}
