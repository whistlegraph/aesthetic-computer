// Installed in the broadcast browser. The bowl uses a 1024-square paint
// atlas in deck x/z. Higher tile IDs belong to the separate outer walk.
export function installArtTour() {
  const { sin, cos, hypot, atan2, PI } = Math;
  const degrees = 180 / PI;
  const clamp = (v) => Math.max(0, Math.min(1, v));
  const ease = (v) => (1 - cos(PI * clamp(v))) / 2;

  function paintings(paint, half) {
    const spots = [];
    const pitch = half / 16;
    for (const [id, tile] of paint?.tiles ?? []) {
      if (id < 0 || id >= 1024 || !tile?.bytes) continue;
      const x = ((id % 32) - 15.5) * pitch;
      const z = ((id >> 5) - 15.5) * pitch;
      if (hypot(x, z) > half * 0.955 || (Math.abs(x) < 2.6 && Math.abs(z) > 11))
        continue;
      // Sample one pixel per 4x4 block. Prefer fresh, saturated strokes
      // over the transparent residue left by the waves.
      const b = tile.bytes;
      let score = 0;
      for (let row = 2; row < 32; row += 4)
        for (let i = row * 128 + 8; i < (row + 1) * 128; i += 16) {
          const chroma =
            Math.max(b[i], b[i + 1], b[i + 2]) -
            Math.min(b[i], b[i + 1], b[i + 2]);
          score += b[i + 3] * (1 + chroma / 170);
        }
      if (score > 64) spots.push({ x, z, score });
    }
    spots.sort((a, b) => b.score - a.score);
    const picks = [];
    for (const spot of spots) {
      if (picks.every((p) => hypot(p.x - spot.x, p.z - spot.z) > 3.5))
        picks.push(spot);
      if (picks.length === 12) break;
    }
    return picks;
  }

  // The first two offshore legs share a path. The horizon stays level
  // through the bank's roll via the game's own seaEye and stabilize.
  const route = [
    "art",
    "pullback",
    "horizon",
    "swell",
    "screen",
    "wide",
    "drain",
    "aerial",
    "detail",
    "mirror",
  ];
  const artwork = ["art", "wide", "detail"];
  let last, start, shot, marks, target;
  globalThis.liveTour = (now, half, floor, paint, course, waterSurface) => {
    // Cut between locations, glide continuously within each take. Don't
    // chase changing paint rankings or jump when the ship clock adjusts.
    if (last === undefined || now < last || now - last > 1) {
      start = now;
      shot = undefined;
    }
    last = now;
    const elapsed = now - start,
      index = Math.floor(elapsed / 8);
    const u = elapsed / 8 - index,
      lap = Math.floor(index / route.length),
      stop = route[index % route.length],
      pick = artwork.indexOf(stop);
    if (shot !== index) {
      shot = index;
      if (pick === 0 || (pick >= 0 && !marks?.length))
        marks = paintings(paint, half);
      target =
        pick >= 0 && pick < marks.length
          ? marks[(lap * 3 + pick) % marks.length]
          : null;
      if (!target && pick >= 0) {
        const a = (lap * 1.3 + (pick * 2) / 3) * PI + 0.9;
        target = { x: half * 0.86 * sin(a), z: half * 0.86 * cos(a) };
      }
    }
    const sweep = 2 * ease(u) - 1,
      push = sin(PI * u) ** 2;
    const side = lap % 2 ? -1 : 1;
    let x, z, y, lx, lz, ly, focalLength;
    const bearing = lap * 2.39996 + 0.55;
    if (stop === "pullback" || stop === "horizon") {
      // Back over the rail, frame the raft in the open sea, then pan
      // past it to the distant horizon without a cut or a zoom jump.
      const t = (stop === "pullback" ? u : 1 + u) / 2;
      const reveal = ease(t / 0.65);
      const pan = ease((t - 0.49) / 0.51);
      const a = bearing + side * (0.8 * t + 0.22 * sin(PI * t));
      const r = 9 + 78 * ease(t);
      x = r * sin(a);
      z = r * cos(a);
      y = 10 + 14 * reveal - 14 * pan;
      const heading = a + PI + side * 1.48 * pan;
      const distance = r + 140 * pan;
      lx = x + distance * sin(heading);
      lz = z + distance * cos(heading);
      ly = 1.6 - 19 * pan;
      focalLength = 25 + 4 * reveal + 10 * pan;
    } else if (stop === "swell") {
      // Run along a swell outside the breaker, then crane up toward
      // the rim. Change the side of the pass on alternate circuits.
      const a = bearing + side * (1.45 - 0.72 * u);
      const r = 65 - 18 * ease(u);
      x = r * sin(a);
      z = r * cos(a);
      y = 3.6 + 12 * ease(u) + 0.4 * sin(2 * PI * u);
      lx = 4 * sweep * cos(a);
      lz = -4 * sweep * sin(a);
      ly = 1.6;
      focalLength = 36 - 10 * ease(u);
    } else if (stop === "aerial") {
      // Climb high enough to see the entire circular deck and wake.
      const a = bearing - side * u * 1.25;
      const r = 11 + 5 * push;
      x = r * sin(a);
      z = r * cos(a);
      y = 30 + 30 * push;
      lx = lz = ly = 0;
      focalLength = 23 + 8 * push;
    } else if (target) {
      // Track inward from the court, always looking into the stroke.
      // Vary the direction on successive passes over a flat painting.
      lx = target.x;
      lz = target.z;
      ly = floor(lx, lz, half);
      const bank = hypot(lx, lz) > half * 0.7;
      // Open wide on the second painting before pushing in. On the
      // third, skim across the texture rather than repeating the dive.
      const wide = stop === "wide" ? 1 - ease(u) : 0;
      const glide = stop === "detail" ? ease(u) : push;
      const a =
        (bank ? atan2(lx, lz) : index * 2.4) +
        side * sweep * (bank ? 0.42 : 0.95);
      const run = (bank ? 4.3 : 2.5) - 1.25 * glide + wide * (bank ? 3 : 1);
      x = lx - run * sin(a);
      z = lz - run * cos(a);
      y = ly + (bank ? 4.7 : 5.6) - 2 * glide + 8 * wide;
      focalLength = 34 + 7 * glide - 10 * wide;
    } else if (stop === "screen" || stop === "mirror") {
      // Opposite banks: the rotating screen and silvered tiles.
      const sign = stop === "screen" ? -1 : 1;
      lx = 0;
      lz = sign * half * 0.925;
      ly = 1.85;
      x = side * sign * 3.2 * sweep;
      z = sign * (half * 0.49 + 1.35 * push);
      y = 7.3 - 1.5 * push;
      focalLength = 34 + 4 * push;
    } else {
      // Descend along the whirlpool, then lift back out over the court.
      const a = side * (lap * 2 + u * PI * 0.65);
      const r = 5.5 - 3.5 * push;
      x = r * sin(a);
      z = r * cos(a);
      y = 19 - 13 * push;
      lx = lz = ly = 0;
      focalLength = 22 + 11 * push;
    }
    // Stay clear of the bank and rise with the wash. Pull focus up to
    // the water as it covers a painting, then back to the exposed paint.
    const water = (a, b) => waterSurface(course, a, b);
    // A distant look point is a direction, not a spot on the deck.
    // Sampling a tilted sea plane there would lift the eye by metres.
    const marine =
      stop === "pullback" || stop === "horizon" || stop === "swell";
    const rise = marine ? 0 : Math.max(0, water(lx, lz) - ly);
    ly += rise;
    // Beyond the rail the renderer already compensates for ship motion.
    if (!marine)
      y = Math.max(y + rise, floor(x, z, half) + 1.1, water(x, z) + 1.1);
    const dx = lx - x,
      dy = ly - y,
      dz = lz - z;
    return {
      x,
      y,
      z,
      lx,
      ly,
      lz,
      yaw: atan2(dx, dz) * degrees,
      pitch: atan2(dy, hypot(dx, dz)) * degrees,
      focusDistance: hypot(dx, dy, dz),
      focalLength,
      aperture: 4,
    };
  };
}
