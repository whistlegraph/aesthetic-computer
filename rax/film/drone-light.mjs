// Sample a flying light in world space. Shutter samples are reprojected by the
// current camera, so moving the lens never leaves a duplicate of the scenery.
export function droneExposure(at, seconds, shutter, samples = 12) {
  const path = [];
  for (let i = 0; i < samples; i++) {
    const u = (i + 0.5) / samples;
    const t = seconds - shutter * (1 - u);
    if (t >= 0) path.push({ at: at(t), light: u });
  }
  return path;
}

// A seeded starburst made of fading points. Units are Rax metres and seconds.
export function droneStarburst(at, age, seed, count = 24) {
  if (age < 0 || age >= 1.2) return [];
  const points = [];
  const phase = seed * 2.399963;
  for (let i = 0; i < count; i++) {
    const h = 1 - 2 * (i + 0.5) / count;
    const r = Math.sqrt(1 - h * h), angle = phase + i * 2.399963;
    const speed = 1.2 + 0.6 * Math.sin(i * 17 + seed);
    const d = speed * age;
    points.push({ at: [at[0] + Math.cos(angle) * r * d,
      at[1] + h * d - 0.6 * age * age, at[2] + Math.sin(angle) * r * d],
      light: (1 - age / 1.2) ** 1.4 });
  }
  return points;
}
