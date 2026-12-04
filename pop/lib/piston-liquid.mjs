// A moving liquid slug and the air pockets entrained in its outlet.
// Normalized drive and travel. The pocket frequencies use the small-amplitude
// spherical bubble approximation; contact and entrainment are artistic tunings.
export function pistonLiquid(sr, viscosity, seed) {
  const dt = 1 / sr;
  const spring = (2 * Math.PI * 57) ** 2;
  const drag = 32 + 110 * viscosity;
  let travel = 0, velocity = 0, carried = 0, nextPocket = 0;
  const pockets = Array.from({ length: 12 }, () => ({ x: 0, y: 0, a: 0, b: 0 }));
  function random() {
    seed = (Math.imul(seed, 1664525) + 1013904223) >>> 0;
    return seed / 0x100000000;
  }

  return function sample(flow) {
    velocity += dt * (spring * (2.6 * flow - travel) - drag * velocity);
    travel += dt * velocity;
    // Liquid striking the end of its travel rebounds less in thicker oil.
    if (travel > 1 && velocity > 0) {
      travel = 1;
      velocity *= -(0.48 - 0.35 * viscosity);
    }
    carried += dt * flow * (110 + Math.abs(velocity) * 1.2);
    if (carried >= 1) {
      carried -= 1;
      const radius = 0.002 + 0.016 * random() ** 1.5;
      const hz = Math.sqrt(3 * 1.4 * 101325 / 900) / (2 * Math.PI * radius);
      const angle = 2 * Math.PI * hz * dt;
      const decay = Math.exp(-(22 + 0.028 * hz + viscosity * (45 + 0.07 * hz)) * dt);
      const p = pockets[nextPocket];
      nextPocket = (nextPocket + 1) % pockets.length;
      p.a = 2 * decay * Math.cos(angle);
      p.b = -decay * decay;
      p.x = 0;
      p.y = -(0.18 + 0.7 * flow) * Math.sin(angle);
    }
    let bubbles = 0;
    for (const p of pockets) {
      const next = p.a * p.x + p.b * p.y;
      p.y = p.x;
      p.x = next;
      bubbles += next;
    }
    return velocity / 180 + bubbles;
  };
}
