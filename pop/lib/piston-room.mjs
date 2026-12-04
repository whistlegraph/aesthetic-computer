// Axial return times in milliseconds, broadband decay in seconds, and wall damping.
// Longer paths and harder surfaces give the tunnel its pitched, lingering return.
export const pistonRooms = {
  tunnel:   { paths: [31, 47, 73, 113], decay: 1.85, cutoff: 4200, send: 0.52 },
  hangar:   { paths: [53, 79, 101, 137], decay: 2.35, cutoff: 2700, send: 0.49 },
  workshop: { paths: [17, 23, 31, 43], decay: 0.85, cutoff: 3400, send: 0.44 },
};

export function recordPistonRoom(dry, sr, room, side = null) {
  const space = pistonRooms[room];
  const length = dry.length + (space ? Math.ceil(space.decay * sr) : 0);
  const L = new Float32Array(length);
  const R = new Float32Array(length);
  L.set(dry);
  R.set(dry);
  if (side) for (let i = 0; i < side.length; i++) {
    L[i] -= side[i];
    R[i] += side[i];
  }

  if (space) {
    const absorb = 1 - Math.exp(-2 * Math.PI * space.cutoff / sr);
    const lines = space.paths.map(ms => {
      const samples = Math.round(sr * ms / 1000);
      return { delay: new Float32Array(samples), at: 0, wall: 0,
        feedback: 10 ** (-3 * samples / (sr * space.decay)) };
    });
    const taps = new Float64Array(4);
    for (let i = 0; i < length; i++) {
      let sum = 0;
      for (let k = 0; k < lines.length; k++) {
        const line = lines[k];
        line.wall += absorb * (line.delay[line.at] - line.wall);
        taps[k] = line.wall;
        sum += line.wall;
      }
      // Orthogonal scattering conserves the return energy before wall losses.
      const feed = (dry[i] ?? 0) * space.send;
      for (let k = 0; k < lines.length; k++) {
        const line = lines[k];
        line.delay[line.at] = feed + line.feedback * (taps[k] - 0.5 * sum);
        if (++line.at === line.delay.length) line.at = 0;
      }
      L[i] += 0.78 * taps[0] + 0.33 * taps[1] + 0.52 * taps[2] - 0.19 * taps[3];
      R[i] += 0.28 * taps[0] + 0.85 * taps[1] - 0.18 * taps[2] + 0.51 * taps[3];
    }
  }

  // One gain for the entire stereo take preserves both transients and room decay.
  let peak = 0;
  for (let i = 0; i < length; i++) peak = Math.max(peak, Math.abs(L[i]), Math.abs(R[i]));
  const gain = Math.min(0.48, 10 ** (-6 / 20) / (peak || 1));
  for (let i = 0; i < length; i++) { L[i] *= gain; R[i] *= gain; }
  return { L, R };
}
