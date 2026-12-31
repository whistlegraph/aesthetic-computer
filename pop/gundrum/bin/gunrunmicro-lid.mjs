// @jeffrey's second click played through four tuned resonators. Strike
// each pitch once and give the same little bank to both players.
export function lidBank(take, sr) {
  const hit = take.subarray(Math.round(.924 * sr), Math.round(.945 * sr));
  const bank = new Map(), length = Math.round(.64 * sr);
  function strike(midi) {
    const hz = 440 * 2 ** ((midi - 69) / 12);
    const y = new Float32Array(length), mode = new Float32Array(length);
    for (const [ratio, level, decay] of [[1, 1, .145], [2.006, .51, .081], [3.03, .24, .061], [5.16, .12, .034]]) {
      const radius = Math.exp(-1 / (sr * decay));
      const a = 2 * radius * Math.cos(2 * Math.PI * ratio * hz / sr), b = radius * radius;
      let p = 0, q = 0, peak = 0;
      for (let i = 0; i < length; i++) {
        const x = (hit[i] ?? 0) + a * p - b * q;
        q = p; p = x; mode[i] = x;
        peak = Math.max(peak, Math.abs(x));
      }
      const gain = level / (peak || 1);
      for (let i = 0; i < length; i++) y[i] += mode[i] * gain;
    }
    for (let i = 0; i < hit.length; i++) y[i] += .17 * hit[i] * (1 - i / hit.length);
    return y;
  }
  return (midi) => {
    if (!bank.has(midi)) bank.set(midi, strike(midi));
    return bank.get(midi);
  };
}
