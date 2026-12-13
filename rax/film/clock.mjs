// ⏱️ The film's clock. Real by default (performance.now and setTimeout, as any script). Offline (shoot.mjs --offline)
// it is virtual: nothing scripted moves until advance(ms), which resolves every sleep that has fallen due, so the
// director, the actors, the room and the camera page all step together, one frame at a time, however long a frame
// takes to draw. A machine with no GPU draws the same film as one with; it only takes longer.
let seq = 0;
const settle = () => new Promise((r) => setImmediate(r)).then(() => new Promise((r) => setImmediate(r)));
export const clock = {
  virtual: false,
  t: 0, // ms, virtual
  sleepers: [],
  now() { return this.virtual ? this.t : performance.now(); },
  sleep(ms) {
    if (!this.virtual) return new Promise((r) => setTimeout(r, ms));
    return new Promise((r) => this.sleepers.push({ due: this.t + Math.max(0, ms || 0), r, n: ++seq }));
  },
  // Time passes: every sleep that is due wakes, in order, and what it goes on to do runs before the frame is drawn.
  async advance(ms) {
    this.t += ms;
    for (let round = 0; round < 8; round++) {
      const due = this.sleepers.filter((s) => s.due <= this.t).sort((a, b) => a.due - b.due || a.n - b.n);
      this.sleepers = this.sleepers.filter((s) => s.due > this.t);
      for (const s of due) s.r();
      await settle();
      if (!due.length) break;
    }
  },
};
