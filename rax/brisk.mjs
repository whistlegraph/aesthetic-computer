// On a screen that shows 90 or 120 pictures a second the camera, the hands and
// the bodies are new in every one, and what only decorates the room (falling
// snow, ribbons, glints in the glass, the cat's fur) is made again in every
// second one. Each has a slot, 0 or 1, so the work is shared between the two
// pictures and neither carries all of it. At 60 a second everything is due.
export const BRISK_MS = 13;
export class Brisk {
  gap = 17; // the time between pictures, eased
  n = 0;
  last = null;
  on = false;
  step(now, may = true) {
    const gap = now - (this.last ?? now);
    this.last = now;
    if (gap > 0) this.gap += (Math.min(gap, 40) - this.gap) * .1; // (one hitch is not a slow screen)
    this.n++;
    return this.on = may && this.gap < BRISK_MS;
  }
  due(slot) { return !this.on || (this.n & 1) === slot; }
}
