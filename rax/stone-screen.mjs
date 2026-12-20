import { flagstoneTexture } from './platform-material.mjs';

// A single sheet of mineral grain for all the sleeping glass. Keep it
// separate from the cartridges so waking restores even a still picture.
export function stoneScreensaver(clock) {
  const reduce = globalThis.matchMedia?.('(prefers-reduced-motion: reduce)');
  let draw, still, next = 0;
  return {
    cols:256, rows:256, frame:0,
    pixels:new Uint8ClampedArray(256*256*4),
    step(now, visible) {
      const freeze = !!reduce?.matches;
      if (this.frame && still === freeze && (freeze || !visible || now < next)) return;
      still = freeze;
      draw ??= mineral();
      draw(this.pixels, freeze ? 0 : clock()/1000);
      this.frame++;
      next = now + 125;
    },
  };
}

// Focus holds the screen indefinitely. A tap from the bowl gives more
// time to look around than the last glimpse after stepping out.
export function stoneIdle(saver) {
  let focused = false, awakeUntil = 0;
  return {
    wake(now=performance.now()) { awakeUntil = now + 30000; },
    sleeping(now, held, down = false) {
      if (focused && !held) awakeUntil = now + 8000;
      focused = held;
      return !held && !down && now >= awakeUntil;
    },
    display(panel, now, held) {
      panel.cover = this.sleeping(now,held,panel.pen.down) ? saver : null;
      if (panel.cover) saver.step(now,panel.previewHz!==0);
    },
  };
}

// The glass inherits its stone's vertex colours. Soften the mineral grain,
// then let a pair of reflections drift over faint phosphor rows.
function mineral() {
  const grain = new Uint8ClampedArray(256*256*4);
  flagstoneTexture(grain,256,256);
  const base = new Uint8Array(256*256);
  const sample = k => grain[(k & 65535)*4+1];
  for (let i=0; i<base.length; i++) {
    base[i] = (4*sample(i)+sample(i-1)+sample(i+1)+sample(i-256)+sample(i+256))/8;
  }
  return (pixels,t) => {
    const glint = 117+190*Math.sin(t*.26);
    for (let y=0; y<256; y++) {
      const row = (y & 1 ? 3 : 11) + 1.8*Math.sin(y*4+t*4);
      const x0 = glint-.53*(y-96);
      for (let x=0; x<256; x++) {
        const i = y*256+x, d = x-x0;
        const shine = 16/(1+d*d*.002)+27/(1+d*d*.32)+11/(1+(d-10)*(d-10)*.6);
        const value = base[i]+row+shine;
        // Match the sea glass tint on the game stones. Awake screens
        // still display the original artwork, including its whites.
        pixels[4*i] = value*.93;
        pixels[4*i+1] = value+16;
        pixels[4*i+2] = value+11;
        pixels[4*i+3] = 255;
      }
    }
  };
}
