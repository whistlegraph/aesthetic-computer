import { glyphs } from './chunky-font.mjs';

// Version 1 freezes geometry and camera poses at 30 film frames per second.
// The clip keeps the original stereo samples and each cut's source clock.
export const REEL_FPS = 30, REEL_WIDTH = 1080, REEL_HEIGHT = 1920;

// Six square posting pixels per source pixel, on both axes.
export const FILM_WIDTH = REEL_WIDTH / 6, FILM_HEIGHT = REEL_HEIGHT / 6;

// One ink plate for the wrist, portrait frames and printable transparent SVG.
function replayStamp(width, height, hud, rect) {
  if (!hud) return;
  const ink = 0x161520, paper = 0xfff8e6;
  const health = Number.isFinite(hud.health) ? Math.max(0, Math.min(999, Math.round(hud.health))) : null;
  const label = health === null ? 'RAX' : 'RAX  HP ' + health;
  const margin = Math.max(2, Math.round(Math.min(width, height) / 32));
  const left = margin, top = height - margin - 11;
  const length = Array.from(label).reduce((sum, char) => sum + glyphs[char][4], 0);
  rect(left, top, length + 5, 11, ink);
  let x = left + 3;
  for (const char of label) {
    const [w, h, xoff, yoff, advance, rows] = glyphs[char];
    for (let y = 0; y < h; y++) {
      for (let col = 0; col < w; col++) {
        if (rows[y] & (128 >> col)) rect(x + xoff + col, top + 10 - h - yoff + y, 1, 1, paper);
      }
    }
    x += advance;
  }
  if (hud.first) {
    const cx = Math.floor(width / 2), cy = Math.floor(height / 2);
    for (const [dx, dy, w, h] of [[-4,0,2,1],[3,0,2,1],[0,-4,1,2],[0,3,1,2]]) {
      rect(cx + dx - 1, cy + dy - 1, w + 2, h + 2, ink);
      rect(cx + dx, cy + dy, w, h, paper);
    }
  }
}

export function inkReplayStamp(image, hud) {
  replayStamp(image.width, image.height, hud, (x, y, w, h, color) => {
    for (let row = Math.max(0, y); row < Math.min(image.height, y + h); row++) {
      for (let col = Math.max(0, x); col < Math.min(image.width, x + w); col++) {
        const at = 4 * (row * image.width + col);
        image.data[at] = color >> 16;
        image.data[at + 1] = (color >> 8) & 255;
        image.data[at + 2] = color & 255;
        image.data[at + 3] = 255;
      }
    }
  });
}

export function replayStampSVG(hud) {
  const rects = [];
  replayStamp(FILM_WIDTH, FILM_HEIGHT, hud, (x, y, w, h, color) => {
    rects.push(`<rect x="${x}" y="${y}" width="${w}" height="${h}" fill="#${color.toString(16).padStart(6, '0')}"/>`);
  });
  return `<svg xmlns="http://www.w3.org/2000/svg" width="${REEL_WIDTH}" height="${REEL_HEIGHT}" viewBox="0 0 ${FILM_WIDTH} ${FILM_HEIGHT}" shape-rendering="crispEdges"><title>Rax replay HUD</title>${rects.join('')}</svg>`;
}

export function reelSoundtrack(demo, pcm) {
  const { duration, sampleRate, cuts } = demo;
  const count = Math.ceil(duration * sampleRate), bytes = new Uint8Array(44 + count * 4);
  const view = new DataView(bytes.buffer);
  const tag = (at, value) => bytes.set(new TextEncoder().encode(value), at);
  tag(0, 'RIFF'); view.setUint32(4, bytes.length - 8, true); tag(8, 'WAVE'); tag(12, 'fmt ');
  view.setUint32(16, 16, true); view.setUint16(20, 1, true); view.setUint16(22, 2, true);
  view.setUint32(24, sampleRate, true); view.setUint32(28, sampleRate * 4, true);
  view.setUint16(32, 4, true); view.setUint16(34, 16, true); tag(36, 'data');
  view.setUint32(40, bytes.length - 44, true);
  let cutIndex = 0;
  for (let i = 0; i < count; i++) {
    const t = i / sampleRate;
    if (cuts[cutIndex + 1]?.at <= t) cutIndex++;
    const cut = cuts[cutIndex], sample = (cut.offset + (t - cut.at) * cut.rate) * sampleRate;
    const j = Math.floor(sample), fraction = sample - j;
    if (j < 0 || j >= pcm.length / 2) continue;
    for (let ch = 0; ch < 2; ch++) {
      const a = pcm[j * 2 + ch], b = pcm[(j + 1) * 2 + ch] ?? a;
      view.setInt16(44 + i * 4 + ch * 2, Math.round(a + fraction * (b - a)), true);
    }
  }
  return bytes;
}
