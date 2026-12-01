// Version 1 freezes geometry and camera poses at 30 film frames per second.
// The clip keeps the original stereo samples and each cut's source clock.
export const REEL_FPS = 30, REEL_WIDTH = 1080, REEL_HEIGHT = 1920;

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
