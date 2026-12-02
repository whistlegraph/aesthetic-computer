// WebKit plays endless MP3s through its native player, but feeds silence to a
// MediaElementAudioSourceNode. Decode complete MPEG-1 Layer III frames (the
// format of these three mounts) so pan and volume operate on actual samples.
export async function mixMP3(context, url, signal, onBuffer) {
  const response = await fetch(url, { signal, cache: "no-store" });
  if (!response.ok) throw Error("Stream unavailable");
  const reader = response.body.getReader();
  const bitrates = [0,32,40,48,56,64,80,96,112,128,160,192,224,256,320];
  const rates = [44100,48000,32000];
  let pending = new Uint8Array(), frames = [], prefix = [], rate;
  function join(parts) {
    const bytes = new Uint8Array(parts.reduce((sum, part) => sum + part.length, 0));
    let offset = 0;
    for (const part of parts) { bytes.set(part, offset); offset += part.length; }
    return bytes;
  }
  async function flush() {
    const buffer = await context.decodeAudioData(join([...prefix, ...frames]).buffer);
    if (signal.aborted) return;
    // Previous frames prime the MP3 bit reservoir across decode boundaries.
    onBuffer(buffer, prefix.length * 1152 / rate);
    prefix = frames.slice(-4);
    frames = [];
  }
  try {
    while (!signal.aborted) {
      const { value, done } = await reader.read();
      if (done) throw Error("Stream interrupted");
      pending = join([pending, value]);
      let offset = 0;
      while (offset + 4 <= pending.length && !signal.aborted) {
        const header = pending[offset + 2];
        const hz = rates[(header >> 2) & 3];
        const bitrate = bitrates[header >> 4];
        if (pending[offset] !== 255 || (pending[offset+1] & 254) !== 250 || !hz || !bitrate) {
          offset++; continue;
        }
        const size = Math.floor(144000 * bitrate / hz) + (header >> 1 & 1);
        if (offset + size > pending.length) break;
        if (hz !== rate && frames.length) await flush();
        if (hz !== rate) prefix = [];
        rate = hz;
        frames.push(pending.slice(offset, offset + size));
        offset += size;
        if (frames.length === 16) await flush();
      }
      pending = pending.slice(offset);
    }
  } finally { reader.releaseLock(); }
}
