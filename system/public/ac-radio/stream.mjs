// MPEG-1 Layer III. Keep the previous four frames to prime the bit reservoir
// when decoding independent blocks in Web Audio, including on a late join.
const bitrates = [0,32,40,48,56,64,80,96,112,128,160,192,224,256,320];
const rates = [44100,48000,32000];

function join(parts) {
  const bytes = new Uint8Array(parts.reduce((sum, part) => sum + part.length, 0));
  let offset = 0;
  for (const part of parts) { bytes.set(part, offset); offset += part.length; }
  return bytes;
}

export function mp3Blocks() {
  let pending = new Uint8Array(), frames = [], prefix = [], rate;
  function block() {
    const seconds = 1152 / rate;
    const audio = { bytes: join([...prefix, ...frames]), offset: prefix.length * seconds, duration: frames.length * seconds };
    prefix = frames.slice(-4);
    frames = [];
    return audio;
  }
  return function* read(chunk) {
    pending = join([pending, chunk]);
    let at = 0;
    while (at + 4 <= pending.length) {
      const header = pending[at + 2], hz = rates[(header >> 2) & 3], bitrate = bitrates[header >> 4];
      if (pending[at] !== 255 || (pending[at + 1] & 254) !== 250 || !hz || !bitrate) { at++; continue; }
      const size = Math.floor(144000 * bitrate / hz) + ((header >> 1) & 1);
      if (at + size > pending.length) break;
      if (hz !== rate) {
        if (frames.length) yield block();
        prefix = [];
        rate = hz;
      }
      frames.push(pending.slice(at, at + size));
      at += size;
      if (frames.length === 16) yield block();
    }
    pending = pending.slice(at);
  };
}

async function readStream(url, signal, read, consume) {
  const response = await fetch(url, { signal, cache: 'no-store' });
  if (!response.ok) throw Error('Stream unavailable');
  const reader = response.body.getReader();
  try {
    while (!signal.aborted) {
      const { value, done } = await reader.read();
      if (done) throw Error('Stream interrupted');
      for (const block of read(value)) {
        if (signal.aborted) return;
        await consume(block);
      }
    }
  } finally { await reader.cancel().catch(() => {}); reader.releaseLock(); }
}

export function mixMP3(context, url, signal, onBuffer) {
  return readStream(url, signal, mp3Blocks(), async ({ bytes, offset }) => {
    const buffer = await context.decodeAudioData(bytes.buffer);
    if (!signal.aborted) onBuffer(buffer, offset);
  });
}

// Network byte order: payload bytes, UTC milliseconds at the speaker, then
// decoder priming and program duration in seconds. Each record decodes alone.
const headerBytes = 20;
export function timedMP3Blocks(now = Date.now) {
  const read = mp3Blocks();
  let next = 0;
  return function* encode(chunk) {
    for (const { bytes, offset, duration } of read(chunk)) {
      const utc = now();
      if (next < utc + 150) next = utc + 800;
      const header = new DataView(new ArrayBuffer(headerBytes));
      header.setUint32(0, bytes.length);
      header.setFloat64(4, next);
      header.setFloat32(12, offset);
      header.setFloat32(16, duration);
      yield join([new Uint8Array(header.buffer), bytes]);
      next += duration * 1000;
    }
  };
}

function timedRecords() {
  let pending = new Uint8Array();
  return function* read(chunk) {
    pending = join([pending, chunk]);
    let at = 0;
    while (pending.length - at >= headerBytes) {
      const header = new DataView(pending.buffer, at, headerBytes);
      const size = header.getUint32(0);
      if (!size || size > 65536) throw Error('Invalid timed radio block');
      const end = at + headerBytes + size;
      if (end > pending.length) break;
      yield { utc: header.getFloat64(4), offset: header.getFloat32(12), duration: header.getFloat32(16),
        bytes: pending.slice(at + headerBytes, end) };
      at = end;
    }
    pending = pending.slice(at);
  };
}

export function mixTimedMP3(context, url, signal, onBuffer) {
  return readStream(url, signal, timedRecords(), async ({ bytes, offset, duration, utc }) => {
    const buffer = await context.decodeAudioData(bytes.buffer);
    if (!signal.aborted) onBuffer(buffer, offset, duration, utc);
  });
}
