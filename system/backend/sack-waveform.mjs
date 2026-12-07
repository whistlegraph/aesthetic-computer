// Each bar samples a short window of PCM. Range reads stay bounded even on multi-GB masters.
export async function sampleWaveform(bytes, read) {
  if (bytes < 44) return [];
  const head = await read(0, Math.min(bytes, 65536) - 1);
  if (head.toString("ascii", 0, 4) !== "RIFF" || head.toString("ascii", 8, 12) !== "WAVE") return [];
  let format, channels, stride, bits;
  for (let pos = 12; pos + 8 <= head.length;) {
    const name = head.toString("ascii", pos, pos + 4), size = head.readUInt32LE(pos + 4);
    const start = pos + 8;
    if (name === "fmt " && size >= 16 && start + 16 <= head.length) {
      format = head.readUInt16LE(start);
      channels = head.readUInt16LE(start + 2);
      stride = head.readUInt16LE(start + 12);
      bits = head.readUInt16LE(start + 14);
      if (format === 65534 && size >= 40 && start + 40 <= head.length) format = head.readUInt16LE(start + 24);
    }
    if (name === "data") {
      if (!(format === 1 && [8,16,24,32].includes(bits) || format === 3 && bits === 32) ||
          !channels || stride !== channels * bits / 8 || stride > 1024) return [];
      const frames = Math.floor(Math.min(size, bytes - start) / stride);
      if (!frames) return [];
      const peaks = [];
      for (let group = 0; group < 8; group++) {
        const groupStart = Math.floor(frames * group / 8);
        const length = Math.max(1, Math.floor(frames * (group + 1) / 8) - groupStart);
        const count = Math.min(length, Math.max(1, Math.floor(8192 / stride)));
        const from = start + (groupStart + Math.floor((length - count) / 2)) * stride;
        const end = from + count * stride;
        const chunk = end <= head.length ? head.subarray(from, end) : await read(from, end - 1);
        for (let bin = 0; bin < 8; bin++) {
          let peak = 0;
          const first = Math.floor(count * bin / 8);
          const last = Math.max(first + 1, Math.floor(count * (bin + 1) / 8));
          for (let i = first * stride; i < last * stride; i += bits / 8) {
            const value = format === 3 ? chunk.readFloatLE(i) : bits === 8 ? (chunk[i] - 128) / 128 :
              chunk.readIntLE(i, bits / 8) / (2 ** (bits - 1));
            if (Number.isFinite(value)) peak = Math.max(peak, Math.abs(value));
          }
          peaks.push(Math.round(Math.min(1, peak) * 255));
        }
      }
      return peaks;
    }
    pos = start + size + (size % 2);
  }
  return [];
}
