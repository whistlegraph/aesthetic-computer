// Measure at 48 kHz with BS.1770 K weighting and gated 400 ms windows.
// mpg123's high-quality resampler supplies a 192 kHz true-peak pass in the
// same sequential read; only four 100 ms energy sums stay in flight.
import { spawn } from "node:child_process";
import { once } from "node:events";

const toLUFS = power => -.691 + 10 * Math.log10(Math.max(1e-15, power));
const mean = values => values.reduce((a, b) => a + b, 0) / Math.max(1, values.length);

function kWeight() {
  let a1 = 0, a2 = 0, b1 = 0, b2 = 0;
  return x => {
    const a = x + 1.69065929318241 * a1 - .73248077421585 * a2;
    const y = 1.53512485958697 * a - 2.69169618940638 * a1 + 1.19839281085285 * a2;
    a2 = a1; a1 = a;
    const b = y + 1.99004745483398 * b1 - .99007225036621 * b2;
    const z = b - 2 * b1 + b2;
    b2 = b1; b1 = b;
    return z;
  };
}

export async function measureMP3(path) {
  const child = spawn("nice", ["-n", "12", "mpg123", "-q", "-s", "--stereo", "--resample", "fine",
    "-r", "192000", "-e", "f32", path], { stdio: ["ignore", "pipe", "pipe"] });
  const closed = once(child, "close");
  let error = "";
  child.stderr.on("data", bytes => { error += bytes; });
  const left = kWeight(), right = kWeight(), hops = [], blocks = [];
  let peak = 0, energy = 0, windowSamples = 0, frame = 0, carry = Buffer.alloc(0);
  for await (const bytes of child.stdout) {
    const data = carry.length ? Buffer.concat([carry, bytes]) : bytes;
    const length = data.length - data.length % 8;
    for (let offset = 0; offset < length; offset += 8, frame++) {
      const l = data.readFloatLE(offset), r = data.readFloatLE(offset + 4);
      peak = Math.max(peak, Math.abs(l), Math.abs(r));
      if (frame % 4) continue;
      energy += left(l) ** 2 + right(r) ** 2;
      if (++windowSamples === 4800) {
        hops.push(energy / windowSamples);
        if (hops.length === 4) { blocks.push(mean(hops)); hops.shift(); }
        energy = 0; windowSamples = 0;
      }
    }
    carry = data.subarray(length);
  }
  const [status] = await closed;
  if (status !== 0 || !frame) throw Error("Loudness scan failed: " + (error || path));
  if (!blocks.length) blocks.push(mean([...hops, energy / Math.max(1, windowSamples)]));
  const audible = blocks.filter(p => toLUFS(p) >= -70);
  const gate = toLUFS(mean(audible)) - 10;
  return { lufs: toLUFS(mean(audible.filter(p => toLUFS(p) >= gate))),
    truePeakDb: 20 * Math.log10(Math.max(1e-12, peak)) };
}

// Layer III's per-granule global_gain is a lossless 1.505 dB fader. Update
// only side information, so minutes of music need no decode/re-encode cycle.
const stepDb = 20 * Math.log10(2) / 4;
export function stationGain(data, offsets, measured, target = -19, ceiling = -1.5) {
  if (measured.lufs <= -70) return { data, gainDb: 0 };
  const steps = Math.min(Math.round((target - measured.lufs) / stepDb),
    Math.floor((ceiling - measured.truePeakDb) / stepDb));
  if (!steps) return { data, gainDb: 0 };
  const output = Buffer.from(data);
  for (const start of offsets.slice(0, -1)) {
    const stereo = (data[start + 3] >> 6) !== 3;
    const crc = (data[start + 1] & 1) === 0;
    const side = start + 4 + (crc ? 2 : 0);
    for (let i = 0; i < (stereo ? 4 : 2); i++) {
      const bit = (stereo ? 20 : 18) + i * 59 + 21;
      const byte = side + (bit >> 3), shift = 8 - (bit & 7);
      const raw = output.readUInt16BE(byte);
      const gain = Math.max(0, Math.min(255, ((raw >> shift) & 255) + steps));
      output.writeUInt16BE((raw & ~(255 << shift)) | (gain << shift), byte);
    }
    if (crc) {
      let sum = 0xffff;
      for (const byte of [data[start + 2], data[start + 3], ...output.subarray(side, side + (stereo ? 32 : 17))]) {
        sum ^= byte << 8;
        for (let bit = 0; bit < 8; bit++) sum = ((sum << 1) ^ (sum & 0x8000 ? 0x8005 : 0)) & 0xffff;
      }
      output.writeUInt16BE(sum, start + 4);
    }
  }
  return { data: output, gainDb: steps * stepDb };
}
