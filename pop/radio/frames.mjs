// Index the original MP3 packets once. Broadcasting needs no audio encoder.
const bitrates = [0, 32, 40, 48, 56, 64, 80, 96, 112, 128, 160, 192, 224, 256, 320];
const sampleRates = [44100, 48000, 32000];

// All station masters use MPEG-1 Layer III. Strip file tags and seek headers
// so a listener can join at a frame boundary, including in VBR recordings.
export function indexAudio(data) {
  let offset = 0;
  if (data.toString("ascii", 0, 3) === "ID3") {
    for (const byte of data.subarray(6, 10)) offset = offset * 128 + (byte & 127);
    offset += 10 + (data[3] === 4 && (data[5] & 16) ? 10 : 0);
  }
  const offsets = [];
  let rate;
  while (offset < data.length) {
    const tag = data.toString("ascii", offset, offset + 3);
    if (tag === "TAG" || tag === "APE") break;
    const format = data[offset + 2];
    const bitrate = bitrates[format >> 4];
    const sampleRate = sampleRates[(format >> 2) & 3];
    if (data[offset] !== 255 || (data[offset + 1] & 254) !== 250 || !bitrate ||
        !sampleRate || (rate && rate !== sampleRate)) {
      throw new Error(`Unsupported MP3 frame at byte ${offset}`);
    }
    rate = sampleRate;
    const length = Math.floor(144000 * bitrate / rate) + ((format >> 1) & 1);
    if (offset + length > data.length) throw new Error("Truncated MP3 frame");
    const mono = (data[offset + 3] >> 6) === 3;
    const sideInfoEnd = offset + 4 + (mono ? 17 : 32) + ((data[offset + 1] & 1) ? 0 : 2);
    if (offsets.length || !["Info", "Xing"].includes(data.toString("ascii", sideInfoEnd, sideInfoEnd + 4))) {
      offsets.push(offset);
    }
    offset += length;
  }
  if (!offsets.length) throw new Error("No MP3 audio in playlist item");
  const frameMs = 1152000 / rate;
  const duration = Math.ceil(offsets.length * frameMs);
  offsets.push(offset);
  return { offsets, frameMs, duration };
}
