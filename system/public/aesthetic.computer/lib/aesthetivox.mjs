// Share decoded speech across notes. Only the derived note buffers are evicted.
const decoded = new WeakMap();
const pending = new Map();
const rendered = new Map();
const shapes = new Map(); // key → { lead, ms }: where the vowel lands, how long it runs

// A rendered syllable can open on silence and a quiet consonant (up to ~160 ms
// for "bee" or "four"). Cut the silence, and measure the lead from the first
// sound to the vowel, so the vowel — where a sung note is heard to begin —
// can be put on the beat with the consonant ahead of it.
function shape(samples, rate) {
  const hop = Math.round(rate * 0.005);
  const env = [];
  for (let i = 0; i < samples.length; i += hop) {
    let sum = 0;
    const end = Math.min(samples.length, i + hop);
    for (let j = i; j < end; j++) sum += samples[j] * samples[j];
    env.push(Math.sqrt(sum / (end - i)));
  }
  const peak = Math.max(...env);
  if (!(peak > 0)) return { start: 0, lead: 0 };
  const first = (k) => Math.max(0, env.findIndex((e) => e >= peak * k));
  const start = Math.max(0, first(0.02) - 1) * hop; // keep 5 ms of air
  const vowel = first(0.5) * hop;
  const lead = Math.max(0, Math.min(250, ((vowel - start) / rate) * 1000 - 10));
  return { start, lead };
}

export function sungShape(key) {
  return shapes.get(key) || null;
}
const jobs = new Map();
let worker, serial = 0;

async function monoAtRate(sample, rate) {
  if (sample instanceof ArrayBuffer) {
    const context = new OfflineAudioContext(1, 1, rate);
    sample = await context.decodeAudioData(sample.slice(0));
  }
  if (sample.duration > 6) throw Error("Sung glyph exceeds six seconds");
  if (sample.numberOfChannels === 1 && sample.sampleRate === rate) return sample;
  const context = new OfflineAudioContext(1, Math.round(sample.duration * rate), rate);
  const source = context.createBufferSource();
  source.buffer = sample;
  source.connect(context.destination);
  source.start();
  return context.startRendering();
}

function synthesize(message) {
  if (!worker) {
    worker = new Worker(new URL("./aesthetivox-worker.mjs", import.meta.url), { type: "module" });
    worker.onmessage = ({ data }) => {
      const job = jobs.get(data.id);
      jobs.delete(data.id);
      if (data.error) job.reject(Error(data.error));
      else job.resolve(data.samples);
    };
    worker.onerror = event => {
      for (const job of jobs.values()) job.reject(Error(event.message));
      jobs.clear();
      worker.terminate();
      worker = null;
    };
  }
  const id = ++serial;
  return new Promise((resolve, reject) => {
    jobs.set(id, { resolve, reject });
    worker.postMessage({ id, ...message });
  });
}

export function sungKey(api, label, midi, milliseconds) {
  return JSON.stringify([label, midi, milliseconds, api.audioContext.sampleRate]);
}

export function readySungLabel(api, key) {
  if (!rendered.has(key) || !api.sfx[key]) return null;
  rendered.delete(key);
  rendered.set(key, true);
  return key;
}

export async function sungLabel(api, label, midi, milliseconds) {
  if (!Number.isInteger(midi) || midi < 36 || midi > 95 ||
      !Number.isInteger(milliseconds) || milliseconds < 250 || milliseconds > 4000)
    throw Error("Invalid sung note");
  const key = sungKey(api, label, midi, milliseconds);
  if (readySungLabel(api, key)) return key;
  if (pending.has(key)) return pending.get(key);
  if (pending.size >= 64) throw Error("Singing queue full");
  const sample = api.sfx[label];
  if (!decoded.has(sample)) decoded.set(sample, monoAtRate(sample, 24000).catch(error => { decoded.delete(sample); throw error; }));
  const task = (async () => {
    const pcm = (await decoded.get(sample)).getChannelData(0);
    const whole = await synthesize({ key: label, pcm, midi, milliseconds });
    const { start, lead } = shape(whole, 24000);
    const samples = whole.subarray(start);
    shapes.set(key, { lead, ms: (samples.length / 24000) * 1000 });
    const buffer = api.audioContext.createBuffer(1, samples.length, 24000);
    buffer.copyToChannel(samples, 0);
    // AC’s sample worklet consumes one PCM frame per output frame at speed 1.
    api.sfx[key] = await monoAtRate(buffer, api.audioContext.sampleRate);
    rendered.set(key, true);
    if (rendered.size > 96) {
      const oldest = rendered.keys().next().value;
      rendered.delete(oldest);
      shapes.delete(oldest);
      api.releaseSample(oldest);
    }
    return key;
  })();
  pending.set(key, task);
  try { return await task; } finally { pending.delete(key); }
}
