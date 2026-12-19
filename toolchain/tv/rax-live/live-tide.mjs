// A transition on the encoder side keeps moving even with no browser document.
import { createCanvas, Image } from "canvas";
import { Worker, workerData, parentPort } from "node:worker_threads";

const ease = (x) => ((x = Math.min(1, Math.max(0, x))), x * x * (3 - 2 * x));
const tau = Math.PI * 2;
const hz = 48000;
const duration = 0.9;

// Check actual screencast pixels before handing off the live connection.
// A working stage and a busy frame counter can still yield a black surface.
export function hasCameraPicture(jpeg, { width, height }) {
  try {
    const frame = new Image();
    frame.src = jpeg;
    if (frame.width !== width || frame.height !== height) return false;
    const ctx = createCanvas(36, 64).getContext("2d");
    ctx.drawImage(frame, 0, 0, 36, 64);
    const data = ctx.getImageData(0, 0, 36, 64).data;
    let sum = 0, squares = 0;
    for (let i = 0; i < data.length; i += 4) {
      const light = (data[i] + 2 * data[i + 1] + data[i + 2]) / 4;
      sum += light;
      squares += light * light;
    }
    const count = data.length / 4;
    return squares / count - (sum / count) ** 2 > 9;
  } catch {
    return false;
  }
}

// Use the last picture actually sent as the source, including during a second
// interruption. Both layers move together under a travelling refractive wave.
function renderTide() {
  let surface, ctx, source;
  const target = new Image();
  return (previous, next, missing, t) => {
    if (previous) {
      source = new Image();
      source.src = Buffer.from(previous);
    }
    const { width: w, height: h } = source;
    if (!surface || surface.width !== w || surface.height !== h) {
      surface = createCanvas(w, h);
      ctx = surface.getContext("2d", { alpha: false });
      ctx.quality = "nearest";
      ctx.patternQuality = "nearest";
    }
    target.src = Buffer.from(next);
    const swell = Math.sin(Math.PI * t) ** 2;
    const sign = missing ? 1 : -1;
    const stripe = Math.max(1, Math.round(h / 250));
    const zoom = 1 + 0.115 * swell;
    for (let y = 0; y < h; y += stripe) {
      const v = (y + stripe / 2) / h;
      const phase = t + sign * (v - 0.5) * 0.47;
      const blend = ease((phase - 0.23) / 0.54);
      const wave = tau * (v * 2.25 + sign * t * 1.3);
      const x =
        (w - w * zoom) / 2 +
        w * swell * (0.034 * Math.sin(wave) + 0.011 * Math.sin(2.8 * wave));
      const sy =
        h * (0.5 + (v - 0.5) / zoom + 0.009 * swell * Math.cos(wave)) -
        stripe / 2;
      const row = Math.min(h - stripe, Math.max(0, sy));
      ctx.save();
      ctx.beginPath();
      ctx.rect(0, y, w, stripe);
      ctx.clip();
      ctx.translate(x, Math.round(y - row));
      ctx.scale(zoom, 1);
      ctx.drawImage(blend === 1 ? target : source, 0, 0);
      if (blend > 0 && blend < 1) {
        ctx.globalAlpha = blend;
        ctx.drawImage(target, 0, 0);
      }
      ctx.restore();
    }
    ctx.globalAlpha = 1;
    const center = h * (0.5 + (sign * (0.5 - t)) / 0.47);
    const light = ctx.createLinearGradient(
      0,
      center - h * 0.39,
      0,
      center + h * 0.39,
    );
    light.addColorStop(0, "rgba(17,30,168,0)");
    light.addColorStop(0.37, "rgba(67,44,200,.18)");
    light.addColorStop(0.55, "rgba(125,254,255,.32)");
    light.addColorStop(0.68, "rgba(255,194,127,.14)");
    light.addColorStop(1, "rgba(255,156,116,0)");
    ctx.fillStyle = light;
    ctx.fillRect(0, 0, w, h);
    return surface.toBuffer("image/jpeg", { quality: 0.88 });
  };
}

// Only transition frames visit workers. Hold picture and PCM together.
// A late render can never hold up the live encoder.
if (workerData?.tide) {
  const draw = renderTide();
  parentPort.on("message", ({ previous, next, missing, t }) => {
    try {
      parentPort.postMessage(draw(previous, next, missing, t));
    } catch {
      parentPort.postMessage(null);
    }
  });
}

export function tidePicture(fps, reserveSeconds = 0.25) {
  const length = Math.round(fps * duration);
  const reserve = Math.max(1, Math.round(fps * reserveSeconds));
  const workers = Array.from({ length: 4 }, () => {
    const worker = new Worker(new URL(import.meta.url), {
      workerData: { tide: true },
    });
    const slot = { worker, jobs: [], failed: false };
    worker.on("message", (data) => {
      const job = slot.jobs.shift();
      if (data) job.picture = data;
    });
    worker.on("error", () => {
      slot.failed = true;
      slot.jobs.length = 0;
    });
    worker.unref();
    return slot;
  });
  const delay = [];
  let direction = false,
    age = length,
    previous,
    source,
    transition,
    late = 0;
  function read() {
    const job = delay.shift();
    if (!job.picture) {
      // Cut to the current shot if a blend misses its deadline. Discard
      // the rest of this effect so late results cannot flash back on air.
      if (!job.transition.cut) late++;
      job.transition.cut = true;
    }
    if (job.transition?.cut) job.picture = job.target;
    previous = job.picture;
    return job;
  }
  return {
    push(target, pcm, missing) {
      if (direction !== missing) {
        direction = missing;
        const tail = delay.at(-1);
        source = tail?.transition?.cut ? tail.target : tail?.picture ?? previous;
        transition = { cut: false };
        age = source ? 0 : length;
      }
      const job = { target, pcm, picture: target };
      if (++age < length && !transition.cut) {
        const slot = workers[(age - 1) % workers.length];
        if (age <= workers.length) slot.source = source;
        job.transition = transition;
        job.picture = null;
        if (!slot.failed && slot.jobs.length < 5) {
          slot.jobs.push(job);
          slot.worker.postMessage({
            previous: slot.source,
            next: target,
            missing,
            t: age / length,
          });
          slot.source = null;
        }
      }
      delay.push(job);
      return delay.length > reserve ? read() : null;
    },
    flush: () => (delay.length ? read() : null),
    close() {
      for (const { worker } of workers) void worker.terminate();
      console.log("Transitions cut for time", late);
    },
  };
}

// Ring down into D, A and E. The returning notes answer a fifth higher.
// Phase is integrated per sample so a quick reconnect can reverse the bend
// anywhere without resetting a voice or putting a click on the game bus.
export function tideSound() {
  let wet = 0,
    missing = false,
    age = 0,
    tail = 0;
  let left = 0,
    right = 0,
    lastL = 0,
    lastR = 0,
    transition = false;
  const notes = [146.8324, 220, 329.6276, 440, 659.255];
  const phase = new Float64Array(notes.length);
  const ring = new Float64Array(notes.length);
  const decay = Math.exp(-1 / (hz * 0.59));
  return (pcm, lost) => {
    if (!lost && !transition) {
      lastL = pcm.readInt16LE(pcm.length - 4);
      lastR = pcm.readInt16LE(pcm.length - 2);
      return pcm;
    }
    if (lost !== missing) {
      missing = lost;
      age = 0;
      transition = true;
      if (lost) {
        left = lastL;
        right = lastR;
      }
    }
    const out = Buffer.allocUnsafe(pcm.length);
    for (let i = 0; i < pcm.length; i += 4, age++) {
      const t = age / hz;
      wet = Math.min(1, Math.max(0, wet + (lost ? 1 / 0.52 : -1 / 0.72) / hz));
      let l = 0,
        r = 0;
      for (let n = 0; n < notes.length; n++) {
        const strike = age - (lost ? 4 - n : n) * 3400;
        ring[n] *= decay;
        if (strike >= 0 && strike < 960) ring[n] += (lost ? 0.65 : 1) / 960;
        const detune = 0.002 * Math.sin(phase[n] * 0.003 + n);
        phase[n] += ((tau * notes[n]) / hz) * (1.5 - 0.5 * ease(wet) + detune);
        const p = phase[n];
        const a = (n < 3 ? 760 * ease(wet) : 0) + ring[n] * (1650 - n * 135);
        const tone =
          a *
          (Math.sin(p + 0.24 * ring[n] * Math.sin(2.01 * p)) +
            0.16 * ring[n] * Math.sin(3.012 * p));
        const pan = 0.5 + 0.28 * Math.sin(n * 2.4 + p * 0.001);
        l += tone * Math.sqrt(1 - pan);
        r += tone * Math.sqrt(pan);
      }
      const dry = lost ? 0 : ease(t / 0.63);
      const fade = lost ? 1 : 1 - ease((t - 1.25) / 0.55);
      const gain = fade * ease(++tail / hz / 0.04);
      const release = lost ? 1 - ease(t / 0.006) : 0;
      const sample = (x) => Math.max(-32768, Math.min(32767, Math.round(x)));
      lastL = sample(left * release + gain * l + dry * pcm.readInt16LE(i));
      lastR = sample(right * release + gain * r + dry * pcm.readInt16LE(i + 2));
      out.writeInt16LE(lastL, i);
      out.writeInt16LE(lastR, i + 2);
    }
    if (!lost && age >= hz * 1.8) {
      transition = false;
      tail = 0;
      ring.fill(0);
    }
    return out;
  };
}
