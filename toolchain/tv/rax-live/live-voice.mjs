import { execFile, spawn } from "node:child_process";

// Local neutral speaker only. Text goes to stdin without a shell or SSML.
// The output is a WAV on a pipe, never a host recording or playback device.
export async function readComment(text) {
  const wav = await new Promise((resolve, reject) => {
    const child = execFile(
      "espeak-ng",
      ["--stdout", "--stdin", "-b", "1", "-v", "en-us", "-s", "182"],
      { encoding: "buffer", timeout: 2000, maxBuffer: 512000 },
      (error, data) => (error ? reject(error) : resolve(data)),
    );
    child.stdin?.on("error", () => {});
    child.stdin?.end(text);
  });
  const audio = await monoPCM(wav, 6);
  // Skip overlong utterances instead of cutting a comment off mid-word.
  if (audio.length >= 6 * 96000) return null;
  return audio;
}

function monoPCM(input, seconds) {
  return new Promise((resolve, reject) => {
    const ff = spawn(
      "ffmpeg",
      [
        "-loglevel",
        "error",
        "-nostdin",
        "-protocol_whitelist",
        "pipe",
        "-i",
        "pipe:0",
        "-t",
        String(seconds),
        "-ac",
        "1",
        "-ar",
        "48000",
        "-f",
        "s16le",
        "pipe:1",
      ],
      { stdio: ["pipe", "pipe", "ignore"], timeout: 10000 },
    );
    const audio = [];
    ff.stdout.on("data", (b) => audio.push(b));
    ff.stdin.on("error", () => {});
    ff.on("error", reject);
    ff.on("close", (code) =>
      code === 0 && audio.length
        ? resolve(Buffer.concat(audio))
        : reject(Error("Audio decode failed")),
    );
    ff.stdin.end(input);
  });
}

// Local narrator has no body. Play through the same protected output as
// world sounds. Rax itself handles every player's voice, position and timing.
export function playComment(encoded) {
  const game = globalThis.raxSfx;
  globalThis.liveNarration?.stop();
  globalThis.liveNarration = null;
  if (!encoded || !game?.ready || globalThis.liveSpeaking?.()) return;
  globalThis.liveCalling?.stop(); // (a viewer's words come before the camera's own call: live-call.mjs)
  const raw = atob(encoded);
  const pcm = new DataView(Uint8Array.from(raw, c => c.charCodeAt(0)).buffer);
  const audio = game.audio, buffer = audio.createBuffer(1, raw.length / 2, 48000);
  const samples = buffer.getChannelData(0);
  for (let i = 0; i < samples.length; i++)
    samples[i] = pcm.getInt16(i * 2, true) / 32768;
  const source = audio.createBufferSource(), gain = audio.createGain();
  source.buffer = buffer;
  gain.gain.value = .65;
  source.connect(gain).connect(game.output);
  source.onended = () => {
    if (globalThis.liveNarration === source) globalThis.liveNarration = null;
    source.disconnect();
    gain.disconnect();
  };
  globalThis.liveNarration = source;
  source.start();
}

// Ease a drifting audio clock back to the picture with a small rate trim.
// Map both channels to the same fractional sample, with no block-edge jump.
function fitStereo(input, bytes) {
  const frame=Buffer.allocUnsafe(bytes);
  const step=(input.length-4)/(bytes-4);
  for(let i=0;i<bytes/4;i++) {
    const pos=i*step;
    const left=Math.min(Math.floor(pos),input.length/4-2);
    for (let side=0;side<=2;side+=2) {
      const a=input.readInt16LE(4*left+side), b=input.readInt16LE(4*left+side+4);
      frame.writeInt16LE(Math.round(a+(b-a)*(pos-left)),i*4+side);
    }
  }
  return frame;
}

// A busy browser can lose much more than 0.5% of its audio clock for a
// few seconds. Match the two stereo waveforms near the middle of a block,
// then crossfade across a short skip or repetition. Unchanged samples on
// both sides preserve pitch and continuity with the neighboring blocks.
function overlapStereo(input, bytes, direction) {
  const frames=bytes/4, span=Math.floor(frames/4);
  const start=Math.floor((frames-span)/2);
  const limit=direction<0 ? span : Math.min(span,input.length/4-frames);
  if (limit < span/2) return;
  let shift, best=Infinity;
  for(let k=limit;k>=span/2;k--) {
    const offset=k*direction;
    let cost=0;
    for(let i=start;i<start+span && cost<best;i+=5) {
      const a=4*i, b=4*(i+offset);
      const l=input.readInt16LE(a)-input.readInt16LE(b);
      const r=input.readInt16LE(a+2)-input.readInt16LE(b+2);
      cost+=l*l+r*r;
    }
    if(cost<best) {best=cost;shift=offset;}
    if(!best) break;
  }
  const out=Buffer.allocUnsafe(bytes);
  input.copy(out,0,0,4*start);
  for(let i=0;i<span;i++) {
    const w=.5-.5*Math.cos(Math.PI*i/(span-1));
    for(const side of [0,2]) {
      const at=4*(start+i)+side;
      const a=input.readInt16LE(at), b=input.readInt16LE(at+4*shift);
      out.writeInt16LE(Math.round(a+(b-a)*w),at);
    }
  }
  const tail=4*(start+span), consume=bytes+4*shift;
  input.copy(out,tail,tail+4*shift,consume);
  return {frame:out,consume};
}

// 48 kHz signed stereo. No gain, ducking, extra host track or mono fold.
export function mixer(fps, reserveSeconds = 0.15) {
  const rate = 48000 * 4, bytes = rate / fps;
  const reserve = Math.round(48000 * reserveSeconds) * 4;
  let input = Buffer.alloc(0), buffering = true, end, aligned = false;
  let inputPeak = 0, peak = 0, received = 0, underruns = 0, stereo = 0;
  let intervalPeak = 0, previousUnderruns = 0, retimed = 0;
  let sampleCursor, documentEpoch, outliers = 0, wake;
  const fullFrame = bytes + 4 * Math.round(bytes / 4 * .005);
  return {
    game(chunk, endMs, sampleEnd, epoch) {
      if (!chunk.length || chunk.length % 4) return;
      const consecutive = Number.isSafeInteger(sampleEnd) && Number.isFinite(epoch) &&
        epoch === documentEpoch && sampleEnd === sampleCursor + chunk.length / 4;
      sampleCursor = sampleEnd;
      documentEpoch = epoch;
      // Smooth the sub-quantum error in AudioContext.currentTime. A new
      // document or suspended context starts a different sample timeline.
      if (Number.isFinite(endMs)) {
        const expected = end + chunk.length * 1000 / rate;
        const slip = Math.abs(expected - endMs);
        if (slip < 90) {
          outliers = 0;
          end = expected + (endMs - expected) / 16;
        } else if (consecutive && slip <= 250 && outliers < 4) {
          // A busy renderer can delay JS timestamps while the worklet
          // delivers every sample in order. Trust that proof for <=85 ms.
          outliers++;
          end = expected;
        } else {
          outliers = 0;
          if (aligned) underruns++;
          end = endMs;
          input = Buffer.alloc(0);
          buffering = true;
          aligned = false;
        }
      } else end = undefined;
      for (let i = 0; i < chunk.length; i += 4) {
        const l = chunk.readInt16LE(i), r = chunk.readInt16LE(i + 2);
        inputPeak = Math.max(inputPeak, Math.abs(l), Math.abs(r));
        if (l !== r) stereo++;
      }
      received += chunk.length;
      // Chrome keeps delivering sound while the encoder is blocked.
      // Keep a bounded reserve until we know how far video fell behind.
      input = Buffer.concat([input, chunk]).subarray(-rate * .9);
      if (input.length >= rate * .1) buffering = false;
      if (wake && (!aligned || input.length >= fullFrame)) wake();
    },
    // A short scheduling stall can exhaust the reserve before the next
    // binding reaches Node. Only wait on an already running audio timeline.
    // The video due time stays unchanged so the pair catches up together.
    waitForFrame(ms) {
      if (!aligned || buffering || input.length >= fullFrame || !(ms > 0)) return;
      return new Promise(resolve => {
        const ready = () => {
          clearTimeout(timer);
          wake = undefined;
          resolve();
        };
        const timer = setTimeout(ready,Math.min(ms,120));
        wake = ready;
      });
    },
    stats() {
      const stats = { seconds: +(received / rate).toFixed(2), inputPeak, peak, underruns, stereo, retimed };
      peak = inputPeak = stereo = 0;
      return stats;
    },
    audioHealth() {
      const state = previousUnderruns !== underruns || buffering ? "gap" :
        intervalPeak >= 32767 ? "peak" : intervalPeak ? "ok" : "quiet";
      previousUnderruns = underruns;
      intervalPeak = 0;
      return state;
    },
    next(mute = false, lateMs = 0, due) {
      let consume = bytes, overlap;
      // Each overdue video frame still consumes its own PCM. Trimming
      // on arrival threw those samples away before the catch-up burst.
      if (Number.isFinite(end) && Number.isFinite(due)) {
        // Select the first sample at due - reserve. A burst of late packets
        // must never shrink the buffer permanently. Pass ordinary blocks
        // through unmodified. Small slips use a gentle rate trim. A sustained
        // slip uses pitch-preserving overlap before a hard reset is needed.
        const need = reserve + 4 * Math.round(48 * (end - due));
        const error = input.length - need;
        if (!aligned || Math.abs(error) > rate * .08) {
          if (error < -rate * .006) {
            if (aligned) underruns++;
            aligned = false;
            return Buffer.alloc(bytes);
          }
          if (error > 0) {
            if (aligned) underruns++;
            input = input.subarray(error);
          }
          aligned = !buffering;
        } else if (Math.abs(error) > rate * .012) {
          if (Math.abs(error) > rate * .024 && input.length >= bytes)
            overlap = overlapStereo(input,bytes,Math.sign(error));
          consume = overlap?.consume ?? bytes + Math.sign(error) * 4 * Math.round(bytes / 4 * .005);
        }
      } else {
        const lateFrames = Math.max(0, Math.ceil(lateMs * fps / 1000));
        const limit = reserve + lateFrames * bytes;
        if (input.length > limit) input = input.subarray(-limit);
      }
      if (!buffering && input.length < consume) {
        buffering = true;
        aligned = false;
        underruns++;
      }
      if (buffering) return Buffer.alloc(bytes);
      let frame = overlap?.frame ?? input.subarray(0, consume);
      input = input.subarray(consume);
      if (mute) return Buffer.alloc(bytes);
      if (consume !== bytes) {
        if (!overlap) frame = fitStereo(frame, bytes);
        retimed++;
      }
      let level = 0;
      for (let i = 0; i < bytes; i += 2)
        level = Math.max(level, Math.abs(frame.readInt16LE(i)));
      intervalPeak = Math.max(intervalPeak, level);
      peak = Math.max(peak,level);
      return frame;
    },
  };
}
