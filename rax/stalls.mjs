// 🧊 Stalls: when the picture stops for longer than a few frames, say what
// the main thread was doing. Numbers only: no handles, rooms, prompts or text.
//
// A stall is a gap between two frames. Its cause is the largest thing we can
// see inside the gap:
//   render / step  the frame before it ran long (drawing, or everything else)
//   socket:<type>  a message handler ran long (the kind of message is named)
//   starved        nothing of ours ran long: another script, a collection, the
//                  compositor, or the machine itself kept the frame away
// These observe a different clock from the frame callback:
//   net  the server went quiet (no snapshot for a sixth of a second)
//   gpu  the graphics card fell behind: a frame we handed it took this long
//        to be finished, with `queued` more waiting behind it
//   draw  callbacks ran but one or more produced no scene before the next submission
import { audioRow, CLIENT_AGENTS } from './audio-health.mjs';

export const QUIET_MS = 160;
export const STALL_MS = 50;
export const RENDER_SECTIONS = ['world', 'things', 'shadows', 'heads', 'bodies+wrist', 'drones', 'rounds', 'hud+card'];
export const SNOW_KEYS = ['simMs', 'simMaxMs', 'worldMs', 'worldMaxMs', 'cpuMs', 'cpuMaxMs', 'steps', 'stepsMax', 'boxesMax', 'late'];
export const FRAME_RING = 600; // (ten seconds at 60)
// 🐢 A frame this late dropped a refresh without stopping the picture (wire.mjs counts the same as `long`). A pace row says what they were while they are few: more than SLOW_KEPT in five seconds is a slow page, and its fps says so.
export const SLOW_MS = 25, SLOW_KEPT = 40;
const SLOW_CAUSES = ['render', 'step', 'socket', 'starved'];
const TYPES = new Set(['welcome', 'role', 'presence', 'handle-history', 'braincells', 'chalk', 'chalk-ops',
  'dev-log', 'pong', 'identity', 'objects', 'jobs', 'build-accepted', 'build-result', 'snapshot']);

export function cause({ gap, work = 0, render = 0, message = 0, messageType = '' }) {
  if (work >= gap / 2) return render >= work / 2 ? 'render' : 'step';
  if (message >= gap / 2) return `socket:${TYPES.has(messageType) ? messageType : 'other'}`;
  return 'starved';
}

export class Stalls {
  constructor({ send = () => {}, now = () => performance.now(), audio, snow } = {}) {
    this.send = send;
    this.snow = snow;
    this.audio = audio;
    this.now = now;
    this.list = []; // The newest few, for the HUD.
    this.count = 0;
    this.lastAt = null; // The frame before this one, on the frame clock.
    this.lastSubmit = null;
    this.callbacks = 0; // Watched callbacks since the last submitted scene.
    this.work = 0; // What that frame cost, and its parts.
    this.render = 0;
    this.predict = 0;
    this.message = 0; // Handler time since that frame, and its longest kind.
    this.messageMax = 0;
    this.messageType = '';
    this.sentAt = -1e9;
    this.sent = 0;
    this.unsent = []; // Rows waiting for an open socket and the rate limit.
    this.context = {};
    this.heardAt = 0; // The last snapshot, on our clock.
    this.gpuWorst = 0; // The slowest frame of a slow run on the card, and when the run began.
    this.gpuQueued = 0;
    this.gpuAt = 0;
    // 🎞️ Every frame, not only the stalls: the gap before it and what the frame before it cost, five numbers a frame in one fixed ring (no garbage), read by `frames()` for a slow stretch that never stalls (2026-11-30: thirty a second as the heads came).
    this.ring = new Float32Array(FRAME_RING * 5);
    this.windowMs = 0;
    this.windowFrames = 0;
    this.watchedMs = 0;
    this.below60Ms = 0;
    this.lastPaceMs = 0;
    this.sectionTotals = new Float64Array(RENDER_SECTIONS.length);
    this.draws = this.renderTotal = this.triangleTotal = this.gpuMax = 0;
    this.presentMax = this.pendingMax = 0;
    this.sectionPeaks = new Float64Array(RENDER_SECTIONS.length); // (a section that is quick on average and long once a second shows here)
    this.workMax = this.renderMax = 0;
    this.slowCauses = new Uint16Array(SLOW_CAUSES.length);
    this.slowAt = new Float64Array(SLOW_KEPT);
    this.slowCount = this.slowWork = this.slowRender = this.slowMessage = this.slowWait = 0;
    this.ringAt = 0;
    this.ringCount = 0;
  }
  // Count a row and queue it: a stall during a dead socket is still reported.
  record(row) {
    this.count++;
    this.list = [...this.list, row].slice(-4);
    if (this.unsent.length < 40) this.unsent.push({ row, at: this.now() });
  }
  // A few a second at most, and a ceiling for the whole visit.
  flush() {
    const t = this.now();
    if (!this.unsent.length || t - this.sentAt <= 250 || this.sent >= 400) return;
    const { row, at } = this.unsent[0];
    if (this.send({ type: 'stall', ...row, ago: Math.round(t - at) }) === false) return;
    this.unsent.shift();
    this.sentAt = t;
    this.sent++;
  }
  // A snapshot arrived. A long silence before it is the network's stall.
  heard(extraTickMs = 0) {
    const t = this.now();
    const quiet = this.heardAt ? t - this.heardAt : 0;
    this.heardAt = t;
    if (this.watched && this.quietWatched && quiet >= QUIET_MS + extraTickMs)
      this.record({ gap: Math.round(quiet), ...this.context, cause: 'net' });
    this.quietWatched = this.watched;
  }
  // The card finished some frames; `ms` is the slowest of them, hand-off to
  // done. A slow run is one row (its worst), closed when the card catches up
  // or after a second of it.
  gpu(ms, queued = 0) {
    const t = this.now();
    if (this.watched && ms >= STALL_MS) {
      if (!this.gpuWorst) this.gpuAt = t;
      if (ms > this.gpuWorst) this.gpuWorst = ms;
      this.gpuQueued = Math.max(this.gpuQueued, queued);
      if (t - this.gpuAt < 1000) return;
    }
    if (!this.gpuWorst) return;
    this.record({ gap: Math.round(this.gpuWorst), queued: this.gpuQueued, ...this.context, cause: 'gpu' });
    this.gpuWorst = this.gpuQueued = 0;
  }
  // 🐢 A late frame, counted for the pace row as a stall is blamed: what the frame before it cost, how long this one waited to be run, and when it came (a cause that keeps a clock shows its period).
  slowed(at, gap) {
    const why = cause({ gap, work: this.work, render: this.render, message: this.message }).split(':')[0];
    this.slowCauses[SLOW_CAUSES.indexOf(why)]++;
    if (this.slowCount < SLOW_KEPT) this.slowAt[this.slowCount] = at;
    this.slowCount++;
    this.slowWork += this.work;
    this.slowRender += this.render;
    this.slowMessage += this.message;
    this.slowWait += Math.max(0, this.now() - at);
  }
  // The late frames of one pace row, and a clean count for the next.
  slowRow() {
    const n = this.slowCount, mean = (sum) => Math.round(100 * sum / n) / 100;
    let row = null;
    if (n && n <= SLOW_KEPT) {
      row = { frames: n, ...Object.fromEntries(SLOW_CAUSES.map((key, i) => [key, this.slowCauses[i]])),
        workMs: mean(this.slowWork), renderMs: mean(this.slowRender), messageMs: mean(this.slowMessage), waitMs: mean(this.slowWait) };
      // (The middle distance between them: about a thousand is something that happens once a second.)
      const between = Array.from(this.slowAt.subarray(1, n), (t, i) => t - this.slowAt[i]).sort((a, b) => a - b);
      if (between.length > 1) row.everyMs = Math.round(between[between.length >> 1]);
    }
    this.slowCauses.fill(0);
    this.slowCount = this.slowWork = this.slowRender = this.slowMessage = this.slowWait = 0;
    return row;
  }
  // A socket handler finished.
  handled(type, ms) {
    this.message += ms;
    if (ms > this.messageMax) {
      this.messageMax = ms;
      this.messageType = type;
    }
  }
  // A frame begins. `watching` is false while nobody is looking (a hidden tab,
  // a parked or resting world), so a throttled timer is never called a stall.
  begin(at, watching, context = {}) {
    const gap = this.lastAt === null ? 0 : at - this.lastAt;
    if (!watching || !this.watched) {
      this.lastSubmit = null;
      this.callbacks = 0;
    }
    if (watching) this.callbacks++;
    if (watching && this.watched && gap >= STALL_MS) {
      const row = {
        gap: Math.round(gap),
        work: Math.round(this.work),
        render: Math.round(this.render),
        predict: Math.round(this.predict),
        message: Math.round(this.message),
        messageType: TYPES.has(this.messageType) ? this.messageType : '',
        late: Math.round(Math.max(0, this.now() - at)), // How long the frame waited to be run.
        ...context,
      };
      row.cause = cause(row);
      this.record(row);
    }
    if (watching && this.watched && gap > 0) {
      if (gap > SLOW_MS) this.slowed(at, gap);
      this.windowMs += gap;
      this.windowFrames++;
      if (this.windowMs >= 1000) {
        // Match the integer FPS readout. Timer jitter and 59.94 Hz both round to 60.
        const fps = Math.round(1000 * this.windowFrames / this.windowMs);
        this.watchedMs += this.windowMs;
        if (fps < 60) this.below60Ms += this.windowMs;
        if (this.watchedMs - this.lastPaceMs >= 5000) {
          const health = this.audio?.(), audio = health?.summary();
          if (audio?.fault && CLIENT_AGENTS.includes(context.agent)) audio.agent = context.agent;
          const timings = {};
          if (this.draws) {
            const mean = (sum) => Math.round(100 * sum / this.draws) / 100;
            timings.draws = this.draws;
            timings.renderMs = mean(this.renderTotal);
            timings.triangles = Math.round(this.triangleTotal / this.draws);
            timings.sectionMs = Object.fromEntries(RENDER_SECTIONS.map((key, i) => [key, mean(this.sectionTotals[i])]));
            if (this.gpuMax > 0) timings.gpuMaxMs = Math.round(this.gpuMax * 100) / 100;
            if (this.presentMax) timings.presentMaxMs = Math.round(this.presentMax * 100) / 100;
            if (this.pendingMax) timings.gpuPendingMax = this.pendingMax;
            const peak = (ms) => Math.round(ms * 100) / 100;
            timings.workMaxMs = peak(this.workMax);
            timings.renderMaxMs = peak(this.renderMax);
            timings.sectionMaxMs = Object.fromEntries(RENDER_SECTIONS.map((key, i) => [key, peak(this.sectionPeaks[i])]));
            this.presentMax = this.pendingMax = this.workMax = this.renderMax = 0;
            this.sectionPeaks.fill(0);
            this.sectionTotals.fill(0);
            this.draws = this.renderTotal = this.triangleTotal = this.gpuMax = 0;
          }
          const slow = this.slowRow(), snow = this.snow?.();
          const sent = this.send({ type: 'frame-pace', fps, ...timings, ...(audio && {audio}), ...(slow && { slow }), ...(snow && { snow }), watchedMs: Math.round(this.watchedMs),
            below60Ms: Math.round(this.below60Ms), qualityLevel: context.qualityLevel, backend: context.backend });
          // send() declines when the socket is congested. Retain evidence
          // through the next one-second window instead of dropping the fault.
          if (sent !== false) {
            this.lastPaceMs = this.watchedMs;
            if (audio) health.clear();
          }
        }
        this.windowMs = this.windowFrames = 0;
      }
      const i = (this.ringAt % FRAME_RING) * 5, r = this.ring;
      r[i] = gap; r[i + 1] = this.work; r[i + 2] = this.render; r[i + 3] = this.predict; r[i + 4] = this.message;
      this.ringAt++;
      this.ringCount = Math.min(FRAME_RING, this.ringCount + 1);
    }
    this.lastAt = at;
    this.watched = watching;
    if (!watching) this.quietWatched = false;
    this.context = context;
    this.flush();
    this.message = this.messageMax = 0;
    this.messageType = '';
  }
  // Only a successful scene handoff gets here. Measure until recovery so one
  // broken spawn animation is one row with its full duration.
  submitted() {
    if (!this.watched) return;
    const at = this.now();
    if (this.lastSubmit !== null && this.callbacks > 1) {
      this.record({ ...this.context, cause: 'draw', gap: Math.round(at - this.lastSubmit), missed: this.callbacks - 1 });
    }
    this.callbacks = 0;
    this.lastSubmit = at;
  }
  // The frame's own cost, once it is drawn.
  end({ work = 0, render = 0, predict = 0, sections, triangles = 0, gpuMax = 0, presentMs = 0, gpuPending = 0 }) {
    if (this.watched && sections?.length === RENDER_SECTIONS.length) {
      this.draws++;
      this.renderTotal += render;
      this.triangleTotal += triangles;
      this.gpuMax = Math.max(this.gpuMax, gpuMax);
      this.presentMax = Math.max(this.presentMax, presentMs);
      this.pendingMax = Math.max(this.pendingMax, gpuPending);
      this.workMax = Math.max(this.workMax, work);
      this.renderMax = Math.max(this.renderMax, render);
      for (let i = 0; i < sections.length; i++) {
        this.sectionTotals[i] += sections[i];
        if (sections[i] > this.sectionPeaks[i]) this.sectionPeaks[i] = sections[i];
      }
    }
    this.work = work;
    this.render = render;
    this.predict = predict;
  }
  // 🎞️ The last `n` frames watched, summed up: how far apart they came, what they cost, and for those over `slow` ms what the time went to (as a stall's cause is found). Made only when asked.
  frames(n = 300, slow = 25) {
    const count = Math.min(n, this.ringCount), cols = [[], [], [], [], []], causes = {};
    for (let k = 0; k < count; k++) {
      const i = ((this.ringAt - 1 - k + FRAME_RING * 4) % FRAME_RING) * 5;
      for (let c = 0; c < 5; c++) cols[c].push(this.ring[i + c]);
      const gap = this.ring[i];
      if (gap > slow) { const why = cause({ gap, work: this.ring[i + 1], render: this.ring[i + 2], message: this.ring[i + 4] }); causes[why] = (causes[why] || 0) + 1; }
    }
    const sum = (list) => { const s = [...list].sort((a, b) => a - b), at = (q) => +(s[Math.min(s.length - 1, Math.floor(s.length * q))] || 0).toFixed(1); return { p50: at(0.5), p95: at(0.95), max: at(1) }; };
    const [gap, work, render, predict, message] = cols;
    return { below60Ms: Math.round(this.below60Ms), watchedMs: Math.round(this.watchedMs), qualityLevel: this.context.qualityLevel,
      frames: count, fps: count ? +(1000 / (gap.reduce((a, b) => a + b, 0) / count)).toFixed(1) : 0, slow: gap.filter((g) => g > slow).length, gap: sum(gap), work: sum(work), render: sum(render), predict: sum(predict), message: sum(message), causes };
  }
  // One short line for the fps readout.
  note() {
    const last = this.list.at(-1);
    return last ? `${this.count} stalls ${last.gap}ms ${last.cause}` : '';
  }
}

// The server's side: a bounded, anonymous ring of what clients reported.
const NUMBERS = ['ago', 'gap', 'work', 'render', 'predict', 'message', 'late', 'building', 'objects', 'pending', 'rtt', 'queued', 'missed'];
const CAUSE = /^(render|step|starved|net|gpu|draw|socket:[a-z-]{1,20})$/;
const ENUMS = { backend: ['webgpu', 'webgl2', 'canvas2d'], agent: ['app', 'safari', 'chrome', 'firefox', 'opera', 'other'] };
function validQuality(level) {
  return Number.isInteger(level) && level >= 0 && level <= 4;
}
export function framePaceRow(data, { at = Date.now(), session = '' } = {}) {
  if (!Number.isSafeInteger(data.watchedMs) || data.watchedMs < 1000 ||
      !Number.isSafeInteger(data.below60Ms) || data.below60Ms < 0 || data.below60Ms > data.watchedMs ||
      !Number.isInteger(data.fps) || data.fps < 0 || data.fps > 1000 || !validQuality(data.qualityLevel)) return null;
  const row = { at, session, fps: data.fps, watchedMs: data.watchedMs, below60Ms: data.below60Ms, qualityLevel: data.qualityLevel };
  const audio = audioRow(data.audio);
  if (audio) row.audio = audio;
  if (ENUMS.backend.includes(data.backend)) row.backend = data.backend;
  // Older clients have no breakdown. Never echo arbitrary keys or strings.
  const ms = (v) => Number.isFinite(v) && v >= 0 && v <= 60000;
  if (Number.isInteger(data.draws) && data.draws > 0 && data.draws <= 10000 &&
      ms(data.renderMs) && RENDER_SECTIONS.every((k) => ms(data.sectionMs?.[k]))) {
    row.draws = data.draws;
    row.renderMs = data.renderMs;
    row.sectionMs = Object.fromEntries(RENDER_SECTIONS.map((k) => [k, data.sectionMs[k]]));
    if (ms(data.gpuMaxMs)) row.gpuMaxMs = data.gpuMaxMs;
    if (ms(data.presentMaxMs)) row.presentMaxMs = data.presentMaxMs;
    if (Number.isInteger(data.gpuPendingMax) && data.gpuPendingMax >= 0 && data.gpuPendingMax <= 64)
      row.gpuPendingMax = data.gpuPendingMax;
    if (Number.isInteger(data.triangles) && data.triangles >= 0 && data.triangles <= 1e8) row.triangles = data.triangles;
    if (ms(data.workMaxMs)) row.workMaxMs = data.workMaxMs;
    if (ms(data.renderMaxMs)) row.renderMaxMs = data.renderMaxMs;
    if (RENDER_SECTIONS.every((k) => ms(data.sectionMaxMs?.[k])))
      row.sectionMaxMs = Object.fromEntries(RENDER_SECTIONS.map((k) => [k, data.sectionMaxMs[k]]));
  }
  const slow = data.slow, count = (v) => Number.isInteger(v) && v >= 0 && v <= SLOW_KEPT;
  if (slow && slow.frames > 0 && count(slow.frames) && SLOW_CAUSES.every((k) => count(slow[k]))) {
    row.slow = { frames: slow.frames, ...Object.fromEntries(SLOW_CAUSES.map((k) => [k, slow[k]])) };
    for (const k of ['workMs', 'renderMs', 'messageMs', 'waitMs', 'everyMs']) if (ms(slow[k])) row.slow[k] = slow[k];
  }
  // ❄️ What the snow cost (snow-sim.mjs SnowTally).
  if (data.snow && SNOW_KEYS.every(k => ms(data.snow[k] ?? 0)) && SNOW_KEYS.some(k => data.snow[k] > 0))
    row.snow = Object.fromEntries(SNOW_KEYS.filter(k => data.snow[k] !== undefined).map(k => [k, data.snow[k]]));
  return row;
}
export function stallRow(data, { at = Date.now(), session = '', revision = '' } = {}) {
  if (!data || !CAUSE.test(data.cause || '')) return null;
  const row = { at, session, revision, cause: data.cause };
  for (const k of NUMBERS) {
    const v = data[k];
    if (Number.isFinite(v) && v >= 0) row[k] = Math.min(600000, Math.round(v));
  }
  if (row.cause === 'draw' ? !(row.missed >= 1 && row.gap > 0) : !(row.gap >= STALL_MS)) return null;
  if (row.ago) row.at = at - row.ago; // Held for a dead socket: when it happened, not when it landed.
  delete row.ago;
  if (TYPES.has(data.messageType)) row.messageType = data.messageType;
  for (const [k, allowed] of Object.entries(ENUMS)) if (allowed.includes(data[k])) row[k] = data[k];
  if (validQuality(data.qualityLevel)) row.qualityLevel = data.qualityLevel;
  row.hosted = data.hosted === true;
  return row;
}
