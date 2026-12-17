// Private live captions and opt-in hands-free Aesel requests.
import { MicMeter } from './mic-meter.mjs';
import { recognizeSpeech } from './browser-speech.mjs';

// How the wake word comes out of a recogniser that has never heard it.
export const WAKE = /^(aesel|esel|easel|ezel|aisel|aysel|eisel|isel|a-?sel|acell|asell)('?s)?$/;
const CANCEL = /^(never ?mind|cancel|forget it|nothing)$/;
export const PAUSE_MS = 1400; // (still for this long after words: the ask is done)
export const WAKE_WAIT_MS = 5000; // (only "aesel" and then nothing: given up after this)
// 💤 Listening ends by itself after this long without "aesel" (2026-12-14, @jeffrey: "spoken ends it or just an idle").
export const IDLE_MS = 10 * 60 * 1000;
export const WORDS_MS = 3000, WORDS_CHARS = 40; // (the words being heard fade from the HUD after this; only their tail shows)

const words = (text) => String(text || '').toLowerCase().replace(/[^a-z0-9' -]+/g, ' ').split(/\s+/).filter(Boolean);
const tidy = (text) => String(text || '').replace(/[^\x20-\x7e]/g, ' ').replace(/^[\s,.:;!?-]+/, '').replace(/\s+/g, ' ').trim().slice(0, 130);

// The listening itself, with no microphone: fed each guess at what the current stretch of speech says
// (`hear(text, final)`), it says when it hears the wake word and, after the pause, what was asked.
export class WakeListener {
  constructor({ onWake = () => {}, onAsk = () => {}, onCancel = () => {}, onHeard = () => {}, pauseMs = PAUSE_MS, wakeWaitMs = WAKE_WAIT_MS, timers = { setTimeout: (f, ms) => setTimeout(f, ms), clearTimeout: t => clearTimeout(t) } } = {}) {
    Object.assign(this, { onWake, onAsk, onCancel, onHeard, pauseMs, wakeWaitMs, timers });
    this.used = 0; // (words of this stretch already spent on an ask, or before it)
    this.awake = false;
    this.ask = '';
    this.timer = null;
  }

  hear(text, final = false) {
    const all = String(text || '').trim().split(/\s+/).filter(Boolean);
    if (all.length < this.used) this.used = all.length; // (the recogniser took words back)
    const fresh = all.slice(this.used);
    const at = fresh.findIndex((w, i) => WAKE.test(words(w)[0] || '') || (i && WAKE.test(words(fresh[i - 1] + fresh[i]).join(''))));
    if (at < 0 && !this.awake) {
      if (final) this.used = 0;
      return;
    }
    if (at >= 0 && !this.awake) { this.awake = true; this.onWake(); }
    if (at >= 0) this.ask = tidy(fresh.slice(at + 1).join(' '));
    this.onHeard(this.ask);
    this.timers.clearTimeout(this.timer);
    if (final) return this.done(0);
    this.timer = this.timers.setTimeout(() => this.done(all.length), this.ask ? this.pauseMs : this.wakeWaitMs);
  }

  // A stretch of speech is over (the recogniser stopped or said it was final): an ask in it goes now.
  end() {
    this.timers.clearTimeout(this.timer);
    if (this.awake) this.done(0);
    this.used = 0;
  }

  // Losing the mic discards a partial request, including its pause timer.
  discard(used = 0) {
    this.timers.clearTimeout(this.timer);
    this.timer = null;
    this.awake = false;
    this.ask = '';
    this.used = used;
  }

  done(used) {
    const ask = this.ask;
    this.discard(used);
    if (ask && !CANCEL.test(ask.toLowerCase().replace(/[^a-z ]/g, '').trim())) this.onAsk(ask);
    else this.onCancel();
  }
}

// Mic power is session-only. Chat can select how to listen, but only the
// M key or a tap on the meter starts a new capture.
export class VoiceAsk {
  constructor({ listener, mic = new MicMeter(), recognize = recognizeSpeech, onWords = () => {}, onSamples = () => {},
    onStop = () => {}, onIdle = () => {}, idleMs = IDLE_MS, timers = globalThis } = {}) {
    Object.assign(this, { listener, mic, recognize, onWords, onSamples, onStop, onIdle, idleMs, timers });
    this.allowed = false;
    this.visible = true;
    this.session = null;
    this.mode = 'captions';
    this.hint = null;
    this.words = '';
  }

  get on() { return !!this.session; }
  get captionsOnly() { return this.mode === 'captions'; }
  get level() { return this.mic.level; }

  allow(allowed) { this.allowed = !!allowed; if (!allowed) this.stop(); }
  show(visible) { this.visible = !!visible; if (!visible) this.stop(); }
  interim(now) { return this.on && now - this.wordsAt < WORDS_MS ? this.words : ''; }

  command(arg = '') {
    if (!this.allowed || !this.visible) return 'Voice requires the signed-in keeper';
    arg = arg.trim().toLowerCase();
    if (arg === 'off' || (!arg && this.on)) {
      this.stop();
      return 'Voice off';
    }
    if (!['', 'on', 'captions', 'cloud', 'local'].includes(arg)) return '/voice captions, on, local, cloud or off';
    const mode = arg === 'cloud' || arg === 'captions' ? arg : 'local';
    if (mode !== this.mode) this.stop();
    this.mode = mode;
    const name = this.captionsOnly ? 'Private captions' : mode === 'cloud' ? 'Aesel with browser speech service' : 'Aesel voice requests';
    return name + (this.on ? ' on' : ' · Press M or tap the mic to start');
  }

  toggle() {
    if (this.on) return this.stop();
    if (!this.allowed || !this.visible) return;
    const session = this.session = new AbortController();
    this.hint = 'waiting';
    this.heard();
    void this.start(session);
  }

  async start(session) {
    const { signal } = session;
    let feed;
    const fail = hint => {
      if (signal.aborted) return;
      this.stop();
      this.hint = hint;
    };
    try {
      const input = await this.mic.open((samples, rate) => {
        if (signal.aborted) return;
        if (!this.captionsOnly) this.onSamples(samples, rate);
        feed?.(samples);
      }, () => fail('mic ended'));
      if (signal.aborted) return;
      this.hint = 'loading';
      await this.recognize({
        ...input, signal, cloud: this.mode === 'cloud',
        onError: fail,
        onLoading: () => {
          if (signal.aborted) return;
          feed = null;
          this.hint = 'loading';
        },
        onReady: accept => {
          if (signal.aborted) return;
          feed = accept;
          this.hint = null;
        },
        onWords: (text, final) => {
          if (signal.aborted) return;
          const line = String(text || '').trim().replace(/\s+/g, ' ');
          if (line) {
            this.words = line.length > WORDS_CHARS ? '…' + line.slice(-WORDS_CHARS) : line;
            this.wordsAt = performance.now();
            this.onWords(line);
            if (this.captionsOnly) this.heard();
          }
          if (!this.captionsOnly) this.listener.hear(line, final);
        },
      });
    } catch (error) {
      fail(error.name === 'NotAllowedError' ? 'denied' : error.name === 'NotReadableError' ? 'busy' : 'unavailable');
    }
  }

  heard() {
    this.timers.clearTimeout(this.idle);
    if (this.on) this.idle = this.timers.setTimeout(() => { this.stop(); this.onIdle(); }, this.idleMs);
  }

  stop() {
    const session = this.session;
    this.session = null;
    this.mode = 'captions';
    this.hint = null;
    if (!session) return;
    session.abort();
    this.mic.close();
    this.timers.clearTimeout(this.idle);
    this.listener.discard();
    this.words = '';
    this.onStop();
  }
}

// Private mic words use the same line, word clock and speaker as voiced chat.
// They never enter chat history, replay, or the room socket.
export class LiveSpeech {
  clear() { this.line = null; }
  hear(raw, now = performance.now()) {
    const text = String(raw || '').trim().replace(/\s+/g, ' ').slice(-500);
    if (!text) return this.clear();
    const parts = text.split(' ');
    const old = this.line?.vox.words || [];
    let first = 0;
    while (first < parts.length && old[first]?.w === parts[first]) first++;
    this.start = Math.min(first, parts.length - 1);
    this.at = now;
    const words = parts.map((w, i) => ({ w, s: (i - this.start) * .12, e: (i + 1 - this.start) * .12 }));
    words.at(-1).e = WORDS_MS / 1000;
    this.line = { text, vox: { words } };
  }
  frame(now, room, seat, handle) {
    if (!this.line || now - this.at >= WORDS_MS) { this.clear(); return null; }
    const seconds = Math.max(0, now - this.at) / 1000;
    const line = Object.assign(this.line, { room, seat, handle });
    const word = Math.min(line.vox.words.length - 1, this.start + Math.floor(seconds / .12));
    return { line, word, seconds, local: true };
  }
}

// The operator helper stays in the FF1's player session. Only a verified,
// visible keeper session can open a stream or submit a final, addressed line.
export async function connectFF1Voice({ start, check, resume, previous }, { update, ask, cue, reserveR3 }) {
  if (window !== top || location.origin !== 'https://rax.ac') return;
  if (resume && (performance.timeOrigin === previous ||
      performance.getEntriesByType('navigation')[0]?.type !== 'reload')) return;
  const grant = window.raxMicrophoneGrant?.();
  function current() {
    if (!grant || document.hidden || window.raxMicrophoneGrant?.() !== grant) return false;
    const state = window.rax?.state();
    return state?.connected && state.you?.handle?.toLowerCase() === 'jeffrey';
  }
  let renewed = -Infinity;
  async function verify() {
    if (!current()) return false;
    const response = await fetch('/microphone-access', {
      headers: { Authorization: 'Bearer ' + grant }, cache: 'no-store',
      redirect: 'error', signal: AbortSignal.timeout(1500),
    }).catch(() => null);
    if (response?.status !== 204 || !current()) return false;
    renewed = performance.now();
    return true;
  }
  if (!await verify()) return;
  const voiceHoldMs = 1200;
  if (!check) reserveR3?.(voiceHoldMs);
  let enabled = start, deadline = resume || Date.now() + IDLE_MS, held = 0, latched = false;
  let result = '', watchdog, closed = false, leaving = false, greeted = false;
  const wake = () => { if (!greeted) cue('heard'); greeted = true; deadline = Date.now() + IDLE_MS; };
  const listener = new WakeListener({
    onWake: wake,
    onCancel() { greeted = false; cue('cancel'); },
    onAsk(text) {
      if (closed || !enabled || !current()) return;
      const command = text.replace(/[.!?,]+$/, '').trim().toLowerCase();
      if (check && command !== 'status') { result = 'ignored'; return; }
      if (['voice off', 'stop listening', 'stop'].includes(command)) return toggle(false);
      const status = command === 'status';
      ask(status ? 'status' : text);
      result = status ? 'status' : 'sent';
      cue('taken');
    },
  });
  function toggle(on) {
    enabled = on;
    listener.end();
    greeted = false;
    deadline = Date.now() + IDLE_MS;
    cue(on ? 'heard' : 'sleep');
  }
  function close() {
    closed = true;
    if (!check) reserveR3?.(0);
    clearTimeout(watchdog);
    listener.end();
    update(null);
    window.removeEventListener('pagehide', leave);
  }
  function leave() { leaving = true; close(); }
  window.addEventListener('pagehide', leave);
  return async function receive({ level = 0, text, final = false, end, error }) {
    if (leaving) return { leaving };
    if (closed || end || !current()) { close(); return null; }
    const now = performance.now();
    clearTimeout(watchdog);
    watchdog = setTimeout(close, 5000);
    result = '';
    if (!check) {
      // R3 alone. Releasing L3 after the debug chord must never arm the mic.
      const buttons = [...navigator.getGamepads()].find(p => p?.connected && p.mapping === 'standard')?.buttons;
      if (!buttons?.[11]?.pressed) { held = 0; latched = false; }
      else if (buttons.some((b, i) => i !== 11 && b.pressed)) latched = true;
      else if (!latched) {
        held ||= now;
        if (now - held >= voiceHoldMs) { toggle(!enabled); latched = true; }
      }
    }
    if (error || (enabled && Date.now() >= deadline)) toggle(false);
    if (enabled && (final || now - renewed >= 3000) && !await verify()) { close(); return null; }
    if (closed) return null;
    if (enabled && text) {
      const parts = words(text);
      const offset = /^(hey|okay|ok)$/.test(parts[0]) ? 1 : 0;
      const name = w => WAKE.test(w) || /^(eazle|easle|ezl)$/.test(w);
      const n = name(parts[offset]) ? 1 : name(parts.slice(offset, offset + 2).join('')) ? 2 : 0;
      if (n) wake();
      if (final) {
        // Interim hypotheses can change. Only the endpoint may submit an ask.
        const tail = n ? parts.slice(offset + n) : parts;
        if (n || listener.awake) listener.hear('aesel ' + tail.join(' '), !!tail.length);
        greeted = listener.awake;
      }
    }
    update(enabled ? { level, text } : null);
    return { enabled, result, deadline, page: performance.timeOrigin };
  };
}
