// 🎙️ Hands-free Aesel (2026-12-14, @jeffrey: "can we work on rax auto translating our microphone info
// and also taking in 'aesel' words and recognizing them so i can speak aesel requests without a hold to
// talk button?", "it should play a chord / little series of tones whenever it hears aesel", "then
// translate that into a ticket right? … after i 'stop' speaking / the pause").
// Words are heard on the device: the Mac app's own recogniser (Captions in aesthetic_computerApp.swift,
// on-device where macOS can, fed only while someone is speaking), or a browser's SpeechRecognition with
// processLocally. What leaves the machine: the words after "aesel", as a chat line the server keeps as an
// ask (aesel-queue.mjs), and the recording of that span, kept privately in Spaces (voice-tape.mjs,
// ask-audio.mjs; 2026-12-14, @jeffrey: "keep audio too"). A browser that cannot hear on the device is
// used only after `/voice cloud`.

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

// The microphone and a recogniser, on or off. `native`: the Mac app's captions are there (MicMeter
// hears through them); otherwise a browser SpeechRecognition, on the device unless `cloud` is allowed.
export class VoiceAsk {
  // onChange(on, captionsOnly) controls the ask recording. Captions never need one.
  // onIdle: () → listening ended itself after IDLE_MS without the wake word (`heard()` puts that off).
  constructor({ listener, native = null, storage = globalThis.localStorage, onWords = () => {}, onChange = () => {}, onIdle = () => {}, idleMs = IDLE_MS, timers = { setTimeout: (f, ms) => setTimeout(f, ms), clearTimeout: t => clearTimeout(t) } } = {}) {
    Object.assign(this, { listener, native, storage, onWords, onChange, onIdle, idleMs, timers });
    this.idle = null;
    this.wanted = this.read('rax:voice') === 'on';
    this.cloud = this.read('rax:voice-cloud') === '1';
    this.captionsOnly = false;
    this.allowed = false; // (the keeper, signed in)
    this.visible = true;
    this.hint = null;
    this.level = 0;
    this.rec = null;
    this.tries = 0;
    this.words = ''; // (what the recogniser hears right now, for the keeper's own HUD only: never sent)
    this.wordsAt = 0;
  }

  // The last words heard, while fresh (WORDS_MS), tail first when long; else ''.
  interim(now) { return this.on && this.words && now - this.wordsAt < WORDS_MS ? this.words : ''; }
  hearing(text) {
    const words = String(text || '').trim().replace(/\s+/g, ' ');
    if (words && this.captionsOnly) this.heard();
    if (words) this.onWords(words); // render the complete line before shortening the meter label
    this.words = words.length > WORDS_CHARS ? '…' + words.slice(-WORDS_CHARS) : words;
    this.wordsAt = performance.now();
  }

  read(key) { try { return this.storage?.getItem(key); } catch { return null; } }
  write(key, value) { try { value === null ? this.storage?.removeItem(key) : this.storage?.setItem(key, value); } catch {} }

  get on() { return this.wanted && this.allowed && this.visible; }

  // `/voice captions` displays speech for this session without arming asks.
  command(arg = '') {
    if (!this.allowed) return 'Voice asks are for the keeper, signed in';
    arg = arg.trim().toLowerCase();
    const captions = arg === 'captions';
    const toggle = !this.wanted;
    if (this.on && captions !== this.captionsOnly) {
      // Never reuse a partial transcript across caption and ticket modes.
      this.wanted = false;
      this.sync();
    }
    this.captionsOnly = captions;
    if (captions) this.wanted = true;
    else if (arg === 'cloud' || arg === 'local') {
      this.cloud = arg === 'cloud';
      this.write('rax:voice-cloud', this.cloud ? '1' : null);
      this.wanted = true;
    } else this.wanted = arg === 'on' ? true : arg === 'off' ? false : toggle;
    this.write('rax:voice', this.wanted && !captions ? 'on' : null);
    this.sync(true);
    if (!this.wanted) return 'Voice off';
    if (captions) return 'Live captions · Aesel requests off';
    return this.native ? 'Voice on: say "aesel" and then what you want' :
      this.cloud ? 'Voice on (your browser\'s speech service hears it): say "aesel" and then what you want' :
        'Voice on: say "aesel" and then what you want';
  }

  allow(allowed) { if (this.allowed !== !!allowed) { this.allowed = !!allowed; this.sync(); } }
  show(visible) { if (this.visible !== !!visible) { this.visible = !!visible; this.sync(); } }

  // gesture: called from a key press, when a browser may be asked to fetch its on-device model.
  // The wake word was heard, or an ask sent: the idle wait starts again.
  heard() {
    this.timers.clearTimeout(this.idle);
    this.idle = this.on ? this.timers.setTimeout(() => this.sleep(), this.idleMs) : null;
  }

  sleep() {
    this.idle = null;
    if (!this.on) return;
    this.wanted = false;
    this.write('rax:voice', null);
    this.sync();
    this.onIdle();
  }

  sync(gesture = false) {
    this.onChange(this.on, this.captionsOnly);
    if (!this.on) {
      this.timers.clearTimeout(this.idle);
      this.idle = null;
      this.words = '';
      this.listener.discard();
    } else if (!this.idle) this.heard();
    if (this.native) {
      this.native.hearAlways(this.on);
      this.hint = this.on ? (this.captionsOnly ? 'captions' : 'say aesel') : null;
      return;
    }
    if (this.on && !this.rec) void this.start(gesture);
    else if (!this.on && this.rec) this.stop();
    if (!this.on) this.hint = null;
  }

  // The Mac app's guess at what is being said (an `ac:caption` event).
  caption({ text, final } = {}) {
    if (!this.native || !this.on) return;
    this.hearing(text);
    if (!this.captionsOnly) this.listener.hear(text, !!final);
  }

  async start(gesture) {
    const Recognition = globalThis.SpeechRecognition || globalThis.webkitSpeechRecognition;
    if (!Recognition) { this.hint = 'no voice here'; return; }
    const rec = this.rec = new Recognition();
    const lang = 'en-US';
    Object.assign(rec, { continuous: true, interimResults: true, lang, maxAlternatives: 1 });
    let local = false;
    if ('processLocally' in rec && typeof Recognition.available === 'function') {
      const options = { langs: [lang], processLocally: true };
      let state = await Recognition.available(options).catch(() => 'unavailable');
      if ((state === 'downloadable' || state === 'downloading') && gesture && typeof Recognition.install === 'function') {
        this.hint = 'voice loading';
        state = await Recognition.install(options).then(ok => ok ? 'available' : 'unavailable').catch(() => 'unavailable');
      }
      if (state === 'available') { rec.processLocally = true; local = true; }
      else if (state === 'downloadable' || state === 'downloading') this.hint = 'type /voice';
    }
    if (this.rec !== rec) return;
    if (!local && (!this.cloud || this.captionsOnly)) {
      this.rec = null;
      this.hint = this.captionsOnly ? 'no local captions' : this.hint === 'type /voice' ? this.hint : 'voice: /voice cloud';
      return;
    }
    rec.onresult = (e) => {
      if (this.rec !== rec || !this.on) return;
      let text = '';
      for (const result of e.results) text += ' ' + (result[0]?.transcript || '');
      this.hearing(text);
      if (!this.captionsOnly) this.listener.hear(text);
    };
    rec.onerror = (e) => {
      if (this.rec !== rec) return;
      if (e.error === 'not-allowed' || e.error === 'service-not-allowed') { this.hint = 'mic denied'; this.wanted = false; }
      else if (e.error === 'language-not-supported') { this.hint = 'voice: no english'; this.wanted = false; }
    };
    rec.onend = () => {
      if (this.rec !== rec) return;
      this.listener.end();
      this.level = 0;
      this.rec = null;
      if (!this.on) return;
      // (A recogniser stops itself after a while of quiet: begun again, more slowly if it keeps stopping at once.)
      const wait = Math.min(8000, 250 * 2 ** this.tries++);
      setTimeout(() => { if (this.on && !this.rec) void this.start(false); }, wait);
    };
    rec.onstart = () => { if (this.rec === rec) { this.tries = 0; this.hint = this.captionsOnly ? 'captions' : 'say aesel'; } };
    try { rec.start(); } catch { this.rec = null; this.hint = 'voice failed'; }
  }

  stop() {
    const rec = this.rec;
    this.rec = null;
    this.level = 0;
    try { rec?.abort(); } catch {}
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
export async function connectFF1Voice({ start, check, resume, previous }, { update, ask, cue }) {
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
        if (now - held >= 1200) { toggle(!enabled); latched = true; }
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
