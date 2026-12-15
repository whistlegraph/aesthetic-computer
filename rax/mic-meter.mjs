// The FF1 meter samples a mono RMS window every 40 ms. Keep the same scale on Mac.
// 🗣️ (Only the AC Mac app hears words, and only while M is held: a browser's meter is the level alone.)
const captions = (on) => { try { window.webkit?.messageHandlers?.acCaptions?.postMessage({ on }); } catch {} };

// 🎙️ WebKit refuses the mic while the page's audio session is for playback only, and the AC prompt
// under rax sets it so when its sound starts (bios.mjs): "AudioSession category is not compatible
// with audio capture". The meter asks for play-and-record while it listens and gives playback back
// when it stops (2026-11-30).
const audioSession = (type) => { try { if (navigator.audioSession) navigator.audioSession.type = type; } catch {} };
// 🪟 One window of the Mac app listens for all of them (2026-12-05): each one open used to hold its own
// stream, and macOS ran its voice processing for every one. The windows queue for a lock (Web Locks,
// shared by an origin's pages); the one that has it listens and tells the rest its level, and when it
// closes or is hidden the next takes over.
const SHARED = 'rax-mic';
const RETRY = [1000, 2000, 4000, 8000]; // 🔁 a mic that drops or will not open is asked again, more slowly each time

// One 40 ms window's mean power → the eight-segment level, against a ceiling that follows the loudest
// lately (`state` keeps {ceiling, level}). Shared by the meter and /voice's tape (voice-tape.mjs).
export function meterStep(state, power) {
  const db = 10 * Math.log10(Math.max(1e-12, power));
  state.ceiling = Math.max(-32, Math.min(-12, Math.max(db, state.ceiling - 0.04)));
  return state.level = Math.min(8, Math.max(0, Math.ceil(8 * (db + 62) / (state.ceiling + 62))));
}

export class MicMeter {
  enabled = false;
  visible = false;
  hint = null;
  session = null;
  tries = 0;
  retryTimer = 0;

  // 🗣️ Push to talk: while M is held the Mac app listens for words (Captions). Only then: on-device
  // recognition of every sound the mic heard cost rax half its frames on an 8 GB Mac (2026-11-30).
  talking = false;
  talk(on) {
    on = !!(on && this.enabled && this.visible);
    if (this.talking === on) return;
    this.talking = on;
    this.tellCaptions();
  }

  // 🎙️ Or all the time, for hands-free Aesel (voice-ask.mjs): the app feeds its recogniser only while
  // someone is speaking, so the quiet costs nothing (2026-12-14).
  always = false;
  captionsOn = false;
  hearAlways(on) {
    this.always = !!on;
    this.tellCaptions();
  }
  tellCaptions() {
    const on = !!((this.talking || this.always) && this.enabled && this.visible);
    if (this.captionsOn === on) return;
    this.captionsOn = on;
    captions(on);
  }

  retry() {
    clearTimeout(this.retryTimer);
    if (!this.enabled || !this.visible) return;
    const wait = RETRY[Math.min(this.tries, RETRY.length - 1)];
    this.tries++;
    this.hint = 'mic retrying';
    this.retryTimer = setTimeout(() => { if (this.enabled && this.visible && !this.session) void this.start(); }, wait);
  }

  setEnabled(enabled) {
    this.enabled = !!enabled;
    if (!enabled) { this.talk(false); this.stop(); this.hint = null; this.tries = 0; }
    else if (this.visible) void this.start();
    this.tellCaptions();
  }

  setVisible(visible) {
    if (this.visible === visible) return;
    this.visible = visible;
    if (visible && this.enabled) void this.start();
    else { this.talk(false); this.stop(); }
    this.tellCaptions();
  }

  start() {
    if (!this.enabled || !this.visible || this.session) return;
    const session = this.session = { level: 0, ceiling: -30, next: 0, sent: -1, sentAt: 0 };
    if (!globalThis.navigator?.locks?.request || typeof BroadcastChannel !== 'function') return this.listen(session);
    if (!this.channel) {
      this.channel = new BroadcastChannel(SHARED);
      this.channel.onmessage = ({ data }) => { this.heard = { level: Math.min(8, Math.max(0, data?.level | 0)), at: performance.now() }; };
    }
    session.waiting = new AbortController();
    navigator.locks.request(SHARED, { signal: session.waiting.signal }, () => {
      if (this.session !== session) return;
      return new Promise((release) => { session.release = release; void this.listen(session); }); // (held until `stop`)
    }).catch(() => {});
  }

  async listen(session) {
    this.hint = 'mic waiting';
    session.listening = true;
    try {
      audioSession('play-and-record');
      const stream = await navigator.mediaDevices.getUserMedia({ audio: true });
      if (this.session !== session) {
        for (const track of stream.getTracks()) track.stop();
        return;
      }
      session.stream = stream;
      const track = stream.getAudioTracks()[0];
      const ended = () => {
        if (this.session !== session) return;
        this.stop();
        this.retry();
      };
      track.addEventListener('ended', ended, { once: true });
      if (track.readyState === 'ended') return ended();
      const context = session.context = new AudioContext();
      session.analyser = context.createAnalyser();
      session.analyser.fftSize = 2048;
      session.samples = new Float32Array(session.analyser.fftSize);
      session.source = context.createMediaStreamSource(stream);
      session.source.connect(session.analyser);
      if (context.state !== 'running') await context.resume();
      if (this.session !== session) return;
      this.hint = null;
      this.tries = 0;
    } catch (error) {
      if (this.session !== session) return;
      this.stop();
      // (Denied stays denied until the meter is shown again: asking at once would only be refused again.)
      if (error.name === 'NotAllowedError') this.hint = 'mic denied';
      else this.retry();
    }
  }

  read(now) {
    const session = this.session;
    // (Another window has the mic: its level, while it is still being told.)
    if (session && !session.listening) return this.heard && performance.now() - this.heard.at < 500 ? this.heard.level : 0;
    if (!session?.source) return 0;
    if (now >= session.next) {
      session.next = now + 40;
      session.analyser.getFloatTimeDomainData(session.samples);
      let power = 0;
      for (const sample of session.samples) power += sample * sample;
      meterStep(session, power / session.samples.length);
      if (this.channel && (session.level !== session.sent || now - session.sentAt > 200)) {
        session.sent = session.level; session.sentAt = now;
        try { this.channel.postMessage({ level: session.level }); } catch {}
      }
    }
    return session.level;
  }

  stop() {
    const session = this.session;
    this.session = null;
    if (!this.visible || !this.enabled) clearTimeout(this.retryTimer);
    session?.waiting?.abort();
    session?.release?.();
    if (session?.listening) audioSession('playback');
    session?.source?.disconnect();
    session?.analyser?.disconnect();
    if (session?.context) void session.context.close().catch(() => {});
    for (const track of session?.stream?.getTracks() || []) track.stop();
  }
}

// The FF1 service consumes ordinary SSE records over an authenticated loopback fetch.
export function openFF1Mic(grant, onLevel, onCaption) {
  const controller = new AbortController();
  let retry;
  async function listen() {
    try {
      const response = await fetch('http://127.0.0.1:18789/mic/events',{
        headers:{Authorization:'Bearer ' + grant}, signal:controller.signal, cache:'no-store', redirect:'error',
      });
      if (!response.ok) throw Error('Microphone unavailable');
      const reader = response.body.getReader(), decoder = new TextDecoder();
      let buffer = '', event = '';
      while (!controller.signal.aborted) {
        const {done, value} = await reader.read();
        if (done || controller.signal.aborted) break;
        buffer += decoder.decode(value,{stream:true});
        const lines = buffer.split('\n');
        buffer = lines.pop();
        for (const raw of lines) {
          const line = raw.trimEnd();
          if (!line) { event = ''; continue; }
          if (line.startsWith('event:')) event = line.slice(6).trim();
          if (!line.startsWith('data:')) continue;
          const data = line.slice(5).trim();
          if (event === 'caption') {
            try { onCaption(JSON.parse(data)); } catch {}
          } else {
            const level = Number(data);
            onLevel(Number.isInteger(level) && level >= 0 && level <= 8 ? level : null);
          }
        }
      }
    } catch { /* Offline or permission revoked. */ }
    if (!controller.signal.aborted) { onLevel(null); retry = setTimeout(listen, 3000); }
  }
  void listen();
  return {close() { controller.abort(); clearTimeout(retry); }};
}
