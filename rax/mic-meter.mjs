// The FF1 meter samples a mono RMS window every 40 ms. Keep the same scale on Mac.
// 🗣️ (Only the AC Mac app hears words, and only while M is held: a browser's meter is the level alone.)
const captions = (on) => { try { window.webkit?.messageHandlers?.acCaptions?.postMessage({ on }); } catch {} };

// 🎙️ WebKit refuses the mic while the page's audio session is for playback only, and the AC prompt
// under rax sets it so when its sound starts (bios.mjs): "AudioSession category is not compatible
// with audio capture". The meter asks for play-and-record while it listens and gives playback back
// when it stops (2026-11-30).
const audioSession = (type) => { try { if (navigator.audioSession) navigator.audioSession.type = type; } catch {} };
const RETRY = [1000, 2000, 4000, 8000]; // 🔁 a mic that drops or will not open is asked again, more slowly each time

export class MicMeter {
  enabled = true;
  visible = false;
  hint = null;
  session = null;
  tries = 0;
  retryTimer = 0;

  // 🗣️ Push to talk: while M is held the Mac app listens for words (Captions). Only then: on-device
  // recognition of every sound the mic heard cost rax half its frames on an 8 GB Mac (2026-11-30).
  talking = false;
  talk(on) {
    if (this.talking === on) return;
    this.talking = on;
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

  setVisible(visible) {
    if (this.visible === visible) return;
    this.visible = visible;
    if (visible && this.enabled) void this.start();
    else this.stop();
  }

  async start() {
    if (this.session) return;
    const session = this.session = { level: 0, ceiling: -30, next: 0 };
    this.hint = 'mic waiting';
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
    if (!session?.source) return 0;
    if (now >= session.next) {
      session.next = now + 40;
      session.analyser.getFloatTimeDomainData(session.samples);
      let power = 0;
      for (const sample of session.samples) power += sample * sample;
      const db = 10 * Math.log10(Math.max(1e-12, power / session.samples.length));
      session.ceiling = Math.max(-32, Math.min(-12, Math.max(db, session.ceiling - 0.04)));
      session.level = Math.min(8, Math.max(0, Math.ceil(8 * (db + 62) / (session.ceiling + 62))));
    }
    return session.level;
  }

  stop() {
    const session = this.session;
    this.session = null;
    if (!this.visible || !this.enabled) clearTimeout(this.retryTimer);
    if (session) audioSession('playback');
    session?.source?.disconnect();
    session?.analyser?.disconnect();
    if (session?.context) void session.context.close().catch(() => {});
    for (const track of session?.stream?.getTracks() || []) track.stop();
  }
}
