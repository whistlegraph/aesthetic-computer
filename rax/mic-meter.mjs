// The FF1 meter samples a mono RMS window every 40 ms. Keep the same scale on Mac.
// 🗣️ (Only the AC Mac app hears words: a browser's meter is the level alone.)
const captions = (on) => { try { window.webkit?.messageHandlers?.acCaptions?.postMessage({ on }); } catch {} };

export class MicMeter {
  enabled = true;
  visible = false;
  hint = null;
  session = null;

  setVisible(visible) {
    if (this.visible === visible) return;
    this.visible = visible;
    if (visible && this.enabled) void this.start();
    else this.stop();
  }

  toggle() {
    this.enabled = !this.enabled;
    if (this.enabled && this.visible) return this.start();
    this.stop();
    this.hint = 'm: mic off';
  }

  async start() {
    if (this.session) return;
    const session = this.session = { level: 0, ceiling: -30, next: 0 };
    this.hint = 'mic waiting';
    try {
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
        this.enabled = false;
        this.hint = 'm: retry mic';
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
      captions(true); // 🗣️ the Mac app listens for words while the meter is up (Captions)
    } catch (error) {
      if (this.session !== session) return;
      this.stop();
      this.enabled = false;
      this.hint = error.name === 'NotAllowedError' ? 'm: mic denied' : 'm: retry mic';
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
    if (session) captions(false);
    session?.source?.disconnect();
    session?.analyser?.disconnect();
    if (session?.context) void session.context.close().catch(() => {});
    for (const track of session?.stream?.getTracks() || []) track.stop();
  }
}
