// One stream feeds the HUD, speech recognition and (only in ask mode) VoiceTape.
// WebKit's playback-only audio session can't capture. Restore the host's mode on exit.
const audioSession = (type) => { try { if (navigator.audioSession) navigator.audioSession.type = type; } catch {} };

// One 40 ms window's mean power → the eight-segment level, against a ceiling that follows the loudest
// lately (`state` keeps {ceiling, level}).
export function meterStep(state, power) {
  const db = 10 * Math.log10(Math.max(1e-12, power));
  state.ceiling = Math.max(-32, Math.min(-12, Math.max(db, state.ceiling - 0.04)));
  return state.level = Math.min(8, Math.max(0, Math.ceil(8 * (db + 62) / (state.ceiling + 62))));
}

export class MicMeter {
  session = null;
  get level() { return this.session?.level ?? null; }

  // The caller owns the opt-in. Never queue up behind another tab, or retry
  // after a refusal, track loss or a late permission response.
  async open(onSamples, onEnded) {
    this.close();
    const session = this.session = { ceiling: -30, power: 0, count: 0 };
    try {
      session.previous = navigator.audioSession?.type;
      audioSession('play-and-record');
      const context = session.context = new AudioContext();
      if (context.state !== 'running') void context.resume().catch(() => {});
      if (navigator.locks?.request) {
        const free = await new Promise((resolve, reject) => {
          navigator.locks.request('rax-mic', { ifAvailable: true }, lock => {
            if (!lock || this.session !== session) return resolve(false);
            return new Promise(release => { session.release = release; resolve(true); });
          }).catch(reject);
        });
        if (this.session !== session) return;
        if (!free) throw new DOMException('Mic busy', 'NotReadableError');
      }
      const stream = await navigator.mediaDevices.getUserMedia({ audio: true });
      if (this.session !== session) {
        for (const track of stream.getTracks()) track.stop();
        return;
      }
      session.stream = stream;
      const track = stream.getAudioTracks()[0];
      if (!track || track.readyState === 'ended') throw new Error('No live microphone');
      track.addEventListener('ended', () => {
        if (this.session === session) onEnded();
      }, { once: true });
      const source = session.source = context.createMediaStreamSource(stream);
      const rate = context.sampleRate, frame = Math.round(rate * .04);
      session.level = 0;
      const samples = data => {
        if (this.session !== session) return;
        for (const v of data) {
          session.power += v * v;
          if (++session.count === frame) {
            meterStep(session, session.power / frame);
            session.power = session.count = 0;
          }
        }
        onSamples(data, rate);
      };
      if (context.audioWorklet) {
        try {
          await context.audioWorklet.addModule(new URL('./mic-worklet.mjs', import.meta.url));
          if (this.session !== session) return;
          const node = new AudioWorkletNode(context, 'rax-mic', { numberOfOutputs: 0 });
          node.port.onmessage = e => samples(e.data);
          node.onprocessorerror = () => { if (this.session === session) onEnded(); };
          source.connect(node);
          session.node = node;
        } catch (error) {
          if (this.session !== session) return;
          if (!context.createScriptProcessor) throw error;
        }
      }
      if (!session.node) {
        // Some web views cannot load worklets. Their fallback needs a silent output.
        const node = session.node = context.createScriptProcessor(2048, 1, 1);
        node.onaudioprocess = e => samples(e.inputBuffer.getChannelData(0));
        source.connect(node).connect(context.destination);
      }
      if (context.state !== 'running') await context.resume();
      if (this.session === session) return { track, rate };
    } catch (error) {
      if (this.session !== session) return;
      this.close();
      throw error;
    }
  }

  close() {
    const session = this.session;
    if (!session) return;
    this.session = null;
    for (const track of session.stream?.getTracks() || []) track.stop();
    session.source?.disconnect();
    session.node?.port?.close();
    session.node?.disconnect();
    if (session.context) void session.context.close().catch(() => {});
    session.release?.();
    audioSession(session.previous || 'playback');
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
