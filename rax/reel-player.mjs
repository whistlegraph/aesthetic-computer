// The wrist hosts the same video disk as !code and synthtape. Its recorder
// presents game ticks locally while the ZIP and Oven rendition are published.
import { acPiece } from './ac-piece.mjs';
import { createPanel } from './panel.mjs';
import { joinCode } from './hud.mjs';

const cols = 224, rows = 126;
const railTop = rows - 17;
const qrSize = cells => (cells.length + 8) * 2;

export function wristVideo(sound, back, retry) {
  let disk, panel, tape, cuts, duration, driven, rate, previous, code, qr;
  const loaded = acPiece('video', { sound }).then(value => { disk = value; });
  loaded.catch(error => console.warn('Rax wrist video disk:', error));
  const rec = {
    presenting: true, playing: true, presentProgress: 0,
    playbackSource: { get totalDuration() { return duration; } },
    play() { rec.playing = true; }, pause() { rec.playing = false; },
  };
  function send({ type, content }) {
    if (type === 'recorder:present:seek') {
      rec.presentProgress = content.progress;
      driven = !content.scrubEnd;
    } else if (type === 'tape:audio-rate') rate = content;
  }
  function stop() {
    if (panel) { panel.act('ui:cancel-interactions', -1, -1); panel.leave(); }
    panel = tape = cuts = qr = code = null;
  }
  const host = {
    stop,
    get active() { return !!panel; },
    get picture() { return { width: qr ? (cols - qrSize(qr) - 4) / cols : tape?.postError ? .72 : 1, height: railTop / rows }; },
    get state() { return panel && { progress: rec.presentProgress, rate: rec.playing ? rate : 0, code, frame: panel.frame }; },
    get surface() { return panel; },
    set() { return host; },
    sig() { return 'video:' + panel?.frame; },
    pointer(name, at) {
      if (!panel) return;
      const x = Math.min(cols - 1, Math.floor((1 + at.x) * cols / 2));
      const y = Math.min(rows - 1, Math.floor((1 - at.y) * rows / 2));
      if (tape.postError && x >= cols * .72 && y < railTop && name === 'touch') { retry(tape); return; }
      panel.act(name, x, y, 'mouse');
    },
    scroll(x, y) { panel?.act('scroll', x, y, 'trackpad'); },
    key(e) { panel?.key('down', e); },
    sample(next, edit, hz, now) {
      if (tape !== next) {
        stop(); tape = next; previous = now; rate = 1; driven = false;
        rec.presentProgress = 0; rec.playing = true;
      }
      if (cuts !== edit) {
        cuts = edit;
        duration = cuts.reduce((sum, c) => sum + (c.end - c.start) / hz / c.rate, 0);
      }
      if (!panel && disk) {
        const piece = { ...disk.piece, paint(api) {
          disk.piece.paint(api);
          if (code !== tape.posted?.code) { code = tape.posted?.code; qr = code && joinCode(tape.posted.url); }
          if (qr) {
            const size = qrSize(qr), x = cols - size - 2;
            api.ink(255).box(x, 2, size, size);
            api.ink(0);
            qr.forEach((row, j) => row.forEach((on, i) => {
              if (on) api.box(x + 8 + i * 2, 10 + j * 2, 2, 2);
            }));
            api.ink(255).write('!' + code, { x, y: size + 4 });
          } else if (tape.postError) api.ink(255).write('Retry post', { x: Math.ceil(cols * .72), y: 4 });
        } };
        panel = createPanel({ id: 'wrist-video', piece, cols, rows, host: { ...disk.host, rec, send, jump: back } });
      }
      if (!driven && rec.playing) rec.presentProgress = (rec.presentProgress + (now - previous) / 1000 / duration) % 1;
      previous = now;
      panel?.step();
      let seconds = rec.presentProgress * duration;
      for (const [n, cut] of cuts.entries()) {
        const span = (cut.end - cut.start) / hz / cut.rate;
        if (seconds <= span || n === cuts.length - 1) return {
          tick: cut.start + Math.min(seconds, span) * hz * cut.rate, n, zoom: cut.zoom,
          rate: rec.playing ? rate * cut.rate : 0,
        };
        seconds -= span;
      }
    },
  };
  return host;
}
