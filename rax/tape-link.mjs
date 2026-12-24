// 📼→ The tape's way to the shadow's box (tape.mjs, shadow-box.mjs; 2026-12-24).
// The live server opens one socket out to the box and sends the bowl's tape,
// a tick a line, from the bowl's birth. A shadow can only play a tape from
// its start, so the lines are held here until the box says it has them
// (`have`), and sent again from there after a dropped socket. Held lines are
// bounded: past `cap` characters the link gives up (`lost`) and says so,
// and whoever tapes is told to stop. A new bowl (`reset`) starts a new tape.
// `WebSocket` is given (the server's own: on lith `ws` is lith's dependency, and is not found from here).

export function tapeSender(url, { WebSocket, cap = 64 << 20, retry = 5000, frame = 256, onLost } = {}) {
  let lines = [], base = 0, size = 0, cursor = 0, ws = null, synced = false, born = null, timer = null, closed = false, tries = 0;
  const stats = { to: url, born: null, lines: 0, sent: 0, have: 0, held: 0, heldBytes: 0, connects: 0, linked: false, lost: null };
  const tell = (said) => { try { ws.send(JSON.stringify(said)); } catch {} };
  function lose(why) {
    stats.lost = why; lines = []; size = 0; stats.held = stats.heldBytes = 0;
    try { ws?.close(); } catch {}
    onLost?.(why);
  }
  // The lines the box has are let go.
  function trim(have) {
    const n = Math.min(lines.length, have - base);
    if (n <= 0) return;
    for (let i = 0; i < n; i++) size -= lines[i].length;
    lines.splice(0, n); base += n;
    stats.have = base; stats.held = lines.length; stats.heldBytes = size;
  }
  function pump() {
    if (!synced || !ws || ws.readyState !== 1) return;
    while (cursor < base + lines.length && ws.bufferedAmount < 4 << 20) {
      const at = cursor - base, n = Math.min(frame, lines.length - at);
      try { ws.send(lines.slice(at, at + n).join('\n')); } catch { return; }
      cursor += n; stats.sent += n;
    }
  }
  function connect() {
    if (closed || stats.lost || ws) return;
    stats.connects++;
    const socket = (ws = new WebSocket(url, { perMessageDeflate: true, handshakeTimeout: 8000 }));
    socket.on('message', (raw) => {
      let said;
      try { said = JSON.parse(raw); } catch { return; }
      if (typeof said.have !== 'number' || socket !== ws) return;
      if (synced) { if (said.born === born) trim(said.have); pump(); return; }
      // Where the box is, on a new socket: on from there if it has this tape, from the start if not.
      if (said.born === born && said.have >= base && said.have <= base + lines.length) { trim(said.have); cursor = said.have; }
      else if (base === 0) cursor = 0;
      else return lose('the box needs this tape from its start, and the start has been let go');
      tell({ born, from: cursor });
      synced = stats.linked = true; tries = 0;
      pump();
    });
    socket.on('close', () => {
      if (socket !== ws) return;
      ws = null; synced = stats.linked = false;
      // (Soon at first, then every `retry`.)
      if (!closed && !stats.lost) { timer = setTimeout(connect, Math.min(retry, 400 << tries++)); timer.unref?.(); }
    });
    socket.on('error', () => {});
  }
  return {
    stats,
    // A new bowl: a new tape, from nothing.
    reset(id) {
      born = stats.born = id; lines = []; base = size = cursor = 0;
      Object.assign(stats, { lines: 0, sent: 0, have: 0, held: 0, heldBytes: 0, lost: null });
      if (synced) tell({ born, from: 0 });
      connect();
    },
    write(line) {
      if (stats.lost || closed) return;
      lines.push(line); size += line.length;
      stats.lines++; stats.held = lines.length; stats.heldBytes = size;
      if (size > cap) return lose(`${Math.round(size / 1048576)} MB of tape held and the box has not taken it`);
      pump();
    },
    close() { closed = true; clearTimeout(timer); try { ws?.close(); } catch {} },
  };
}
