// If ICE can't connect, prepare a separate TCP stream before the first
// stall. Use the existing /play route without copying any room, passage
// or account parameters. The ticket only travels in uncompressed frames.
export function movementStandby(primary, onCorrection, Socket) {
  let epoch, timer, socket, ready = false, requesting = false, attempts = 0;
  const delays = [2000, 4000, 12000, 30000];
  function stop() {
    clearTimeout(timer);
    const previous = socket;
    socket = null;
    requesting = ready = false;
    previous?.close();
  }
  function retry() {
    stop();
    if (epoch && attempts < delays.length) timer = setTimeout(request, delays[attempts]);
  }
  function request() {
    if (!epoch || primary.readyState !== 1 || !Socket) return;
    requesting = true;
    attempts++;
    timer = setTimeout(retry, 10000);
    try { primary.send(JSON.stringify({ type: 'movement-backup', epoch })); }
    catch { retry(); }
  }
  function ticket(data) {
    if (!epoch || data.epoch !== epoch || socket || !requesting || primary.readyState !== 1 ||
        typeof data.ticket !== 'string' || data.ticket.length !== 36) return;
    requesting = false;
    let ws;
    try {
      const url = new URL(primary.url);
      url.search = '?movement=backup';
      socket = ws = new Socket(url);
    } catch { retry(); return; }
    ws.onopen = () => {
      if (socket !== ws) return;
      try { ws.send(data.ticket); } catch { retry(); }
    };
    ws.onclose = ws.onerror = () => { if (socket === ws) retry(); };
    ws.onmessage = ({ data }) => {
      if (socket !== ws || primary.readyState !== 1 || typeof data !== 'string' || data.length > 8192) return;
      let packet;
      try { packet = JSON.parse(data); } catch { return; }
      if (!ready) {
        if (packet?.ready !== epoch) return retry();
        clearTimeout(timer);
        attempts = 0;
        ready = true;
        return;
      }
      if (packet?.epoch === epoch && (packet.movementAck !== undefined ||
          (Array.isArray(packet.players) && Array.isArray(packet.acks)))) onCorrection(packet, ws);
    };
  }
  function start(nextEpoch, immediate = false) {
    if (epoch === nextEpoch) return;
    stop();
    epoch = nextEpoch;
    attempts = 0;
    if (epoch && Socket) {
      if (immediate) request();
      else timer = setTimeout(request, delays[0]);
    }
  }
  return { start, ticket, retry, current: () => ready && socket?.readyState === 1 ? socket : null };
}
