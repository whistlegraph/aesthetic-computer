// A second TCP stream for movement only. It never enters the room as a
// visitor. The primary connection grants a single use, bound to its seat.
import { randomUUID } from 'node:crypto';

export function movementBackups(WebSocketServer) {
  const server = new WebSocketServer({ noServer: true, maxPayload: 8192, perMessageDeflate: false });
  const tickets = new Map();
  let unbound = 0;
  function revoke(ws) {
    const grant = tickets.get(ws.movementTicket);
    if (grant) {
      clearTimeout(grant.timer);
      tickets.delete(ws.movementTicket);
      delete ws.movementTicket;
    }
  }
  function reset(ws) {
    revoke(ws);
    ws.movementBackup?.terminate();
    ws.movementBackup = null;
    ws.backupSeen = ws.backupUntil = undefined;
  }
  function issue(ws, input) {
    if (ws.movementBackup || ws.movementTicket) return;
    const ticket = randomUUID();
    ws.movementTicket = ticket;
    const timer = setTimeout(() => revoke(ws), 10000);
    timer.unref?.();
    tickets.set(ticket, { ws, epoch: ws.movementEpoch, input, timer });
    return ticket;
  }
  function upgrade(req, socket, head) {
    if (!tickets.size || unbound >= 128) return socket.destroy();
    server.handleUpgrade(req, socket, head, backup => {
      unbound++;
      const timer = setTimeout(() => backup.terminate(), 5000);
      timer.unref?.();
      let bound;
      backup.on('error', () => backup.terminate());
      backup.on('close', () => {
        clearTimeout(timer);
        if (!bound) unbound--;
        else if (bound.movementBackup === backup) {
          bound.movementBackup = null;
          bound.backupSeen = bound.backupUntil = undefined;
        }
      });
      backup.once('message', (raw, binary) => {
        const grant = !binary && raw.length === 36 && tickets.get(raw.toString());
        if (!grant || grant.ws.readyState !== 1 || grant.ws.movementEpoch !== grant.epoch) return backup.terminate();
        clearTimeout(timer);
        unbound--;
        bound = grant.ws;
        revoke(bound);
        bound.movementBackup = backup;
        backup.alive = true;
        backup.on('pong', () => { backup.alive = true; });
        backup.on('message', (data, binary) => {
          if (binary || bound.readyState !== 1 || bound.movementBackup !== backup ||
              bound.movementEpoch !== grant.epoch) return backup.terminate();
          grant.input(data);
        });
        backup.send(JSON.stringify({ ready: grant.epoch }));
      });
    });
  }
  // Probe from the primary heartbeat so a half-open idle socket is
  // replaced before the next stall, with no extra per-player timer.
  function probe(ws) {
    const backup = ws.movementBackup;
    if (backup?.readyState !== 1) return;
    if (!backup.alive) return backup.terminate();
    backup.alive = false;
    backup.ping();
  }
  function close() {
    for (const { ws } of tickets.values()) revoke(ws);
    for (const backup of server.clients) backup.terminate();
    server.close();
  }
  return { issue, reset, upgrade, probe, close, get active() { return server.clients.size > unbound; } };
}
