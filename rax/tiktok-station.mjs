import { randomBytes, verify } from 'node:crypto';
import { keepsSeat } from './room.mjs';
import { externalChat } from './studio-platforms.mjs';

// The operator connection never joins a room. It learns one bit about the
// owner and sends a small, private status back to the screen holding the body.
const phases = new Set(['armed', 'paused', 'test', 'test-playing', 'arming', 'starting', 'checking', 'center',
  'ordering', 'booting', 'preparing', 'camera', 'encoding', 'releasing', 'cleanup', 'unavailable',
  'live', 'unknown', 'ending', 'ended', 'limit', 'busy', 'error', 'checking-end', 'still-live', 'check-end']);
const chats = new Set(['off', 'waiting', 'incoming', 'both', 'lost']);
export const activityWindow = 60_000;

// Only bounded measurements cross this boundary. Never pass a provider response,
// machine identifier, price string or log line to a browser.
export function tvReport(data) {
  if (data?.type !== 'tv-status' || !phases.has(data.phase) || !chats.has(data.chat)) return;
  const report = { phase:data.phase, chat:data.phase === 'live' ? data.chat : 'off' };
  if (data.studio !== undefined) {
    if (!['live','unknown'].includes(data.phase) || !data.studio ||
        typeof data.studio !== 'object' || Array.isArray(data.studio)) return;
    report.studio = {};
    // Presence means a confirmed public channel. A missing measurement is
    // distinct from an actual zero. Never forward provider objects.
    for (const [name, count] of Object.entries(data.studio)) {
      if (!externalChat(name) ||
          (count !== null && (!Number.isInteger(count) || count < 0 || count > 999999999))) return;
      report.studio[name] = count;
    }
  }
  if (data.quality !== undefined) {
    const { fps, audio } = data.quality ?? {};
    if (!Number.isInteger(fps) || fps < 0 || fps > 60 || !['ok','quiet','gap','peak'].includes(audio)) return;
    if (['checking','center','live','unknown'].includes(data.phase)) report.quality = { fps, audio };
  }
  if (data.gpu !== undefined) {
    const { elapsed, billed, remaining } = data.gpu ?? {};
    const seconds = (v, max) => Number.isInteger(v) && v >= 0 && v <= max;
    if (!seconds(elapsed, 86400) || (billed !== undefined && !seconds(billed,86400)) ||
        (remaining !== undefined && !seconds(remaining,600))) return;
    report.gpu = { elapsed, ...(billed !== undefined && {billed}), ...(remaining !== undefined && {remaining}) };
  }
  return report;
}

export function broadcastOwner(member, room) {
  return !!room && member?.room === room && member.seat >= 0 && !member.drone &&
    room.clients.get(member.ws) === member.seat && member.ws.readyState === 1 &&
    keepsSeat(member) && member.micAccount === member.accountId;
}

// The studio's public audience counts are no secret: each service shows them
// on its own page. Keep the latest, and say when they change or end.
export function tiktokStation({ keys, origin, send, audience: told = () => {}, now = Date.now }) {
  let worker, lastReport, counts = null, countsKey = 'null';
  // Live Producer can join an existing GPU show on its own connection.
  // It can supply Instagram only, and never receives controls or owner activity.
  let producer, producerAt, instagram, primary;
  const timer = setInterval(tick, 1000);
  timer.unref();

  function count(studio = null) {
    const key = JSON.stringify(studio);
    if (key === countsKey) return;
    counts = studio;
    countsKey = key;
    told(counts);
  }

  function combined() {
    return primary && instagram !== undefined && !Object.hasOwn(primary,'instagram')
      ? { ...primary, instagram } : primary;
  }
  function disconnectProducer() {
    const socket = producer;
    producer = instagram = undefined;
    socket?.terminate();
    count(primary);
  }
  function disconnectStation() {
    worker = primary = undefined;
    disconnectProducer();
  }

  function currentOwner() {
    const room = origin();
    return room && [...room.sessions.values()].find(r => broadcastOwner(r, room));
  }
  function tick() {
    const owner = currentOwner();
    const time = now();
    if (worker && (worker.readyState !== 1 || time - lastReport >= 8000)) {
      worker.terminate();
      disconnectStation();
    }
    if (producer) {
      if (producer.readyState !== 1 || time - producerAt >= 8000) disconnectProducer();
      else send(producer, { type:'tv-presence', playing:false });
    }
    if (worker) {
      const playing = !!owner && Number.isFinite(owner.tvPlayedAt) &&
        time >= owner.tvPlayedAt && time - owner.tvPlayedAt < activityWindow;
      send(worker, { type: 'tv-presence', playing });
    } else if (owner) send(owner.ws, { type: 'tv-status', phase:'offline', chat:'off' });
  }

  function attach(ws) {
    const nonce = randomBytes(24).toString('hex');
    const deadline = setTimeout(() => ws.terminate(), 15000);
    ws.on('error', () => {});
    ws.on('close', () => {
      clearTimeout(deadline);
      if (worker === ws) disconnectStation();
      else if (producer === ws) disconnectProducer();
    });
    ws.on('message', raw => {
      if (ws.readyState !== 1) return;
      let data;
      try { data = JSON.parse(raw); } catch { return ws.close(1008); }
      if (worker !== ws && producer !== ws) {
        if (data?.type !== 'tv-auth' || typeof data.proof !== 'string' ||
            !/^[A-Za-z0-9+/]{86}==$/.test(data.proof)) return ws.close(1008);
        const proof = Buffer.from(data.proof, 'base64');
        const message = Buffer.from('rax:tv-control:' + nonce);
        if (!keys.some(key => verify(null, message, key, proof))) return ws.close(1008);
        if (data.source === 'instagram') {
          if (!worker || producer) return ws.close(1013, 'Producer unavailable');
          clearTimeout(deadline);
          producer = ws;
          producerAt = now();
          send(ws, { type:'tv-presence', playing:false });
          return;
        }
        if (data.source !== undefined) return ws.close(1008);
        if (worker) return ws.close(1013, 'Station in use');
        clearTimeout(deadline);
        worker = ws;
        lastReport = now();
        tick();
        return;
      }
      const next = tvReport(data);
      if (!next) return ws.close(1008);
      if (ws === producer) {
        if (!next.studio || Object.keys(next.studio).some(name => name !== 'instagram')) return ws.close(1008);
        producerAt = now();
        instagram = next.studio.instagram;
        count(combined());
        return;
      }
      lastReport = now();
      primary = next.studio;
      if (primary) next.studio = combined();
      count(next.studio);
      // Waiting for the next heartbeat would cost a second of Cancel time.
      const owner = currentOwner();
      if (owner) send(owner.ws, { type: 'tv-status', ...next });
    });
    send(ws, { type: 'tv-challenge', nonce });
  }

  function control(member, enabled) {
    if (!worker || !broadcastOwner(member, origin()) || typeof enabled !== 'boolean') return;
    send(worker, { type: 'tv-mode', enabled });
  }

  return { attach, control, audience: () => counts, close: () => clearInterval(timer) };
}
