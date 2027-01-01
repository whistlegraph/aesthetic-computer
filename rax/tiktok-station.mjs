import { randomBytes, verify } from 'node:crypto';
import { keepsSeat } from './room.mjs';
import { externalChat, studioPlatforms } from './studio-platforms.mjs';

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

// 🎚️ A show asked for from the game (/live in tiktok-ui.mjs): which channels
// and for how long. Nothing else from a page reaches the operator.
const showActions = new Set(['on', 'off', 'status', 'check', 'connect']);
// The two addresses a channel's sign-in popup can land on (live-connect.html).
export const connectPages = ['https://aesthetic.computer/rax/live-connect', 'https://rax.ac/live-connect'];
export function showRequest(data) {
  if (data?.type !== 'tv-show' || !showActions.has(data.action)) return;
  const request = { action:data.action };
  if (data.action === 'on' || data.action === 'check') {
    const channels = data.channels;
    if (!Array.isArray(channels) || !channels.length || channels.length > studioPlatforms.length ||
        new Set(channels).size !== channels.length || !channels.every(name => studioPlatforms.includes(name))) return;
    request.channels = studioPlatforms.filter(name => channels.includes(name));
  }
  // A sign-in's one-time code, for the relay to trade with the app's secret.
  if (data.action === 'connect') {
    if (data.channel !== 'instagram' || !connectPages.includes(data.page) ||
        typeof data.code !== 'string' || !/^[A-Za-z0-9_-]{20,800}$/.test(data.code)) return;
    Object.assign(request, { channel:'instagram', page:data.page, code:data.code });
  }
  if (data.action === 'on') {
    if (!Number.isInteger(data.minutes) || data.minutes < 3 || data.minutes > 120) return;
    request.minutes = data.minutes;
  }
  return request;
}

// The operator's answer, cut down to what the owner's badge reads. A price,
// an account, a link or a log line never crosses to a browser.
const showStates = new Set(['ready', 'accepted', 'running', 'starting-or-stopping', 'recovery-pending', 'off', 'connected']);
export function showReport(data) {
  if (data?.type !== 'tv-show-result' || !Number.isInteger(data.id) || typeof data.ok !== 'boolean') return;
  const report = { ok:data.ok };
  if (data.state !== undefined) {
    if (!showStates.has(data.state)) return;
    report.state = data.state;
  }
  if (data.error !== undefined) {
    if (typeof data.error !== 'string' || !/^[a-z0-9-]{1,48}$/.test(data.error)) return;
    report.error = data.error;
  }
  if (data.channels !== undefined) {
    if (!Array.isArray(data.channels) || !data.channels.every(name => studioPlatforms.includes(name))) return;
    report.channels = studioPlatforms.filter(name => data.channels.includes(name));
  }
  if (data.left !== undefined) {
    if (!Number.isInteger(data.left) || data.left < 0 || data.left > 7500) return;
    report.left = data.left;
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
  // 🎚️ The switch is a third connection, and the only one that can start a
  // show nobody is playing for. It stays connected between shows, carries
  // one request at a time, and sees no play signal, count or comment.
  let lever, leverAt, asked = null, showId = 0;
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
  function answer(report) {
    const pending = asked;
    asked = null;
    if (pending?.ws.readyState === 1) send(pending.ws, { type:'tv-show', action:pending.action, ...report });
  }
  function disconnectLever() {
    const socket = lever;
    lever = undefined;
    socket?.terminate();
    if (asked) answer({ ok:false, error:'switch-lost-check-status' });
  }
  function tick() {
    const owner = currentOwner();
    const time = now();
    if (lever && (lever.readyState !== 1 || time - leverAt >= 20000)) disconnectLever();
    // A preflight and a rental order together can take twelve minutes.
    if (asked && time - asked.at >= 780000) answer({ ok:false, error:'no-answer-check-status' });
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
      else if (lever === ws) disconnectLever();
    });
    ws.on('message', raw => {
      if (ws.readyState !== 1) return;
      let data;
      try { data = JSON.parse(raw); } catch { return ws.close(1008); }
      if (lever === ws) {
        leverAt = now();
        if (data?.type === 'tv-switch') return;
        const report = showReport(data);
        if (!report) return ws.close(1008);
        if (asked && data.id === asked.id) answer(report);
        return;
      }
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
        if (data.source === 'switch') {
          if (lever) return ws.close(1013, 'Switch in use');
          clearTimeout(deadline);
          lever = ws;
          leverAt = now();
          send(ws, { type:'tv-switch' });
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

  // Only the body the camera follows can ask, and one thing at a time.
  function show(member, data) {
    if (!broadcastOwner(member, origin())) return;
    const request = showRequest(data);
    if (!request) return send(member.ws, { type:'tv-show', ok:false, error:'invalid-request' });
    const reply = { type:'tv-show', action:request.action, ok:false };
    if (!lever) return send(member.ws, { ...reply, error:'no-switch' });
    if (asked) return send(member.ws, { ...reply, error:'busy' });
    asked = { id:++showId, ws:member.ws, action:request.action, at:now() };
    send(lever, { type:'tv-show', id:asked.id, ...request });
  }

  return { attach, control, show, audience: () => counts, close: () => clearInterval(timer) };
}
