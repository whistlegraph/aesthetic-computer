// One extra, uncompressed stream per region, separate from the world link.
// Only Origin writes snapshots. A regional socket has no seat, identity or
// authority. Its random id must come back over a seated player's primary.
import { randomUUID } from 'node:crypto';

const open = (ws) => ws?.readyState === 1;
function control(ws, data) {
  if (!open(ws)) return;
  if (ws.bufferedAmount > 65536) return ws.terminate();
  ws.send(JSON.stringify(data));
}
function parse(raw) {
  try {
    return JSON.parse(raw);
  } catch {
    return null;
  }
}
function heartbeat(ws) {
  let alive = true;
  ws.on('pong', () => {
    alive = true;
  });
  ws.on('error', () => ws.terminate());
  const timer = setInterval(() => {
    if (!alive) return ws.terminate();
    alive = false;
    if (open(ws)) ws.ping();
  }, 10000);
  timer.unref();
  ws.once('close', () => clearInterval(timer));
}

// Home dials only operator-configured hosts, never a destination from a page.
export function raceHome(WebSocket, hosts, linkURL) {
  const feeds = new Map(),
    connections = new Set(),
    retries = new Set();
  let stopped = false;
  function dial(host) {
    if (stopped) return;
    const url = new URL(linkURL(host));
    url.searchParams.set('race', '1');
    const ws = new WebSocket(url, { perMessageDeflate: false, maxPayload: 8192, handshakeTimeout: 6000 });
    connections.add(ws);
    heartbeat(ws);
    const feed = { ws, grants: new Map(), sampling: false };
    ws.on('message', (raw, binary) => {
      if (binary) return;
      const msg = parse(raw);
      if (msg?.ready === true) {
        feeds.set(host, feed);
        return;
      }
      if (typeof msg?.sampling === 'boolean') {
        feed.sampling = msg.sampling;
        return;
      }
      const grant = feed.grants.get(msg?.id);
      if (!grant) return;
      if (msg.drop) {
        feed.grants.delete(msg.id);
        return;
      }
      if (typeof msg.input !== 'string' || !open(grant.primary) || grant.epoch !== grant.primary.movementEpoch)
        return;
      grant.input(msg.input);
    });
    ws.on('close', () => {
      connections.delete(ws);
      if (feeds.get(host) === feed) feeds.delete(host);
      if (stopped) return;
      const timer = setTimeout(() => {
        retries.delete(timer);
        dial(host);
      }, 5000);
      retries.add(timer);
      timer.unref();
    });
  }
  for (const host of new Set(hosts)) dial(host);
  return {
    bind(primary, { host, id, epoch }, input) {
      const feed = feeds.get(host);
      if (
        !open(feed?.ws) ||
        typeof id !== 'string' ||
        !/^[0-9a-f-]{36}$/.test(id) ||
        feed.grants.has(id) ||
        epoch !== primary.movementEpoch
      )
        return false;
      for (const grant of feed.grants.values()) if (grant.primary === primary) return false;
      const now = performance.now();
      const attempts = (primary.raceAttempts ??= new Map());
      if (now - (attempts.get(host) ?? -Infinity) < 2500) return false;
      attempts.set(host, now);
      feed.grants.set(id, { primary, epoch, input });
      control(feed.ws, { bind: id });
      return true;
    },
    reset(primary) {
      for (const { ws, grants } of feeds.values())
        for (const [id, grant] of grants) {
          if (grant.primary !== primary) continue;
          grants.delete(id);
          control(ws, { drop: id });
        }
    },
    frame(text, tick) {
      if (Buffer.byteLength(text) > 16384) return;
      for (const { ws, grants, sampling } of feeds.values())
        if (grants.size && open(ws) && ws.bufferedAmount < 8192 && (!sampling || tick % 30 === 0))
          ws.send(text, { binary: true });
    },
    close() {
      stopped = true;
      for (const timer of retries) clearTimeout(timer);
      for (const ws of connections) ws.terminate();
    },
  };
}

// The trusted feed is accepted only from the same addresses as /link.
// A browser can send input or request fewer frames, never publish state.
export function raceRelay(WebSocketServer) {
  const server = new WebSocketServer({ noServer: true, maxPayload: 4096, perMessageDeflate: false });
  const clients = new Map();
  let feed,
    sampling = false;
  function update() {
    const next = ![...clients.values()].some((c) => c.bound && !c.sampling);
    if (sampling !== next) control(feed, { sampling: next });
    sampling = next;
  }
  function dropAll() {
    for (const c of clients.values()) c.ws.terminate();
    clients.clear();
  }
  function attach(ws) {
    feed?.terminate();
    dropAll();
    feed = ws;
    sampling = false;
    heartbeat(ws);
    ws.on('close', () => {
      if (feed !== ws) return;
      feed = null;
      dropAll();
    });
    ws.on('message', (raw, binary) => {
      if (feed !== ws) return;
      if (binary) {
        // Pass through a public snapshot byte for byte. When all clients
        // sample, home already sends only one tick in thirty.
        for (const c of clients.values())
          if (
            c.bound &&
            open(c.ws) &&
            c.ws.bufferedAmount < 8192 &&
            (!c.sampling || sampling || ++c.skip % 30 === 0)
          )
            c.ws.send(raw, { binary: false });
        return;
      }
      const msg = parse(raw);
      if (msg?.drop) return clients.get(msg.drop)?.ws.terminate();
      const c = clients.get(msg?.bind);
      if (!c || c.bound || !open(c.ws)) return control(ws, { id: msg?.bind, drop: true });
      clearTimeout(c.timer);
      c.bound = true;
      update();
      control(c.ws, { ready: true });
    });
    control(ws, { ready: true });
  }
  function upgrade(req, socket, head) {
    if (!open(feed) || server.clients.size >= 128) return socket.destroy();
    server.handleUpgrade(req, socket, head, (ws) => {
      const id = randomUUID(),
        c = { ws, bound: false, sampling: false, skip: 0 };
      clients.set(id, c);
      c.timer = setTimeout(() => ws.terminate(), 6000);
      heartbeat(ws);
      ws.on('close', () => {
        clearTimeout(c.timer);
        if (!clients.delete(id)) return;
        if (c.bound) control(feed, { id, drop: true });
        update();
      });
      let since = performance.now(),
        count = 0;
      ws.on('message', (raw, binary) => {
        if (!c.bound || !open(feed) || binary || clients.get(id) !== c) return ws.terminate();
        const now = performance.now();
        if (now - since >= 1000) {
          since = now;
          count = 0;
        }
        if (++count > 100) return;
        const input = raw.toString();
        if (input === 'sample' || input === 'race') {
          c.sampling = input === 'sample';
          update();
          return;
        }
        if (feed.bufferedAmount >= 8192 || !input.startsWith('{"type":"input",')) return;
        // Never let one unusually escaped command close the shared stream.
        const packet = JSON.stringify({ id, input });
        if (Buffer.byteLength(packet) <= 8192) feed.send(packet);
      });
      control(ws, { id });
    });
  }
  return {
    attach,
    upgrade,
    close() {
      feed?.terminate();
      dropAll();
      server.close();
    },
  };
}
