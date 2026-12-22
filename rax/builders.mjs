import { randomUUID, timingSafeEqual } from 'node:crypto';
import { bowlBuildHeight, voyage } from './bowl-ship.mjs';
import { buildReason } from './diagnostics.mjs';
import {
  geometry,
  objectBoxes,
  MAX_OBJECTS,
  MAX_VERSIONS,
} from './objects.mjs';
import { wallsOf, halfOf, bodyBox, WORLD, LAB } from './world.mjs';
import { OBJECT_FORMAT, fitItemSource, sourceGeometry } from './object-language.mjs';
// Builds a guest identity may start per day.
export const GUEST_BUILDS = 5;

import { wearableCodes } from './armory.mjs';
import { ITEM_KINDS, itemOf } from './item-words.mjs';
export { ITEM_KINDS, itemOf };
// An item is hand-sized with its grip at the origin.
function asItem(shape, kind) {
  if (!kind || shape.format !== OBJECT_FORMAT) return shape;
  return sourceGeometry({ name: shape.name, source: fitItemSource(shape.source) });
}
const ITEM_HINT = {
  shoot: 'a handheld thing that shoots: grip at the origin, barrel pointing +z',
  poke: 'a handheld thing that pokes or swings: handle at the origin, reaching +z',
  throw: 'a small throwable thing, about a hand across, resting on y=0',
};
function envelope(objects) {
  return objects.flatMap((o) =>
    objectBoxes([
      {
        ...o,
        geometry: { ...o.geometry, format: undefined, motion: undefined },
      },
    ]).map((b, i) => {
      const m = o.geometry.motion;
      if (!m) return b;
      const out = {
        ...b,
        [m.axis + 'Min']: b[m.axis + 'Min'] - m.distance - 0.2,
        [m.axis + 'Max']: b[m.axis + 'Max'] + m.distance + 0.2,
      };
      if (m.type === 'fly') {
        const other = m.axis === 'x' ? 'z' : 'x';
        out[other + 'Min'] -= m.distance / 2 + 0.2;
        out[other + 'Max'] += m.distance / 2 + 0.2;
        const part = o.geometry.boxes[i],
          reach = part.part?.endsWith('wing') ? part.w : 0;
        out.yMin += m.height - 0.25 - reach;
        out.yMax += m.height + 0.25 + reach;
      }
      return out;
    }),
  );
}
// Overlap volume, zero when the boxes only touch.
const intersection = (a, b) =>
  ['x', 'y', 'z'].reduce(
    (v, k) =>
      v *
      Math.max(
        0,
        Math.min(a[k + 'Max'], b[k + 'Max']) -
          Math.max(a[k + 'Min'], b[k + 'Min']) -
          0.001,
      ),
    1,
  );
function scaleShape(shape, k) {
  return geometry({
    ...shape,
    boxes: shape.boxes.map((b) => ({
      ...b,
      x: b.x * k,
      y: b.y * k,
      z: b.z * k,
      w: b.w * k,
      h: b.h * k,
      d: b.d * k,
    })),
    motion: shape.motion && { ...shape.motion, distance: shape.motion.distance * k },
  });
}
// Not a singleton: each player may have several builds going, and any
// number of builder processes may connect and share the work.
export const PER_PLAYER = 3;
// Builds one worker runs at once. Three while builds ran on a Claude
// subscription through the personal relay; hosted inference takes a class of
// eight asking together (rax/test/class-load.mjs).
export const PER_WORKER = 8;
export const ASKED_MS = 15 * 60000; // how long a page's own request id is remembered (Builders.rid)

// The middle of the 2 m floor square a player's view lands on, as the page
// works its highlight out (client.mjs floorAim): null when they look at no
// floor, or past the room.
export function aimedSquare(player, half = WORLD) {
  const pitch = ((player.pitch || 0) * Math.PI) / 180, yaw = (player.yaw * Math.PI) / 180;
  const down = -Math.sin(pitch);
  if (!(down > 0.02)) return null;
  const t = player.y / down, flat = Math.cos(pitch);
  if (!(t > 0 && t < 60)) return null;
  const x = player.x + Math.sin(yaw) * flat * t, z = player.z + Math.cos(yaw) * flat * t;
  if (Math.abs(x) >= half || Math.abs(z) >= half) return null;
  return { x: Math.floor(x / 2) * 2 + 1, z: Math.floor(z / 2) * 2 + 1 };
}

export class Builders {
  // solids(room): what stands in a room besides builds and bodies (the
  // elevator, the lobby), plus the ways through that must stay clear.
  constructor({ token, store, rooms, send, sendText = null, publish = null, diagnostics, solids = () => [] }) {
    Object.assign(this, { token, store, rooms, send, sendText, publish, diagnostics, solids });

    this.workers = new Map();
    this.names = new Map(); // Each builder's name, from its hello.
    this.jobs = new Map();
    this.asked = new Map(); // 🔁 `owner:rid` → { id, at, result }: what each page's own request became
  }
  // 🔁 A page names each asking itself (`rid`) and may say it twice: its
  // first word got no answer in time, or its socket dropped before the
  // answer came. The same name from the same owner is the same job: while it
  // runs the page is told so again (and the job's results go to the socket
  // that asked last); once it has ended the page is told how. A page that
  // sends no `rid` (an older one) is answered as it always was.
  static rid(input) {
    return typeof input?.rid === 'string' && /^[A-Za-z0-9_-]{1,40}$/.test(input.rid) ? input.rid : null;
  }
  remember(owner, rid, id) {
    const now = Date.now();
    // Kept a quarter of an hour: far longer than a build runs or a page waits.
    for (const [key, kept] of this.asked) if (now - kept.at > ASKED_MS || this.asked.size > 512) this.asked.delete(key);
    this.asked.set(`${owner}:${rid}`, { id, at: now, result: null });
  }
  record(event, job, fields = {}) {
    this.diagnostics?.emit(event, { id: job.id, session: job.client?.diagnosticSession,
      kind: job.kind || 'object', elapsedMs: Date.now() - job.startedAt, ...fields });
  }
  phase(job, phase) {
    if (job.phase === phase) return;
    if (job.phase) this.record('build.phase', job, { phase: job.phase, phaseMs: Date.now() - (job.phaseAt || job.startedAt) });
    job.phase = phase;
    job.phaseAt = Date.now();
  }
  authorized(header) {
    const expected = Buffer.from(`Bearer ${this.token || ''}`),
      actual = Buffer.from(header || '');
    return (
      !!this.token &&
      this.token.length >= 32 &&
      expected.length === actual.length &&
      timingSafeEqual(expected, actual)
    );
  }
  // 🧩 A page that keeps shapes (it said `shapes-kept`) is sent each object's
  // geometry once per version; after that only where it stands, marked
  // `kept`. Rebuilding and re-reading every shape in the room on each build's
  // start and end was most of what a build cost the page (2026-11-23).
  static shapes(list, ws) {
    const sent = ws?.keptShapes;
    if (!sent) return list;
    if (sent.size > 4000) sent.clear(); // (bounded: past it, everything is sent once more)
    return list.map((o) => {
      const key = `${o.id}@${o.version}`;
      if (!o.geometry || !sent.has(key)) { sent.add(key); return o; }
      const { geometry, ...rest } = o;
      return { ...rest, kept: 1 };
    });
  }
  state(room, member = null, ws = null) {
    return {
      type: 'objects',
      objects: Builders.shapes(this.store.objects(room), ws),
      builder: this.workers.size > 0,
      builders: [...this.workers.keys()].map((ws) => this.names.get(ws) || 'aesel'),
      history: this.store.history(room, member ? { owner: member.owner, handle: member.handle } : null).slice(0, 24),
      tiles: this.store.tiles(room),
      walls: this.store.walls(room),
      wallRes: this.store.wallRes(room),
      screens: this.store.screens(room),
      jobs: this.jobRows(room),
    };
  }
  jobRows(room) {
    return [...this.jobs.values()]
        .filter((j) => j.room === room)
        .map((j) => ({
          id: j.id,
          owner: j.owner,
          asker: j.asker || j.owner, // (a keeper's change to someone's object is the keeper's build)
          objectId: j.objectId,
          version: j.baseVersion + 1,
          x: j.x,
          z: j.z,
          ...(j.y !== undefined && {y:j.y}),
          startedAt: j.startedAt,
          phase: j.phase || 'connecting',
          code: j.code || '',
          preview: j.preview || null,
          kind: j.kind || 'object',
          prompt: String(j.prompt || '').slice(0, 60),
          face: j.face || null,
        }));
  }
  // 🧵 A build's progress on its own: only the line of jobs, serialized once
  // for the room. Before 2026-11-23 every tick (up to ten a second) sent each
  // person the whole room (objects, walls, tiles, screens, history), and
  // packing and unpacking it held the world's clock and the page's frames.
  broadcastJobs(room) {
    this.onRoom?.(room, 'jobs');
    const current = this.rooms.get(room);
    if (!current) return;
    const word = { type: 'jobs', jobs: this.jobRows(room) };
    const text = this.sendText && JSON.stringify(word);
    for (const client of current.clients.keys())
      text ? this.sendText(client, text) : this.send(client, word);
  }
  async clearRoom(room) {
    await this.store.clearRoom(room);
    // A clean room: chalk goes too.
    const match = this.rooms.get(room)?.match;
    if (match) for (let seat = 0; seat < match.chalk.length; seat++) match.clearChalk(seat);
    this.broadcast(room);
  }
  // Put a copy of a remembered $code in front of the player, no Aesel needed.
  async restore(client, room, owner, seat, code, rid = undefined, pose = null, fades = 0, bowlBuild = false) {
    try {
      let entry = this.store.historyEntry(room, code), fetched = false;
      if (!entry) {
        fetched = true;
        const r = await fetch(`https://aesthetic.computer/api/store-kidlisp?code=${code}`, { signal: AbortSignal.timeout(6000) });
        const { source } = await r.json();
        if (typeof source !== 'string') throw Error('Unknown $' + code);
        const name = /^\s*;\s*([^\n]+)/.exec(source)?.[1] || code;
        // A code from elsewhere is an item when its own name says so ("; Pistol").
        const item = itemOf(name);
        entry = { code, name, item, effect: item && /\b(bomb|grenade|dynamite|explosive|firework|tnt)s?\b/i.test(name) ? 'explode' : null,
          geometry: sourceGeometry({ name, source }) };
      }
      if (this.store.stored(room).length >= MAX_OBJECTS) throw Error('Object capacity reached');
      const wearable = Object.keys(wearableCodes).find(kind => wearableCodes[kind] === code);
      const player = pose || this.rooms.get(room)?.match.seats[seat]?.player;
      if (!player || !owner) throw Error('Rejoin the room');
      const yaw = (player.yaw * Math.PI) / 180;
      const job = {
        id: randomUUID(), objectId: randomUUID(), owner, room, prompt: `$${code}`, baseVersion: -1, fades,
        bowlBuild, item: bowlBuild ? null : wearable || entry.item, effect: bowlBuild ? null : entry.effect,
        x: Math.round(player.x + Math.sin(yaw) * 4), z: Math.round(player.z + Math.cos(yaw) * 4),
      };
      // (An item called in from elsewhere is fitted to the hand, as a typed one is.)
      const shape = fetched && !wearable && !bowlBuild ? asItem(geometry(entry.geometry), entry.item) : geometry(entry.geometry);
      const committed = await this.store.commit(job, shape, () => this.place(job, shape));
      await this.store.setCode(room, committed.id, committed.version, code);
      this.send(client, { type: 'build-result', id: job.id, rid, objectId: committed.id, version: committed.version });
      this.broadcast(room);
    } catch (e) {
      this.send(client, { type: 'build-result', rid, error: e.message });
    }
  }
  // Give versions that predate $codes theirs.
  async backfill() {
    if (!this.publish) return;
    for (const [room, list] of Object.entries(this.store.data.rooms || {})) {
      for (const o of list) {
        const v = o.versions.at(-1);
        if (v.code || !v.geometry?.source) continue;
        try {
          await this.store.setCode(room, o.id, v.version, await this.publish(v.geometry.source));
        } catch (e) {
          console.log(`rax $code backfill failed: ${e.message}`);
        }
      }
    }
  }
  broadcast(room) {
    this.onRoom?.(room, 'state'); // (🌐 server.mjs: a room kept on another host is told there)
    const current = this.rooms.get(room);
    if (!current) return;
    current.match.setObjects(this.store.objects(room));
    for (const client of current.clients.keys())
      this.send(client, this.state(room, current.sessions?.get(client) || null, client));
  }
  all() {
    for (const room of this.rooms.keys()) this.broadcast(room);
  }
  attach(ws) {
    const work = new Set();
    this.workers.set(ws, work);
    this.all();
    let alive = true;
    ws.on('pong', () => {
      alive = true;
    });
    const heartbeat = setInterval(() => {
      if (!alive) return ws.terminate();
      alive = false;
      ws.ping();
    }, 10000);
    ws.on('message', async (raw) => {
      let data;
      try {
        data = JSON.parse(raw);
      } catch {
        ws.close(1008, 'Invalid builder response');
        return;
      }
      if (data.type === 'hello') {
        // The builder introduces itself; the world's readout names it.
        this.names.set(ws, String(data.name || 'aesel').slice(0, 24).toLowerCase());
        this.all();
        return;
      }
      if (data.type === 'resume') return this.resume(ws, work, data.jobs);
      const job = this.jobs.get(data.id);
      // A job handed back after a reconnect is this worker's again.
      if (job && !job.worker && job.adopt === data.id) {
        job.worker = ws;
        work.add(job.id);
      }
      if (!job || job.worker !== ws || !work.has(job.id) || job.finishing)
        return;
      if (data.type === 'progress') {
        if (Date.now() - (job.progressAt || 0) < 100) return;
        job.progressAt = Date.now();
        this.phase(job, ['generating', 'correcting', 'validating', 'waiting'].includes(
          data.phase,
        )
          ? data.phase
          : 'generating');
        job.code =
          typeof data.code === 'string'
            ? data.code.replace(/[^\x20-\x7e\n]/g, '').slice(-900)
            : '';
        job.preview = null;
        if (data.geometry) {
          const began = performance.now();
          job.previewCount = (job.previewCount || 0) + 1;
          try {
            const shape = asItem(geometry(data.geometry), job.item);
            job.preview = this.place(job, shape);
          } catch { job.previewRejected = (job.previewRejected || 0) + 1; }
          job.previewMaxMs = Math.max(job.previewMaxMs || 0, performance.now() - began);
        }
        this.broadcastJobs(job.room);
        return;
      }
      job.finishing = true;
      if (job.kind === 'kidlisp') {
        try {
          if (data.type !== 'built' || typeof data.source !== 'string') throw Error(typeof data.error === 'string' ? data.error.slice(0, 220) : 'Aesel could not change that KidLisp');
          if (!this.publish) throw Error('No KidLisp store');
          const code = await this.publish(data.source, this.tokenOf(job), job.parent || null);
          // 🌱 A variation of a $code (2026-11-29) is a new piece with that
          // code as its parent, stood up as a screen where it was asked for.
          // Source the store has already is no variation: it gives back an old code.
          if (job.parent && code === job.parent) throw Error(`Aesel left $${job.parent} as it was. Ask for the change another way.`);
          if (job.parent) await this.store.addScreen(job.room, { id: randomUUID(), owner: job.owner, code, x: job.x, z: job.z, yaw: job.yaw || 0, at: Date.now(), ...(job.fades ? { fades: Date.now() + job.fades } : {}) });
          else await this.store.setWall(job.room, job.face, code);
          job.outcome = 'committed';
          this.record('build.publication', job, { outcome: 'published', code });
          this.deliver(job, { type: 'build-result', id: job.id, kidlisp: code, ...(job.parent ? { parent: job.parent } : { face: job.face }) });
        } catch (e) {
          job.reason = buildReason(e);
          this.deliver(job, { type: 'build-result', id: job.id, error: e.message });
        } finally {
          this.finish(job);
        }
        return;
      }
      try {
        if (data.type !== 'built')
          throw Error(
            typeof data.error === 'string'
              ? data.error.replace(/[^\x20-\x7e]/g, '').slice(0, 220)
              : 'Aesel could not build that object',
          );
        const shape = asItem(geometry(data.geometry), job.item);
        const commitAt = performance.now();
        const committed = await this.store.commit(job, shape, () => this.place(job, shape));
        job.commitMs = performance.now() - commitAt;
        job.outcome = 'committed';
        // Each finished version is a KidLisp program: give it a $code.
        if (this.publish && committed.geometry?.source)
          this.publish(committed.geometry.source, this.tokenOf(job))
            .then(async (code) => {
              const saved = await this.store.setCode(job.room, committed.id, committed.version, code, { handle: this.handleOf(job) });
              this.record('build.publication', job, { outcome: saved ? 'published' : 'failed', code });
            })
            .then(() => this.broadcast(job.room))
            .catch((e) => this.record('build.publication', job, { outcome: 'failed', reason: buildReason(e) }));
        this.deliver(job, {
          type: 'build-result',
          id: job.id,
          objectId: job.objectId,
          version: job.baseVersion + 1,
        });
      } catch (e) {
        job.reason = buildReason(e);
        // The category alone could not say why; the compiler's own words can.
        console.warn(`rax build failed: ${job.reason}: ${String(e.message).replace(/[^\x20-\x7e]/g, '').slice(0, 220)}`);
        this.deliver(job, {
          type: 'build-result',
          id: job.id,
          error: e.message,
        });
      } finally {
        this.finish(job);
      }
    });
    ws.on('error', () => ws.terminate());
    ws.on('close', () => {
      clearInterval(heartbeat);
      this.workers.delete(ws);
      this.names.delete(ws);
      // The builder keeps working while it reconnects: hold its jobs for a
      // minute before giving up on them.
      for (const id of work) {
        const job = this.jobs.get(id);
        if (!job || job.finishing) continue;
        job.worker = null;
        job.adopt = id;
        job.orphanTimer = setTimeout(() => {
          if (job.finishing || job.worker) return;
          this.deliver(job, { type: 'build-result', id, error: 'Aesel disconnected. Your previous version is unchanged.' });
          job.outcome = 'disconnected';
          this.finish(job);
        }, 60000);
      }
      this.all();
    });
  }
  // The asking player's AC sign-in, if they have one (kept in memory only).
  handleOf(job) {
    for (const [, member] of this.rooms.get(job.room)?.sessions || []) if (member?.owner === (job.asker || job.owner) && member.handle) return member.handle;
    return job.member?.handle || null;
  }
  tokenOf(job) {
    for (const [, member] of this.rooms.get(job.room)?.sessions || []) if (member?.owner === (job.asker || job.owner) && member.token) return member.token;
    return job.member?.token || null;
  }
  // Results go to the player who asked, found by identity: their socket may
  // have changed since (a reload or a server restart).
  deliver(job, message) {
    // 🔁 Named by its page: the answer carries the name, and how it ended is kept for a page that asks again.
    if (job.rid) {
      message = { ...message, rid: job.rid };
      const kept = this.asked.get(`${job.asker || job.owner}:${job.rid}`);
      if (kept && kept.id === job.id && message.type === 'build-result') kept.result = message;
    }
    const room = this.rooms.get(job.room);
    const open = (ws) => ws && ws.readyState === 1;
    let to = open(job.client) ? job.client : null;
    if (!to && room)
      for (const [ws, member] of room.sessions || [])
        if (member?.owner === (job.asker || job.owner) && open(ws)) to = ws;
    if (to) this.send(to, message);
  }
  finish(job) {
    this.record('build.finished', job, { outcome: job.outcome || (job.reason === 'timeout' ? 'timeout' : 'failed'),
      reason: job.reason, phase: job.phase || 'connecting', phaseMs: Date.now() - (job.phaseAt || job.startedAt),
      previewCount: job.previewCount || 0, previewRejected: job.previewRejected || 0,
      previewMaxMs: job.previewMaxMs || 0, commitMs: job.commitMs });
    clearTimeout(job.timer);
    clearTimeout(job.orphanTimer);
    this.jobs.delete(job.id);
    this.workers.get(job.worker)?.delete(job.id);
    this.broadcast(job.room);
  }
  // Guests build on a small daily allowance per identity, counted here in
  // memory; signed-in players read their own braincells instead.
  guestRemaining(owner) {
    const day = new Date().toISOString().slice(0, 10);
    const used = this.guestBuilds?.get(owner);
    return GUEST_BUILDS - (used?.day === day ? used.count : 0);
  }
  spendGuest(owner) {
    const day = new Date().toISOString().slice(0, 10);
    this.guestBuilds ??= new Map();
    const used = this.guestBuilds.get(owner);
    this.guestBuilds.set(owner, { day, count: (used?.day === day ? used.count : 0) + 1 });
  }
  // `keeper`: the world's keeper may revise an object they do not own. It
  // stays its maker's; the new version is signed and published by the keeper.
  // (`player`/`member`: the asker's body and sign-in when they stand in a room
  // another host keeps, server.mjs builds for it over the link.)
  request(client, room, owner, seat, input, { guest = false, keeper = false, player: pose = null, member = null, fades = 0, bay = null, bowlBuild = false } = {}) {
    const requestId = randomUUID(), startedAt = Date.now(), rid = Builders.rid(input);
    try {
      if (!owner) throw Error('Identity is not ready');
      // 🔁 Said before: the same job, not a second one (and nothing more is spent).
      const before = rid && this.asked.get(`${owner}:${rid}`);
      const running = before && this.jobs.get(before.id);
      if (running) {
        running.client = client;
        this.send(client, { type: 'build-accepted', id: running.id, objectId: running.objectId, rid, again: true });
        return running.id;
      }
      if (before?.result) {
        this.send(client, { ...before.result, again: true });
        return null;
      }
      if (guest && this.guestRemaining(owner) <= 0)
        throw Error(`Guest braincells spent (${GUEST_BUILDS} a day). Sign in to keep building.`);
      const prompt =
        typeof input.prompt === 'string' ? input.prompt.trim() : '';
      if (!prompt || prompt.length > 280 || /[\x00-\x1f]/.test(prompt))
        throw Error('Use 1–280 characters');
      if ([...this.jobs.values()].filter((j) => (j.asker || j.owner) === owner).length >= PER_PLAYER)
        throw Error(`Aesel is already making ${PER_PLAYER} things for you`);
      const existing = input.objectId
        ? this.store.get(room, input.objectId)
        : null;
      if (input.objectId && (!existing || (existing.owner !== owner && !keeper)))
        throw Error('Only the owner can revise this object');
      if (existing && input.baseVersion !== existing.version)
        throw Error('Object changed; reopen the prompt');
      if (existing?.version >= MAX_VERSIONS - 1)
        throw Error('Version limit reached');
      if (!existing && this.store.stored(room).length >= MAX_OBJECTS)
        throw Error('Object capacity reached');
      // The least busy builder with room takes it.
      const worker = [...this.workers]
        .filter(([, work]) => work.size < PER_WORKER)
        .sort((a, b) => a[1].size - b[1].size)[0]?.[0];
      if (!worker)
        throw Error(
          this.workers.size
            ? 'Aesel is busy. Try again shortly.'
            : 'Aesel is offline',
        );
      const player = pose || this.rooms.get(room)?.match.seats[seat]?.player;
      if (!player) throw Error('Rejoin the room');
      // An object keeps its kind; one built before typed items existed takes
      // the kind its first prompt names, from this version on.
      const named = existing ? existing.first : prompt;
      const item = bowlBuild ? null : existing?.item || (!existing && ITEM_KINDS.includes(input.item) ? input.item : itemOf(named));
      // What an item does beyond its kind: explosives go off.
      const effect = existing?.item
        ? existing.effect
        : item && /\b(bomb|grenade|dynamite|explosive|firework|tnt)s?\b/i.test(named)
          ? 'explode'
          : null;
      const yaw = (player.yaw * Math.PI) / 180;
      const aimed = aimedSquare(player, halfOf(room));
      // Build from chalk: the player's strokes become a sketch to follow,
      // and the object goes where they were drawn.
      const strokes = input.chalk ? this.rooms.get(room)?.match.chalk[seat] || [] : [];
      const points = strokes.flat();
      let sketch = null;
      if (points.length >= 2) {
        const cx = Math.round(points.reduce((n, p) => n + p.x, 0) / points.length);
        const cz = Math.round(points.reduce((n, p) => n + p.z, 0) / points.length);
        const step = Math.max(1, Math.ceil(points.length / 80));
        const lines = strokes
          .map((s) => s.filter((_, k) => k % step === 0 || k === s.length - 1))
          .filter((s) => s.length >= 2)
          .map((s) => s.map((p) => `${(p.x - cx).toFixed(1)} ${p.y.toFixed(1)} ${(p.z - cz).toFixed(1)}`).join(', '));
        sketch = { x: cx, z: cz, text: lines.map((l, k) => `stroke ${k + 1}: ${l}`).join('; ') };
      }
      const job = {
        id: requestId,
        objectId: existing?.id || randomUUID(),
        owner: existing?.owner || owner,
        asker: owner,
        room, bowlBuild,
        fades, // ✨ a conjuring: how long it stands (ms; 0: it stays)
        prompt,
        item,
        effect,
        baseVersion: existing?.version ?? -1,
        // A new build stands on the floor square the builder is looking at
        // (the one the page highlights); looking at no floor, 6 m ahead.
        x: existing?.x ?? bay?.x ?? sketch?.x ?? aimed?.x ?? Math.round(player.x + Math.sin(yaw) * 6),
        z: existing?.z ?? bay?.z ?? sketch?.z ?? aimed?.z ?? Math.round(player.z + Math.cos(yaw) * 6),
        // 🤖 A build on one of the lab's bays (server.mjs, world.mjs LAB_BAYS) stands on the lab's floor, on the bay; a change keeps its height.
        ...(existing?.y !== undefined ? { y: existing.y } : bay ? { y: LAB.floor, bay: bay.k } : {}),
        sketch: sketch?.text || null,
        client,
        worker,
        startedAt,
        rid,
        member, // (in memory only: never in what is written down of a job)
      };
      // Reserve a visible initial footprint even before the first code arrives.
      try {
        this.place(
          job,
          existing?.geometry || {
            name: 'Footprint',
            boxes: [{ x: 0, y: 0.1, z: 0, w: 2, h: 0.2, d: 3 }],
          },
        );
      } catch {}
      job.timer = setTimeout(() => {
        if (job.finishing) return;
        job.outcome = 'timeout';
        this.send(worker, { type: 'cancel', id: job.id });
        // (To whoever asked, on the socket they have now: the one they asked on may be gone.)
        this.deliver(job, {
          type: 'build-result',
          id: job.id,
          error: 'Aesel timed out. Try again.',
        });
        this.finish(job);
      }, 180000);
      if (guest) this.spendGuest(owner);
      this.jobs.set(job.id, job);
      if (rid) this.remember(owner, rid, job.id);
      this.record('build.accepted', job);
      this.workers.get(worker).add(job.id);
      this.send(worker, {
        type: 'build',
        id: job.id,
        prompt: [item ? `${prompt} (${ITEM_HINT[item]})` : prompt, job.sketch && `Follow this chalk sketch the player drew (x y z in metres, object origin at 0 0 0, y up); make its shape out of these lines: ${job.sketch}`].filter(Boolean).join('\n').slice(0, 6000),
        previous: existing?.geometry || null,
        meta: Builders.meta(job),
      });
      this.send(client, {
        type: 'build-accepted',
        id: job.id,
        objectId: job.objectId,
        rid: rid || undefined,
      });
      this.broadcast(room);
      return job.id;
    } catch (e) {
      this.record('build.rejected', { id: requestId, startedAt, client }, { reason: buildReason(e) });
      this.send(client, { type: 'build-result', id: requestId, rid: rid || undefined, error: e.message });
      return null;
    }
  }
  static meta(job) {
    const { id, objectId, owner, asker, room, prompt, item, effect, baseVersion, x, y, z, bay, yaw, sketch, startedAt, kind, face, code, parent, rid } = job;
    return { id, objectId, owner, asker, room, prompt, item, effect, baseVersion, x, y, z, bay, yaw, sketch, startedAt, kind, face, code, parent, rid };
  }
  // A stored $code's source (nothing when the store has no such code).
  async source(code) {
    const r = await fetch(`https://aesthetic.computer/api/store-kidlisp?code=${code}`, { signal: AbortSignal.timeout(6000) });
    return (await r.json()).source;
  }
  // Change a wall's KidLisp: a job of its own kind, handed to a builder.
  // 🌱 2026-11-29: or change any stored $code (`input.code` in place of a
  // `face`): a sentence at the prompt that names one ("make $6q8 more
  // detailed"). The wall is left alone; the result is a new code whose parent
  // is the named one, stood up as a screen at `screen` ({ x, z, yaw }).
  // (`guest`, `fades`: as in `request`. Anyone may ask for a variation, so
  // a guest's is counted; a wall is changed by its keeper alone.)
  async requestKidlisp(client, room, owner, input, { guest = false, fades = 0, screen = null } = {}) {
    const requestId = randomUUID(), startedAt = Date.now(), rid = Builders.rid(input) || undefined;
    try {
      const named = input.code !== undefined;
      const parent = named && typeof input.code === 'string' ? /^\$?([A-Za-z0-9]{2,16})$/.exec(input.code)?.[1] : null;
      const face = !named && ['north', 'west'].includes(input.face) ? input.face : null;
      const prompt = typeof input.prompt === 'string' ? input.prompt.trim().slice(0, 280) : '';
      if (named && (!owner || !parent || !prompt || !screen)) throw Error('Name a $code and say how to change it');
      if (!owner || (!face && !parent) || !prompt) throw Error('Choose a change for the wall');
      if (parent && guest && this.guestRemaining(owner) <= 0)
        throw Error(`Guest braincells spent (${GUEST_BUILDS} a day). Sign in to keep building.`);
      if ([...this.jobs.values()].filter((j) => (j.asker || j.owner) === owner).length >= PER_PLAYER)
        throw Error(`Aesel is already making ${PER_PLAYER} things for you`);
      const worker = [...this.workers].filter(([, w]) => w.size < PER_WORKER).sort((a, b) => a[1].size - b[1].size)[0]?.[0];
      if (!worker) throw Error(this.workers.size ? 'Aesel is busy. Try again shortly.' : 'Aesel is offline');
      const code = parent || this.store.walls(room)[face];
      const source = await this.source(code);
      if (parent && typeof source !== 'string') throw Error(`Unknown $${parent}`);
      const job = { id: requestId, kind: 'kidlisp', face, code, owner, room, prompt, objectId: null, baseVersion: 0, x: 0, z: 0, client, worker, startedAt, rid,
        ...(parent ? { parent, fades, x: screen.x, z: screen.z, yaw: screen.yaw } : {}) };
      job.timer = setTimeout(() => {
        if (job.finishing) return;
        job.outcome = 'timeout';
        this.send(worker, { type: 'cancel', id: job.id });
        this.deliver(job, { type: 'build-result', id: job.id, error: 'Aesel timed out. Try again.' });
        this.finish(job);
      }, 180000);
      if (parent && guest) this.spendGuest(owner);
      this.jobs.set(job.id, job);
      this.record('build.accepted', job);
      this.workers.get(worker).add(job.id);
      this.send(worker, { type: 'build', kind: 'kidlisp', id: job.id, prompt, source, meta: { ...Builders.meta(job), kind: 'kidlisp', face, code } });
      this.send(client, { type: 'build-accepted', id: job.id, kidlisp: true, face, rid });
      this.broadcast(room);
    } catch (e) {
      this.record('build.rejected', { id: requestId, startedAt, client, kind: 'kidlisp' }, { reason: buildReason(e) });
      this.send(client, { type: 'build-result', id: requestId, rid, error: e.message });
    }
  }
  // A builder that reconnects hands back the jobs it was still working on.
  resume(ws, work, list = []) {
    for (const entry of list.slice(0, PER_WORKER * 2)) {
      const m = entry?.meta;
      // The room may not be open yet (nobody back since the restart); the
      // job waits for it and shows when someone joins.
      if (!m || typeof m.id !== 'string' || this.jobs.has(m.id) || typeof m.room !== 'string') continue;
      const job = { ...m, worker: ws, client: null, phase: entry.phase || 'generating', code: entry.code || '' };
      job.timer = setTimeout(() => {
        if (job.finishing) return;
        job.outcome = 'timeout';
        this.deliver(job, { type: 'build-result', id: job.id, error: 'Aesel timed out. Try again.' });
        this.finish(job);
      }, 180000);
      this.jobs.set(job.id, job);
      if (Builders.rid(job)) this.remember(job.asker || job.owner, job.rid, job.id); // 🔁 (a page asking again after the restart finds it)
      work.add(job.id);
      this.broadcast(job.room);
    }
  }
  cancel(owner, room) {
    // The newest of this player's builds.
    const job = [...this.jobs.values()].reverse().find(
      (j) => (j.asker || j.owner) === owner && j.room === room,
    );
    if (!job || job.finishing) return;
    this.send(job.worker, { type: 'cancel', id: job.id });
    this.deliver(job, {
      type: 'build-result',
      id: job.id,
      cancelled: true,
    });
    job.outcome = 'cancelled';
    this.finish(job);
  }
  // Builds standing where the room must stay clear (left there before the
  // tower came, say) are stood aside, nearest free spot first.
  async tidy(room) {
    const solids = this.solids(room);
    let moved = 0;
    for (const o of this.store.objects(room)) {
      if (o.item) continue;
      if (!envelope([o]).some((b) => solids.some((s) => intersection(b, s) > 1e-6))) continue;
      const job = { room, objectId: o.id, x: o.x, z: o.z };
      this.place(job, o.geometry);
      if (job.x === o.x && job.z === o.z) continue;
      await this.store.moveObject(room, o.id, job.x, job.z);
      moved++;
    }
    return moved;
  }
  place(job, shape) {
    if (job.bay !== undefined || (job.y !== undefined && !job.bowlBuild)) return shape; // 🤖 (on a bay it stands where it was asked: the lab's floor is not the roof's court)
    const players =
      this.rooms
        .get(job.room)
        ?.match.seats.filter(Boolean)
        .map((s) => bodyBox(s.player)) || [];
    const half = halfOf(job.room);
    const match = this.rooms.get(job.room)?.match;
    const course = job.bowlBuild && voyage((match?.now?.() ?? Date.now())/1000,match?.focusedBowl);
    const occupied = [
      ...wallsOf(half),
      ...(course ? [{xMin:-1,xMax:1,yMin:0,yMax:22,zMin:-1,zMax:1}] : []),
      ...envelope(
        this.store.objects(job.room).filter((o) => o.id !== job.objectId),
      ),
      ...players,
      ...this.solids(job.room),
    ];
    // Keep looking until it fits: the asked-for spot, then every metre of the
    // court nearest first, then the same at smaller scales. If the room is
    // truly full, take the spot with the least overlap. Never refuse.
    // Measured from where the build was asked for, every time: the first
    // footprint's spot must not drag the finished shape further away.
    // Every half metre, so a build asked for at the room's edge or beside
    // its builder lands next to the spot, not across the room.
    job.asked ??= { x: job.x, z: job.z };
    const { x: ax, z: az } = job.asked;
    const positions = [[ax, az]];
    for (let x = Math.round(ax) - 16; x <= Math.round(ax) + 16; x += 0.5)
      for (let z = Math.round(az) - 16; z <= Math.round(az) + 16; z += 0.5)
        if (Math.abs(x) <= half - 2 && Math.abs(z) <= half - 2) positions.push([x, z]);
    positions.sort((a, b) => Math.hypot(a[0] - ax, a[1] - az) - Math.hypot(b[0] - ax, b[1] - az));
    const scalable = shape.format !== OBJECT_FORMAT;
    let best = null;
    for (const k of scalable ? [1, 0.85, 0.7, 0.55, 0.4] : [1]) {
      const sized = k === 1 ? shape : scaleShape(shape, k);
      for (const [x, z] of positions) {
        if (course && (Math.hypot(x,z) < 1.7 || Math.hypot(x,z) > 12.8)) continue;
        const y = course ? bowlBuildHeight(course,x,z) : undefined;
        const boxes = envelope([{ x, y, z, geometry: sized }]);
        if (
          boxes.some(
            (b) => b.xMin < -half + 1 || b.xMax > half - 1 || b.zMin < -half + 1 || b.zMax > half - 1,
          )
        )
          continue;
        const overlap = boxes.reduce(
          (sum, b) => sum + occupied.reduce((t, o) => t + intersection(b, o), 0),
          0,
        );
        if (overlap < 1e-6) {
          job.x = x;
          job.z = z;
          if (course) job.y = y;
          return sized;
        }
        if (!best || overlap < best.overlap) best = { overlap, x, y, z, sized };
      }
    }
    if (best) {
      job.x = best.x;
      job.z = best.z;
      if (course) job.y = best.y;
      return best.sized;
    }
    job.x = 0;
    job.z = course ? 4 : 0;
    if (course) job.y = bowlBuildHeight(course,job.x,job.z);
    return shape;
  }
  close() {
    for (const job of this.jobs.values()) {
      this.record('build.finished', job, { outcome: 'shutdown', phase: job.phase || 'connecting' });
      clearTimeout(job.timer);
      clearTimeout(job.orphanTimer);
    }
    for (const worker of this.workers.keys()) worker.terminate();
    this.jobs.clear();
  }
}
