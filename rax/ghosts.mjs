// 👻 The people in the Roblox raX room (roblox/titles/rax), seen here as
// ghosts, and the people here seen there (2027-01-01, @jeffrey: "can rax.ac
// show ambient ghost shadows of robloxians and vice versa", "just by
// transmitting the xyz and matching those up", "anyway we can make it less
// latent").
//
// A Roblox server posts its bodies to /ghosts about six times a second and is
// answered with ours, in the same shape:
//   {"server":"<8 hex>","at":<unix ms>,"bodies":[[slot,x,y,z,vx,vy,vz,yaw], …]}
//   {"at":<unix ms>,"bodies":[[slot,x,y,z,vx,vy,vz,yaw], …]}
// Everything is in rax's own measure: metres and metres a second on rax's
// axes, the point at the feet, yaw in degrees as a player keeps it (0 looks
// along +z, 90 along +x: world.mjs direction). A slot is a small whole number
// and nothing else. No name, handle or id crosses either way: Roblox keeps a
// player's name inside Roblox, and a handle from here is an outside name there.
//
// Only a post with the secret (RAX_GHOSTS_SECRET, in the header x-rax-ghosts)
// is taken. With none set the server answers 404 and none of this runs.
//
// A ghost is a head and a shadow. It is not a seat: nothing meets it, it
// makes no sound, and it is in no score, /people or /map.
//
// Less late: a body is drawn ahead along its velocity by the age of what was
// last heard of it. The two machines' clocks are not the same clock, so the
// post's `at` is not used for that. The age is counted from when the sample
// arrived, on each machine by its own clock, and ALLOW is added for the way
// there, which nothing measures.
import { CFG, eyeHeightOf } from './world.mjs';

export const GHOSTS = Object.freeze({
  bodies: 64, servers: 4, // (the most one Roblox server may send, and the most servers kept at once)
  post: 8192, // (bytes: 64 bodies are under 5,000)
  gone: 2000, // (ms unheard before a server's bodies, or one body on a page, are dropped)
  far: 500, fast: 200, // (m from the middle and m/s: a number past these is not a body in the bowl)
  allow: .1, ahead: .4, // (s: added for the way here; the farthest ahead a body is ever drawn)
  ease: 14, // (a second: how fast what is drawn closes on where the body should be)
});
const G = GHOSTS;
const cm = n => Math.round(n * 100) / 100 || 0;
const turn360 = yaw => ((yaw % 360) + 360) % 360;

// Are the two the same secret? Every letter is looked at whatever the others
// were, so how long this takes says nothing of where they first differ.
export function sameSecret(given, secret) {
  if (typeof given !== 'string' || typeof secret !== 'string' || !secret) return false;
  let differ = given.length ^ secret.length;
  for (let i = 0; i < secret.length; i++) differ |= (given.charCodeAt(given.length ? i % given.length : 0) || 0) ^ secret.charCodeAt(i);
  return differ === 0;
}

// A post, read: { server, at, bodies } with each body [slot, x, y, z, vx, vy, vz, yaw],
// or null. One wrong thing anywhere and none of it is taken.
export function readPost(post) {
  if (!post || typeof post !== 'object' || Array.isArray(post)) return null;
  const { server, at, bodies } = post;
  if (typeof server !== 'string' || !/^[0-9a-f]{8}$/.test(server)) return null;
  if (!Number.isFinite(at) || at < 0 || !Array.isArray(bodies) || bodies.length > G.bodies) return null;
  const slots = new Set(), read = [];
  for (const body of bodies) {
    if (!Array.isArray(body) || body.length !== 8 || !body.every(n => typeof n === 'number' && Number.isFinite(n))) return null;
    const [slot, x, y, z, vx, vy, vz, yaw] = body;
    if (!Number.isInteger(slot) || slot < 0 || slot > 255 || slots.has(slot)) return null;
    if (Math.max(Math.abs(x), Math.abs(y), Math.abs(z)) > G.far || Math.max(Math.abs(vx), Math.abs(vy), Math.abs(vz)) > G.fast) return null;
    slots.add(slot);
    read.push([slot, cm(x), cm(y), cm(z), cm(vx), cm(vy), cm(vz), Math.round(turn360(yaw)) % 360]);
  }
  return { server, at, bodies: read };
}

// Is this match the bowl the Roblox room is a copy of? The open raxbowl with
// nothing on: not a competitive match, not focused, on ice or under snow
// (match.focusedBowl), and no scheme but practice (Flying Heads and the
// tower's trampoline stand people somewhere else). `slab.ship` is the bare
// stone disc with the bowl sunk in it (world.mjs slabs), and the flat ice is
// a `ship` too, marked `ice`.
export const bowlOpen = match => !!match && !match.competitive && !match.focusedBowl && match.stageScheme === 'practice' && !!match.slab?.ship && !match.slab.ice;

// The living bodies in a match's seats, as the other side gets them. A
// player's y is at the eye (world.mjs eyeHeightOf), so that comes off. The
// slot is the seat's number, which says nothing of who sits in it.
export function webBodies(seats) {
  const bodies = [];
  for (const [seat, s] of (seats || []).entries()) {
    const p = s?.player;
    if (!p?.alive || ![p.x, p.y, p.z, p.yaw].every(Number.isFinite)) continue;
    bodies.push([seat, cm(p.x), cm(p.y - eyeHeightOf(p)), cm(p.z), cm(p.vx || 0), cm(p.vy || 0), cm(p.vz || 0), Math.round(turn360(p.yaw)) % 360]);
  }
  return bodies;
}

// What the Roblox servers last sent, kept until unheard for two seconds.
// `turn` goes up whenever what `rows` would give has changed, so the room
// tells its pages only then.
export function createGhosts({ secret = process.env.RAX_GHOSTS_SECRET, now = Date.now } = {}) {
  const servers = new Map(); // server → { n, heard, bodies }
  let turn = 0, count = 0;
  const sweep = () => { for (const [id, s] of servers) if (now() - s.heard >= G.gone) { servers.delete(id); turn++; } };
  return {
    on: typeof secret === 'string' && secret.length > 0,
    allowed: given => sameSecret(given, secret),
    get turn() { sweep(); return turn; },
    // A read post (readPost) is kept in place of that server's last. False: there are servers enough already.
    take(post) {
      sweep();
      const kept = servers.get(post.server);
      if (!kept && servers.size >= G.servers) return false;
      servers.set(post.server, { n: kept?.n ?? count++ % 256, heard: now(), bodies: post.bodies });
      turn++;
      return true;
    },
    clear() { if (servers.size) { servers.clear(); turn++; } },
    // [id, x, y, z, vx, vy, vz, yaw, age]: every body kept, for the pages. The id is
    // a number for telling one ghost from the next and no more (which server it was,
    // counted from when this process began, and its slot there). The age is the
    // ms since its post arrived.
    rows() {
      sweep();
      const rows = [];
      for (const s of servers.values()) {
        const age = Math.max(0, Math.round(now() - s.heard));
        for (const [slot, ...rest] of s.bodies) rows.push([s.n * 256 + slot, ...rest, age]);
      }
      return rows;
    },
  };
}

// Where a body heard at [x, y, z] going [vx, vy, vz] is drawn `age` seconds
// on: ahead along its velocity, by no more than GHOSTS.ahead. Only a rising
// body is moved in y. One that falls would be put through a floor this does
// not know of, so it waits at the height it was heard at for the next sample.
export function ahead(x, y, z, vx, vy, vz, age) {
  const t = Math.min(G.ahead, Math.max(0, age || 0));
  return [x + vx * t, y + Math.max(0, vy) * t, z + vz * t];
}

// The ghosts on a page. `take` is given the room's rows as they arrive;
// `shown` gives [x, y, z, yaw] for each to be drawn now, eased toward where
// it should be and never snapped there (save the first time it is seen).
export class Shades {
  #bodies = new Map(); // id → { sample, at, heard, shown, then }
  take(rows, now) {
    if (!Array.isArray(rows)) return;
    const told = new Set();
    for (const row of rows.slice(0, G.bodies * G.servers)) {
      if (!Array.isArray(row) || row.length !== 9 || !row.every(Number.isFinite)) continue;
      const [id, x, y, z, vx, vy, vz, yaw, age] = row;
      const kept = this.#bodies.get(id) || {};
      told.add(id);
      // (The same sample told again with a greater age is the same moment: `at` is when it reached the room.)
      this.#bodies.set(id, { ...kept, sample: [x, y, z, vx, vy, vz, yaw], at: now - Math.max(0, age), heard: now });
    }
    // (The rows are everyone there is: one who is not among them has left.)
    for (const id of this.#bodies.keys()) if (!told.has(id)) this.#bodies.delete(id);
  }
  shown(now) {
    const out = [];
    for (const [id, b] of this.#bodies) {
      if (now - b.at >= G.gone || now - b.heard >= G.gone) { this.#bodies.delete(id); continue; }
      const [x, y, z, vx, vy, vz, yaw] = b.sample;
      const to = ahead(x, y, z, vx, vy, vz, (now - b.at) / 1000 + G.allow);
      if (!b.shown) b.shown = [...to, yaw];
      else {
        const k = 1 - Math.exp(-G.ease * Math.min(.25, Math.max(0, now - b.then) / 1000));
        for (let i = 0; i < 3; i++) b.shown[i] += (to[i] - b.shown[i]) * k;
        b.shown[3] = turn360(b.shown[3] + (((yaw - b.shown[3] + 540) % 360 + 360) % 360 - 180) * k); // (the short way round)
      }
      b.then = now;
      out.push(b.shown);
    }
    return out;
  }
}

// The solid a ghost's shadow is cast from: a body's height and breadth, standing on its feet (view.mjs castActor).
export const GHOST_BODY = Object.freeze([Object.freeze({ x: 0, y: (CFG.eyeHeight + .1) / 2, z: 0, w: .5, h: CFG.eyeHeight + .1, d: .3 })]);
