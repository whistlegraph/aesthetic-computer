import { randomUUID } from 'node:crypto';
import { Match } from './match.mjs';
import { MAX_PLAYERS, STAGE } from './world.mjs';
import { SEAT_IDLE_MS } from './net.mjs'; // 🪑 (the page counts down to the same moment)

// Connections are not people. Duplicate verified handles share one player slot,
// held by the newest of them.
export const microphoneAllowed = r => !!(r.ready && r.signedIn && r.micAccount && r.micAccount === r.accountId && r.handle?.toLowerCase() === 'jeffrey');

// The artist can leave the controls untouched during a broadcast. Only a
// connected account can keep the body here, never the TV's watch socket.
export const keepsSeat = r => !!(r.ready && r.signedIn && r.accountId && r.handle?.toLowerCase() === 'jeffrey');

export class Room {
  // `guests` is unrestricted local play. A public trial is a distinct,
  // limited seat, granted by the server to an active game page.
  // `born` is given the bowl before anything else touches it, and may give back the bowl this room is to hold in its place (tape.mjs: a bowl on tape is taped from its birth).
  constructor(send, { guests = true, connections = new Set(), equip, competitive = false, born } = {}) {
    this.send = send;
    this.connections = connections;
    this.guests = guests;
    this.equip = equip;
    this.match = new Match();
    this.match = born?.(this.match) ?? this.match;
    this.match.competitive = competitive;
    this.capacity = competitive ? 2 : MAX_PLAYERS;
    this.clients = new Map();
    this.sessions = new Map();
    // 🧍 Bodies with nobody at them: person → { seat, about }. A body stays in the world while its screen looks on as a drone (server.mjs `take-drone`); it stands idle, and is taken up again by its own handle.
    this.parked = new Map();
    this.members = Array(MAX_PLAYERS).fill(null);
  }
  add(ws, pending = false, dropIn = false, trial = false) {
    const record = {
      ws, room: this,
      seat: -1,
      handle: null,
      colors: null,
      owner: null,
      droneName: null,
      ready: !pending,
      trial, dropIn,
      welcomed: false,
    };
    this.connections.add(record);
    this.sessions.set(ws, record);
    this.clients.set(ws, -1);
    this.assign();
    return record;
  }
  // One person, one seat: a handle, else the guest's owner token, else the connection.
  person(r) {
    return r.handle?.toLowerCase() || r.owner || r;
  }
  // Set insertion order is connection order, even after a room crossing.
  counterpart(handle, except = null, seated = false) {
    if (!handle) return null;
    let newest = null;
    for (const r of this.connections)
      if (r !== except && r.ready && (!seated || r.seat >= 0) && r.handle?.toLowerCase() === handle.toLowerCase()) newest = r;
    return newest;
  }
  // 🧍 A seated screen lets go of its body, which stays where it stands.
  park(r) {
    if (r.seat < 0) return false;
    this.match.duel.leave(r.seat);
    this.match.bowlBall?.watch(this.match.seats[r.seat]);
    delete r.screenFocus;
    this.parked.set(this.person(r), { seat: r.seat, about: this.public(r), lastInputAt: r.lastSeatInputAt });
    this.match.handover(r.seat);
    r.seat = -1;
    return true;
  }
  // 🧍 A screen that looks on and has no body anywhere is given one, standing idle.
  stand(r) {
    const key = this.person(r);
    if (this.match.competitive || this.handoff || r.seat >= 0 || r.seatExpired || this.parked.has(key)) return false;
    const seat = this.match.join();
    if (!(seat >= 0)) return false;
    this.parked.set(key, { seat, about: this.public(r), lastInputAt: Date.now() });
    this.equip?.(r,this.match.seats[seat]);
    r.onSpawn?.(seat);
    delete r.onSpawn;
    return true;
  }
  // 🧍 Its person is gone from every screen: the body leaves.
  unpark(key) {
    const kept = this.parked.get(key);
    if (!kept) return false;
    this.parked.delete(key);
    this.match.leave(kept.seat);
    return true;
  }
  expireIdleSeats(now) {
    const expired = new Set();
    for (const r of this.sessions.values()) {
      if (r.seat < 0 || now - r.lastSeatInputAt < SEAT_IDLE_MS) continue;
      // A connected bowl player stays in first person even when still.
      // The shared console has its own timed seat rotation.
      if ((this.key === STAGE && !r.ff1 && !r.trial) || keepsSeat(r)) continue;
      expired.add(this.person(r));
      this.send(r.ws, { type: 'seat-idle' });
    }
    for (const [person, body] of this.parked) {
      if (now - body.lastInputAt < SEAT_IDLE_MS) continue;
      if (person === 'jeffrey' && [...this.connections].some(keepsSeat)) continue;
      this.unpark(person);
      expired.add(person);
    }
    if (!expired.size) return;
    // Sibling spectator screens stay in flight until one explicitly asks for the body.
    for (const r of this.connections) {
      if (!expired.has(this.person(r)) || (r.room !== this && r.seat >= 0)) continue;
      r.seatExpired = true;
      r.drone = true;
    }
    this.assign();
  }
  // Set insertion order is connection order, even after a room crossing.
  assign(handle = null) {
    const winners = new Map();
    for (const r of this.connections)
      if (r.handle && r.ready && !r.drone) winners.set(r.handle.toLowerCase(), r); // (🚁 a screen that chose to look on is never given the body: server.mjs `take-drone`)
    const affected = new Set([this]);
    if (handle) for (const r of this.connections)
      if (r.handle?.toLowerCase() === handle.toLowerCase()) affected.add(r.room);
    for (const room of affected) room.assignLocal(winners);
    for (const room of affected) room.broadcast();
  }
  // A transfer must keep the body, including its score. A waiting trial
  // can't push a player out, but a handle gets the same priority as on join.
  hasSpaceFor(r) {
    if (this.handoff || this.match.competitive) return false;
    if (this.match.seats.includes(null) || this.parked.has(this.person(r))) return true;
    return !!r.handle && this.match.seats.some(s=>s?.trial);
  }
  assignLocal(winners) {
    const latest = new Map();
    const accounts = new Set();
    for (const r of this.sessions.values()) {
      if (!r.ready || r.seatExpired || (r.handle ? winners.get(r.handle.toLowerCase()) !== r : !this.guests && !r.trial)) continue;
      if (this.match.competitive) {
        if (r.drone || r.trial || (!this.guests && !(r.signedIn && r.accountId && r.handle))) continue;
        if (r.accountId && accounts.has(r.accountId)) continue;
        if (r.accountId) accounts.add(r.accountId);
      }
      latest.set(this.person(r), r);
    }
    for (const [key, r] of latest) {
      if (r.seat >= 0) continue;
      // (🧍 its own body is standing here idle: taken up as it stands)
      const kept = this.parked.get(key);
      if (kept) { this.parked.delete(key); r.seat = kept.seat; this.match.handover(r.seat); continue; }
      for (const o of this.sessions.values())
        if (o !== r && o.seat >= 0 && this.person(o) === key) {
          r.seat = o.seat; // Handed over: same seat, same player, no leave or join.
          o.seat = -1;
          this.match.handover(r.seat);
          break;
        }
    }
    // Authentication may finish after an entire queue has connected.
    // Keep occupied seats first, then fill vacancies in arrival order.
    const candidates = [...latest.values()];
    const capacity = (this.match.competitive ? 2 : this.capacity) - this.parked.size;
    if (candidates.length > capacity)
      candidates.sort((a,b) => Number(!!a.trial) - Number(!!b.trial) ||
        Number(b.seat >= 0) - Number(a.seat >= 0));
    const selected = candidates.slice(0, capacity);
    for (const r of this.sessions.values())
      if (r.seat >= 0 && !selected.includes(r)) {
        this.match.leave(r.seat);
        r.seat = -1;
      }
    for (const r of selected) {
      // Only a newly created body arrives from above. A handover or a
      // parked body already has a pose and consumes the request too.
      if (r.seat < 0 && !this.handoff) {
        r.seat = this.match.join(r.dropIn && this.key === STAGE && this.match.stageScheme === 'practice');
        if (r.seat >= 0) r.onSpawn?.(r.seat);
      }
      if (r.seat >= 0) {
        this.match.seats[r.seat].trial = !!r.trial && !r.handle;
        // Identity can arrive or change while the same body stays seated.
        this.equip?.(r,this.match.seats[r.seat]);
        r.dropIn = false;
        delete r.onSpawn;
      }
    }
    this.members = Array(MAX_PLAYERS).fill(null);
    for (const { seat, about } of this.parked.values()) this.members[seat] = { ...about, seat, role: 'player', idle: true };
    for (const r of this.sessions.values()) {
      const previous = this.clients.get(r.ws);
      if (previous !== r.seat) {
        delete r.tvPlayedAt;
        delete r.wristFace;
        delete r.screenFocus;
        if (r.seat >= 0) r.lastSeatInputAt = Date.now();
      }
      this.clients.set(r.ws, r.seat);
      if (r.seat >= 0) this.members[r.seat] = this.public(r);
      if (r.welcomed && previous !== r.seat)
        this.send(r.ws, {
          type: 'role',
          seat: r.seat,
          role: r.seat < 0 ? 'spectator' : 'player',
        });
    }
    this.fairPlay?.checkRoster();
  }
  setHandleColors(handle, colors) {
    // A drone can leave its body on another floor before the palette arrives.
    const key = handle.toLowerCase();
    const parked = this.parked.get(key)?.about;
    let changed = false;
    for (const record of [...this.sessions.values(), ...this.members, parked]) {
      if (record?.handle?.toLowerCase() !== key || record.colors === colors) continue;
      record.colors = colors;
      changed = true;
    }
    if (changed) this.broadcast();
  }
  public(r) {
    return {
      seat: r.seat,
      role: r.seat < 0 ? 'spectator' : 'player',
      handle: r.handle,
      ...(r.seat < 0 && !r.handle && r.guestView && { guestView: r.guestView }),
      ...(r.seat >= 0 && r.screenFocus && { screenFocus: r.screenFocus }),
      ...(r.seat >= 0 && r.reticle !== undefined && { reticle: r.reticle }),
      ...(r.ff1 && { surface: 'ff1' }),
      ...(r.country && { country: r.country }), // 🏳️ (server.mjs: from Cloudflare, two letters)
      name: r.droneName, // 🚁 (a handle's drone has its own name too, 2026-11-30: its deaths are counted under it)
      colors: r.colors,
      owner: r.owner,
    };
  }
  setACView(r, view) {
    if (view !== null && view !== 'prompt' && view !== 'piece') return;
    if ((r.acView ?? null) === view) return;
    r.acView = view;
    // Fold rapid screen switches into a single roster update, including
    // the final return to play even if it follows a switch immediately.
    this.viewChange ??= setTimeout(() => this.broadcast(), 100);
  }
  // The covering screen belongs to a connection, never to a parked body,
  // a departure or a recording of the room.
  presence(r) {
    const member = this.public(r);
    if (r.acView) {
      member.acView = r.acView;
      if (r.seat < 0 && r.eye) member.eye = r.eye;
    }
    return member;
  }
  broadcast() {
    clearTimeout(this.viewChange);
    this.viewChange = null;
    const unique = new Map();
    let spectators = 0;
    for (const r of this.sessions.values()) {
      if (!r.ready) continue;
      if (r.seat < 0) spectators++;
      const key = r.handle?.toLowerCase() || r.owner || r;
      if (!unique.has(key) || r.seat >= 0) unique.set(key, this.presence(r));
    }
    // (🧍 a body standing idle is its person's place in the room, as a seated one is)
    for (const [key, { seat, about }] of this.parked) unique.set(key, { ...about, seat, role: 'player', idle: true });
    const message = {
      type: 'presence',
      members: [...unique.values()],
      spectators,
    };
    for (const r of this.sessions.values()) {
      if (!r.welcomed) continue;
      const allowed = microphoneAllowed(r);
      if (allowed) r.micGrant ??= randomUUID();
      else delete r.micGrant;
      this.send(r.ws, { ...message, self: r.ready ? { ...this.presence(r), ...(r.trial && {trial:true}), signedIn: !!r.signedIn, ...(allowed && {micGrant:r.micGrant}),
        drone: !!r.drone, canTakeBody: r.seat < 0 && (!!r.drone || !!this.counterpart(r.handle, r, true)) } : null });
    }
  }
  // 🧵 Someone already known comes in from another room on the socket they
  // have: the same record, a new seat.
  adopt(record) {
    record.room = this;
    delete record.screenFocus;
    record.seat = -1;
    this.sessions.set(record.ws, record);
    this.clients.set(record.ws, -1);
    this.assign(record.handle);
    return record;
  }
  remove(ws, transferring = false) {
    const r = this.sessions.get(ws);
    if (!r) return;
    if (!transferring) this.connections.delete(r);
    this.clients.delete(ws);
    this.sessions.delete(ws);
    if (r.seat >= 0) this.match.leave(r.seat);
    this.assign(transferring ? null : r.handle);
  }
}
