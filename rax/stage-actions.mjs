// Slab reads /people every three seconds. A pickup and a throw can both
// finish between readings. Capture only public facts, while the seat and
// item still belong to the player who acted.
import { isGuestName } from './guest-name.mjs';

const lifetime = 12_000;
const limit = 48;

// A guest keeps one public number as the same connection changes rooms.
// The old seat may already have another guest in it on the next poll.
const guestNumbers = new WeakMap();
function guestNumber(room, seat) {
  const guest = room.sessions && [...room.sessions.values()].find(m => m.seat === seat);
  if (!guest) return seat + 1;
  if (!guestNumbers.has(guest)) {
    const used = new Set([...room.connections].map(m => guestNumbers.get(m)));
    let number = seat + 1;
    if (used.has(number)) {
      number = 1;
      while (used.has(number)) number++;
    }
    guestNumbers.set(guest, number);
  }
  return guestNumbers.get(guest);
}

function who(room, seat) {
  if (!Number.isInteger(seat) || !room.match.seats[seat]) return;
  const handle = room.members[seat]?.handle;
  return handle ? '@' + handle.toLowerCase() : 'guest ' + guestNumber(room, seat);
}

// Keep the old numbered key for readers that predate guest names. Only
// the guest's public, server-issued name can accompany that key.
function guest(room, seat) {
  const m = room.members[seat];
  if (!m?.handle && isGuestName(m?.name)) return m.name;
}

function object(it) {
  if (it?.kind === 'shoot')
    return it.rocket ? 'rocket-launcher' : it.rail ? 'railgun' : it.scatter ? 'shotgun' : it.auto ? 'smg' : 'pistol';
  if (it?.noodle) return 'noodle';
  if (it?.kind === 'throw' && ['smoke', 'flash', 'bang'].includes(it.effect)) return it.effect;
  if (it?.loot === 'obby') return 'butterfly-wings';
  return ['torch', 'wings', 'phones', 'wrist', 'spraypaint', 'chalk'].includes(it?.kind) ? it.kind : 'object';
}

export class StageActions {
  #recent = [];
  #id = 0;

  // The map omits rooms with their own coordinate systems. Only include
  // public destinations, never custom room names, account IDs or poses.
  players(rooms, publicRooms) {
    const players = [];
    for (const key of publicRooms) {
      const room = rooms.get(key);
      if (!room || room.match.competitive) continue;
      room.members.forEach((member, seat) => {
        const body = room.match.seats[seat]?.player;
        if (!member || !body) return;
        const name = guest(room, seat);
        players.push({who:who(room, seat), ...(name && {name}), room:key, seat, ...(body.alive === false && {down:true})});
      });
    }
    return players;
  }

  record(room, type, e, now) {
    if (room.match.competitive) return;
    let seat, detail, otherSeat;
    switch (type) {
      case 'start': case 'join': case 'ride': case 'paint':
        seat = e.seat;
        detail = e.detail;
        break;
      case 'pickup': case 'drop': case 'throw':
        seat = e.seat;
        detail = e.bell != null ? 'bell' : object(room.match.items.get(e.item));
        break;
      case 'frag':
        type = 'death';
        seat = e.seat;
        if (e.attacker !== seat) otherSeat = e.attacker;
        if (e.drowned) detail = 'water';
        else if (e.landing || e.cloudFall) detail = 'fall';
        break;
      case 'bossdown':
        seat = e.attacker;
        detail = room.match.flower ? 'flower' : 'boss';
        break;
      case 'bop':
        seat = e.attacker;
        otherSeat = e.seat;
        if (e.drone != null) detail = 'drone';
        break;
      case 'jungle-door':
        seat = e.seat;
        detail = e.out ? 'return' : 'open';
        break;
      case 'goal': case 'summit': seat = e.seat; break;
      default: return;
    }
    const actor = who(room, seat);
    if (!actor) return;
    const name = guest(room, seat), other = who(room, otherSeat);
    const otherName = other && guest(room, otherSeat);
    now ??= Date.now();
    this.#prune(now);
    // A fresh stroke or another bounce in a chain is the same activity.
    if ((type === 'paint' || type === 'bop') && this.#recent.some(row =>
      row.type === type && row.who === actor && row.name === name &&
      row.detail === detail && row.other === other && row.otherName === otherName)) return;
    this.#id = Math.max(now, this.#id + 1);
    this.#recent.push({id:this.#id, who:actor, ...(name && {name}), type,
      ...(detail && {detail}), ...(other && {other}), ...(otherName && {otherName})});
    if (this.#recent.length > limit) this.#recent.shift();
  }

  #prune(now) {
    while (this.#recent.length && this.#recent[0].id < now - lifetime) this.#recent.shift();
  }

  read(room, now = Date.now()) {
    this.#prune(now);
    // Dead players are absent from the map's list of standing bodies.
    const down = [];
    room?.match.seats.forEach((s, i) => {
      if (s?.player?.alive === false) down.push(who(room, i));
    });
    return {recent:this.#recent.slice(), down, scheme:room?.match.bowlScheme ?? null};
  }
}
