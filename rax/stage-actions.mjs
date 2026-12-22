// Slab reads /people every three seconds. A pickup and a throw can both
// finish between readings. Capture only public facts, while the seat and
// item still belong to the player who acted.
const lifetime = 12_000;
const limit = 48;

function who(room, seat) {
  if (!Number.isInteger(seat) || !room.match.seats[seat]) return null;
  const handle = room.members[seat]?.handle;
  return handle ? '@' + handle.toLowerCase() : 'guest ' + (seat + 1);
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

  record(room, type, e, now) {
    let seat, detail, other;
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
        if (e.attacker !== seat) other = who(room, e.attacker);
        if (e.drowned) detail = 'water';
        else if (e.landing || e.cloudFall) detail = 'fall';
        break;
      case 'bossdown':
        seat = e.attacker;
        detail = room.match.flower ? 'flower' : 'boss';
        break;
      case 'bop':
        seat = e.attacker;
        other = who(room, e.seat);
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
    now ??= Date.now();
    this.#prune(now);
    // A fresh stroke or another bounce in a chain is the same activity.
    if ((type === 'paint' || type === 'bop') && this.#recent.some(row =>
      row.type === type && row.who === actor && row.detail === detail && row.other === other)) return;
    this.#id = Math.max(now, this.#id + 1);
    this.#recent.push({id:this.#id, who:actor, type, ...(detail && {detail}), ...(other && {other})});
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
