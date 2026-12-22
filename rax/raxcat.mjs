// 🐈 Raxcat, the first wanderer of the bowl (2026-12-22, @jeffrey: "lets make a
// raxcat that is always around the bowl lounging … other players can pet her
// but she is rambunktious and has her own state of mind").
// The room runs her mind, one step a tick, and sends where she is and what she
// is doing. Nobody steers her. She lounges on the rail, prowls the walkway,
// visits whoever stands still, gets the zoomies when she is rested, and keeps
// off the deck while water is on it. A hand is welcome until she has had
// enough of hands.
import { WALK } from './bowl-walk.mjs';
import { deckWaterLevel } from './bowl-ship.mjs';

const TAU = Math.PI * 2, dt = 1 / 60;
const clamp = (n, a, b) => Math.max(a, Math.min(b, n));
// The shortest turn from angle `a` to angle `b`.
const turn = (a, b) => ((b - a + Math.PI) % TAU + TAU) % TAU - Math.PI;

// What she is doing. A hop is the leap between the floor and the rail.
export const MOOD = Object.freeze({ loaf: 0, sit: 1, prowl: 2, zoom: 3, purr: 4, swat: 5, hop: 6 });
// How she is drawn (view.mjs): lying, sitting or on her feet.
export const POSE = Object.freeze({ loaf: 0, sit: 1, stand: 2 });

export const CAT = Object.freeze({
  walk: 1.15, run: 6.4, // metres a second
  reach: 1.9, tall: 2.3, // how near a hand must be, across and up
  lane: WALK.inner + 1.05, // where she walks: between the lip and the rail
  rail: WALK.railAt, top: WALK.rail, // where she lies: on top of the rail
  hop: .42, // seconds a leap takes
  purr: 2.6, swat: .45, // seconds each lasts
  rest: 45, // seconds of lounging that fill her up
  spend: 7, // seconds of zoomies that empty her
  calm: 14, // seconds for her patience to come back
  pet: .24, // how much patience one stroke costs
  bolt: 2.2, // seconds she runs straight away from a fright before she weaves again
  nerves: 1.2, // seconds before the same din can frighten her again
  meow: 13, // about how many seconds between her calls to someone she sits by
  call: 3.4, // … and how near they must be
});
// Places on the rail she likes, as angles round the bowl, clear of the bells
// and the voice panel that hang there.
export const PERCHES = Object.freeze([.9, 2.1, 3.75, 4.5, 5.2, 5.9]);

const ground = (cat) => cat.h < .5;
// Where she is in the world, from her place round the ring.
export function catAt(cat) {
  return { x: Math.sin(cat.a) * cat.r, y: WALK.y + cat.h * CAT.top + (cat.arc || 0), z: Math.cos(cat.a) * cat.r };
}

export class Raxcat {
  constructor(random = Math.random) {
    this.random = random;
    const a = PERCHES[Math.floor(random() * PERCHES.length) % PERCHES.length];
    // She begins as she is mostly found: asleep on the rail.
    Object.assign(this, { a, r: CAT.rail, h: 1, arc: 0, yaw: a + Math.PI / 2, mood: MOOD.loaf, pose: POSE.loaf,
      until: 0, energy: .35 + .4 * random(), patience: 1, dir: 1, goal: null, friend: -1, speed: 0 });
    this.until = this.#seconds(8, 30);
  }
  #seconds(low, high) { return Math.round((low + (high - low) * this.random()) * 60); }
  #set(mood, pose, ticks) { this.mood = mood; this.pose = pose; this.until = ticks; this.speed = 0; }

  // A leap to the rail or down from it, and what she does when she lands.
  #leap(up, then) {
    this.jump = { from: this.h, to: up ? 1 : 0, r: this.r, out: up ? CAT.rail : CAT.lane, age: 0, then };
    this.mood = MOOD.hop; this.pose = POSE.stand;
  }
  #loaf() { this.#set(MOOD.loaf, POSE.loaf, this.#seconds(18, 55)); if (!ground(this)) this.yaw = this.a + this.dir * Math.PI / 2; }
  #sit(low = 4, high = 11) { this.#set(MOOD.sit, POSE.sit, this.#seconds(low, high)); }
  #zoom(dir = this.random() < .5 ? -1 : 1) {
    this.dir = dir;
    this.#set(MOOD.zoom, POSE.stand, this.#seconds(3, 6.5));
  }
  // What she has just said, once: the room sends it on (match.mjs). 'meow', 'mew', 'trill', 'yowl'.
  voice() { const said = this.said; this.said = null; return said || null; }

  // 🙀 A fright at `at` (x, y, z), of a kind in FRIGHT. Near enough, she yowls and is gone: down off the rail if
  // she was on it, and round the walkway away from it. Returns 'yowl' then, and nothing when it is too far off
  // or she is already in the air.
  scare(at, kind) {
    const reach = FRIGHT[kind], here = catAt(this);
    if (!reach || !at || this.mood === MOOD.hop || this.nerves > 0) return null;
    if (Math.hypot(at.x - here.x, (at.y ?? here.y) - here.y, at.z - here.z) > reach) return null;
    this.nerves = Math.round(CAT.nerves * 60);
    this.energy = Math.max(this.energy, .55);
    this.patience = Math.max(0, this.patience - .3);
    this.friend = -1;
    // (Away is whichever way round takes her from it. Dead ahead or behind, either will do.)
    const away = -Math.sign(turn(this.a, Math.atan2(at.x, at.z))) || (this.random() < .5 ? -1 : 1);
    const run = () => { this.#zoom(away); this.bolt = Math.round(CAT.bolt * 60); };
    if (ground(this)) run();
    else this.#leap(false, run);
    return 'yowl';
  }
  // Somewhere to walk to: a perch, or someone who is standing still up here.
  #prowl(seats) {
    const still = (seats || []).map(s => s?.player).filter(p => p?.alive && Math.hypot(p.x, p.z) > WALK.inner &&
      Math.hypot(p.x, p.z) < WALK.railAt && Math.abs(p.y - WALK.y) < 2.6 && Math.hypot(p.vx || 0, p.vz || 0) < .4);
    if (still.length && this.random() < .4) {
      const p = still[Math.floor(this.random() * still.length) % still.length];
      this.goal = { a: Math.atan2(p.x, p.z) + (this.random() < .5 ? -1 : 1) * .07, perch: false, seat: p.seat };
    } else {
      const far = PERCHES.filter(a => Math.abs(turn(this.a, a)) > .5);
      this.goal = { a: far[Math.floor(this.random() * far.length) % far.length], perch: true };
    }
    this.dir = Math.sign(turn(this.a, this.goal.a)) || 1;
    this.#set(MOOD.prowl, POSE.stand, this.#seconds(40, 60));
  }

  // A hand on her. 'purr' when she lets it, 'swat' when she does not, and
  // nothing at all when she is out of reach or too quick to touch.
  pet(p) {
    const at = catAt(this);
    if (!p?.alive || Math.hypot(p.x - at.x, p.z - at.z) > CAT.reach || Math.abs(p.y - at.y) > CAT.tall) return null;
    if (this.mood === MOOD.zoom || this.mood === MOOD.swat || this.mood === MOOD.hop) return null;
    // She has had enough, or she is too wound up to be held.
    if (this.patience < CAT.pet || (this.energy > .82 && this.random() < .5)) {
      this.patience = 0;
      this.energy = Math.max(this.energy, .6);
      this.yaw = Math.atan2(p.x - at.x, p.z - at.z);
      this.mood = MOOD.swat; this.until = Math.round(CAT.swat * 60); this.speed = 0;
      this.friend = -1;
      return 'swat';
    }
    this.patience -= CAT.pet;
    if (this.mood !== MOOD.purr) this.before = { mood: this.mood === MOOD.prowl ? MOOD.sit : this.mood, pose: this.mood === MOOD.prowl ? POSE.sit : this.pose, until: Math.max(this.until, 180) };
    if (this.pose === POSE.stand) this.pose = POSE.sit;
    this.mood = MOOD.purr; this.until = Math.round(CAT.purr * 60); this.speed = 0;
    this.friend = p.seat;
    return 'purr';
  }

  step(seats, course) {
    const wet = !!course?.wash && deckWaterLevel(course, Math.sin(this.a) * CAT.lane, Math.cos(this.a) * CAT.lane) > WALK.y + .04;
    this.patience = Math.min(1, this.patience + dt / CAT.calm);
    if (this.nerves > 0) this.nerves--;
    if (this.mood === MOOD.zoom) this.energy = Math.max(0, this.energy - dt / CAT.spend);
    else if (this.mood !== MOOD.prowl) this.energy = Math.min(1, this.energy + dt / CAT.rest);
    this.until--;

    if (this.mood === MOOD.hop) {
      const j = this.jump, t = Math.min(1, (j.age += dt) / CAT.hop), k = t * t * (3 - 2 * t);
      this.h = j.from + (j.to - j.from) * k;
      this.r = j.r + (j.out - j.r) * k;
      this.arc = .38 * Math.sin(Math.PI * t);
      this.yaw = this.a + (j.to ? 0 : Math.PI); // out to the rail, or in to the deck
      this.speed = Math.abs(j.out - j.r) / CAT.hop;
      if (t >= 1) { this.arc = 0; this.jump = null; j.then(); }
      return;
    }
    // 🌊 Water on the deck: up on to the rail from wherever she is, and she stays there.
    if (wet && ground(this)) return this.#leap(true, () => this.#sit(3, 6));

    if (this.mood === MOOD.purr) {
      if (this.until <= 0) { const b = this.before || { mood: MOOD.loaf, pose: POSE.loaf, until: 600 }; this.#set(b.mood, b.pose, b.until); }
      return;
    }
    if (this.mood === MOOD.swat) {
      // Then she is gone: down off the rail if she was on it, and away.
      if (this.until > 0) return;
      if (wet) this.#sit(2, 4); // (nowhere to run: she sits with her back up)
      else if (ground(this)) this.#zoom();
      else this.#leap(false, () => this.#zoom());
      return;
    }
    if (this.mood === MOOD.zoom) {
      // 💨 Round the walkway flat out, weaving, and now and then the other way.
      if (this.bolt > 0) this.bolt--; // (straight away from what frightened her)
      else if (this.random() < dt * .45) this.dir = -this.dir;
      this.weave = (this.weave || 0) + dt * 5;
      this.r = clamp(this.r + (CAT.lane + .55 * Math.sin(this.weave) - this.r) * .12, WALK.inner + .4, CAT.rail - .5);
      this.a = (this.a + this.dir * CAT.run * dt / this.r + TAU) % TAU;
      this.yaw = this.a + this.dir * Math.PI / 2;
      this.speed = CAT.run;
      if (this.until <= 0 || this.energy <= .02) this.#sit(3, 7);
      return;
    }
    if (this.mood === MOOD.prowl) {
      const left = turn(this.a, this.goal.a);
      if (Math.abs(left) < CAT.walk * dt / this.r || this.until <= 0) {
        this.a = (this.a + left + TAU) % TAU;
        if (this.goal.perch) { this.said = 'trill'; return this.#leap(true, () => this.#loaf()); }
        // Beside someone: she sits and looks at them.
        const p = seats?.[this.goal.seat]?.player, at = catAt(this);
        if (p) { this.yaw = Math.atan2(p.x - at.x, p.z - at.z); this.said = 'meow'; }
        return this.#sit(6, 14);
      }
      this.dir = Math.sign(left);
      this.r += (CAT.lane - this.r) * .08;
      this.a = (this.a + this.dir * CAT.walk * dt / this.r + TAU) % TAU;
      this.yaw = this.a + this.dir * Math.PI / 2;
      this.speed = CAT.walk;
      return;
    }
    if (this.mood === MOOD.sit) {
      // She watches whoever is nearest, when someone is near.
      const at = catAt(this);
      let near = null, best = 7;
      for (const s of seats || []) {
        const p = s?.player, d = p?.alive ? Math.hypot(p.x - at.x, p.z - at.z) : Infinity;
        if (d < best) { best = d; near = p; }
      }
      if (near) this.yaw += turn(this.yaw, Math.atan2(near.x - at.x, near.z - at.z)) * .06;
      // 😺 And calls to them now and then, if they are close.
      if (near && best < CAT.call && this.random() < dt / CAT.meow) this.said = this.random() < .35 ? 'mew' : 'meow';
    }
    if (this.until > 0) return;
    // ⏰ Done lounging or sitting: what next is up to her.
    if (wet) return this.mood === MOOD.sit ? this.#loaf() : this.#sit();
    const rested = this.energy > .7 && this.random() < .65;
    const next = rested ? () => this.#zoom() : this.random() < .3 && this.mood === MOOD.loaf ? () => this.#sit() : () => this.#prowl(seats);
    if (ground(this)) next();
    else if (!rested && this.random() < .35) this.mood === MOOD.loaf ? this.#sit() : this.#loaf(); // (she stays up there)
    else this.#leap(false, next);
  }

  // Quantized metres and radians. Never accept this row from a client.
  snapshot() {
    const { x, y, z } = catAt(this);
    return [Math.round(x * 100), Math.round(y * 100), Math.round(z * 100), Math.round(((this.yaw % TAU) + TAU) % TAU * 1000),
      this.mood, this.pose, Math.round(this.speed * 100), Math.round((1 - Math.max(0, Math.min(1, this.patience))) * 100)];
  }
}
export function unpackCat(a) {
  return { x: a[0] / 100, y: a[1] / 100, z: a[2] / 100, yaw: a[3] / 1000, mood: a[4], pose: a[5], speed: a[6] / 100, temper: (a[7] || 0) / 100 };
}

// 🙀 What frightens her, and from how many metres (the room's events of those names, and the spray and the hose).
export const FRIGHT = Object.freeze({ spray: 2.4, wash: 3, blast: 10, nade: 7, shot: 5.5, launch: 6, ricochet: 3.5, bounce: 2.6, kick: 1.7, punch: 1.7 });

// Whether a hand at `p` could reach her, for the prompt on the page. The room decides again.
export function nearCat(cat, p) {
  return !!cat && !!p?.alive && cat.mood !== MOOD.zoom && cat.mood !== MOOD.swat && cat.mood !== MOOD.hop &&
    Math.hypot(p.x - cat.x, p.z - cat.z) <= CAT.reach && Math.abs(p.y - cat.y) <= CAT.tall;
}
