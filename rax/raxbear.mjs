// 🐻 Raxbear, the wanderer of the bowl and of the ice. She was Raxcat
// (2026-12-22, @jeffrey: "lets make a raxcat that is always around the bowl
// lounging … other players can pet her but she is rambunktious and has her own
// state of mind"), and is a grizzly now (2026-12-29, @jeffrey: "lets replace
// the cat with a grizzly bear … raxbear"): the same mind in a body of a third
// of a ton (raxbear-body.mjs), so the names here are still a cat's.
// The room runs her mind, one step a tick, and sends where she is and what she
// is doing. Nobody steers her. She lounges by the rail, prowls the walkway,
// visits whoever stands still, gets the zoomies when she is rested, and keeps
// off the deck while water is on it. A hand is welcome until she has had
// enough of hands.
import { WALK } from './bowl-walk.mjs';
import { deckWaterLevel } from './bowl-ship.mjs';
import { bowlHeight } from './skate-bowl.mjs';

const TAU = Math.PI * 2, dt = 1 / 60;
const clamp = (n, a, b) => Math.max(a, Math.min(b, n));
// The shortest turn from angle `a` to angle `b`.
const turn = (a, b) => ((b - a + Math.PI) % TAU + TAU) % TAU - Math.PI;

// What she is doing. A hop is the leap between the floor and the rail.
export const MOOD = Object.freeze({ loaf: 0, sit: 1, prowl: 2, zoom: 3, purr: 4, swat: 5, hop: 6, play: 7, tumble: 8 });
// How she is drawn (view.mjs): lying, sitting, on her feet, or thrown about with nothing held.
export const POSE = Object.freeze({ loaf: 0, sit: 1, stand: 2, limp: 3 });

export const CAT = Object.freeze({
  walk: 1.3, run: 9, // metres a second: an amble, and a grizzly flat out
  reach: 2.6, tall: 2.6, // how near a hand must be, across and up
  lane: WALK.inner + 1.05, // where she walks: between the lip and the rail
  rail: WALK.railAt - .55, top: 0, // where she lies: on the deck, along the inside of the rail (a cat lay on top of it)
  hop: .5, // seconds she takes to get over to it and down
  purr: 3, swat: .6, // seconds each lasts
  rest: 45, // seconds of lounging that fill her up
  spend: 7, // seconds of zoomies that empty her
  calm: 14, // seconds for her patience to come back
  pet: .24, // how much patience one stroke costs
  bolt: 2.2, // seconds she runs straight away from a fright before she weaves again
  nerves: 1.2, // seconds before the same din can frighten her again
  meow: 13, // about how many seconds between her calls to someone she sits by
  call: 5, // … and how near they must be
  romp: 5.5, pounce: .6, spring: .5, // ❄️ in the snow: her run, how long a pounce lasts and how high it goes
  range: 13, // 🧊 on the empty ice: how far from the middle she goes
  near: 3, far: 9.6, // … and how close to the middle and to the bank she plays
  body: .75, middle: .75, // how big she is to a snowball or a round, and how far up her middle is
  // 🤸 Thrown (2026-12-24, @jeffrey: "more extreme ragdoll cats"): how fast a snowball sends her along and up, how much more a blast does,
  // what pulls her down, what a bounce gives back, and how many seconds she lies there after.
  fling: 6.6, loft: 6.4, blast: 1.45, fall: 13, bounce: .52, daze: .95,
});
// Places on the rail she likes, as angles round the bowl, clear of the bells
// and the voice panel that hang there.
export const PERCHES = Object.freeze([.9, 2.1, 3.75, 4.5, 5.2, 5.9]);

const ground = (cat) => cat.h < .5;
const inBowl = (cat) => ground(cat) && (cat.ice || cat.r < WALK.inner);
// Where she is in the world, from her place round the ring.
export function catAt(cat) {
  return { x: Math.sin(cat.a) * cat.r, y: (cat.ice ? 0 : cat.r < WALK.inner ? bowlHeight(cat.r, 0, WALK.inner) : WALK.y) + cat.h * CAT.top + (cat.arc || 0), z: Math.cos(cat.a) * cat.r };
}

export class Raxbear {
  constructor(random = Math.random) {
    this.random = random;
    const a = PERCHES[Math.floor(random() * PERCHES.length) % PERCHES.length];
    // She begins as she is mostly found: asleep on the rail.
    Object.assign(this, { a, r: CAT.rail, h: 1, arc: 0, yaw: a + Math.PI / 2, mood: MOOD.loaf, pose: POSE.loaf,
      until: 0, energy: .35 + .4 * random(), patience: 1, dir: 1, goal: null, friend: -1, speed: 0 });
    this.until = this.#seconds(8, 30);
  }
  #seconds(low, high) { return Math.round((low + (high - low) * this.random()) * 60); }
  #set(mood, pose, ticks) { this.mood = mood; this.pose = pose; this.until = ticks; this.speed = 0; this.pounce = null; this.arc = 0; }

  // A leap to the rail or down from it, and what she does when she lands.
  #leap(up, then) {
    this.jump = { from: this.h, to: up ? 1 : 0, r: this.r, out: up ? CAT.rail : CAT.lane, age: 0, then };
    this.mood = MOOD.hop; this.pose = POSE.stand;
  }
  #loaf() { this.#set(MOOD.loaf, POSE.loaf, this.snowy ? this.#seconds(7, 16) : this.#seconds(18, 55)); if (!ground(this)) this.yaw = this.a + this.dir * Math.PI / 2; }
  #sit(low = 4, high = 11) { this.#set(MOOD.sit, POSE.sit, this.#seconds(low, high)); }
  // 🧊 The bowl is put away, or back: she is set down on what ground there is.
  #settle(ice) {
    this.ice = ice; this.jump = this.goal = this.fly = this.next = this.pounce = null;
    this.romp = 0; this.h = 0; this.r = ice ? 6 : CAT.lane;
    this.#sit(2, 5);
  }
  // On the ice she walks straight to a place, or to someone who stands still.
  #stroll(seats) {
    const still = (seats || []).map(s => s?.player).filter(p => p?.alive && p.y < 2.6 && Math.hypot(p.x, p.z) < CAT.range && Math.hypot(p.vx || 0, p.vz || 0) < .4);
    const p = still.length && this.random() < .6 ? still[Math.floor(this.random() * still.length) % still.length] : null;
    const a = this.random() * TAU, r = CAT.near + 1 + (CAT.range - CAT.near - 1) * Math.sqrt(this.random());
    this.#set(MOOD.prowl, POSE.stand, this.#seconds(14, 20));
    this.goal = p ? { x: p.x, z: p.z, seat: p.seat } : { x: Math.sin(a) * r, z: Math.cos(a) * r };
  }
  #pace(seats) {
    const here = catAt(this), g = this.goal, left = Math.hypot(g.x - here.x, g.z - here.z), p = seats?.[g.seat]?.player;
    if (left < (p ? .8 : .3) || this.until <= 0) {
      if (p) { this.yaw = Math.atan2(p.x - here.x, p.z - here.z); this.said = 'meow'; return this.#sit(6, 14); }
      return this.random() < .5 ? this.#loaf() : this.#sit();
    }
    this.speed = CAT.walk;
    this.yaw += clamp(turn(this.yaw, Math.atan2(g.x - here.x, g.z - here.z)), -.06, .06);
    this.#go();
  }
  // A step along her nose, kept off the mast and inside her range.
  #go() {
    const here = catAt(this), x = here.x + Math.sin(this.yaw) * this.speed * dt, z = here.z + Math.cos(this.yaw) * this.speed * dt;
    this.a = (Math.atan2(x, z) + TAU) % TAU;
    this.r = clamp(Math.hypot(x, z), 1, CAT.range);
  }
  #zoom(dir = this.random() < .5 ? -1 : 1) {
    this.dir = dir;
    this.#set(MOOD.zoom, POSE.stand, this.#seconds(3, 6.5));
  }
  // ❄️ Down in the snow (2026-12-24, @jeffrey: "make the raxcat play in the snow and be hittable by snowballs and
  // meow"): she runs at a place, springs, and comes down on it with both paws, sits a moment and picks another.
  // A snowball that lands near is the best place there is.
  #romp() { this.romp = this.#seconds(25, 50); this.#chase(); }
  #chase(at) {
    const a = this.random() * TAU, r = CAT.near + .8 + (CAT.far - CAT.near - 1) * Math.sqrt(this.random());
    this.#set(MOOD.play, POSE.stand, 240);
    this.goal = at ? { x: at.x, z: at.z } : { x: Math.sin(a) * r, z: Math.cos(a) * r };
  }
  #home() { this.#set(MOOD.play, POSE.stand, 600); this.goal = { home: true, x: Math.sin(this.a) * CAT.lane, z: Math.cos(this.a) * CAT.lane }; }
  // Across the court from a place she would rather not be.
  #flee(at) { const a = Math.atan2(at.x, at.z) + Math.PI + .8 * (this.random() - .5); this.#chase({ x: Math.sin(a) * 7.5, z: Math.cos(a) * 7.5 }); }
  #spring() { this.pounce = { age: 0 }; }
  #play() {
    const g = this.goal, x = Math.sin(this.a) * this.r, z = Math.cos(this.a) * this.r, off = turn(this.yaw, Math.atan2(g.x - x, g.z - z)), left = Math.hypot(g.x - x, g.z - z);
    if (!this.pounce) {
      this.yaw += clamp(off, -.13, .13);
      if (!g.home && ((left < 1.4 && Math.abs(off) < .5) || this.until <= 0)) this.#spring();
    }
    this.speed = !this.ice && this.r > CAT.far + 1 ? CAT.romp * .55 : CAT.romp; // (slower on the bank)
    const nx = x + Math.sin(this.yaw) * this.speed * dt, nz = z + Math.cos(this.yaw) * this.speed * dt, r = Math.hypot(nx, nz);
    this.a = (Math.atan2(nx, nz) + TAU) % TAU;
    this.r = this.ice ? clamp(r, CAT.near, CAT.range) : Math.max(CAT.near, g.home || this.r > CAT.far + .1 ? r : Math.min(CAT.far, r));
    if (g.home && this.r >= CAT.lane) { this.r = CAT.lane; this.said = 'trill'; return this.#leap(true, () => this.#loaf()); }
    if (!this.pounce) return;
    const t = Math.min(1, (this.pounce.age += dt) / CAT.pounce);
    this.arc = CAT.spring * Math.sin(Math.PI * t);
    if (t < 1) return;
    if (this.random() < .5) { this.#sit(1.2, 3.6); if (this.random() < .4) this.said = 'mew'; }
    else this.#chase();
  }
  // A snowball has come down somewhere: near enough, she is after it.
  notice(at) {
    if (!this.snowy || !inBowl(this) || this.pounce || this.goal?.home || (this.mood !== MOOD.play && this.mood !== MOOD.sit)) return;
    const here = catAt(this), r = Math.hypot(at.x, at.z);
    if (r > CAT.near && r < CAT.far && at.y < 1.2 && Math.hypot(at.x - here.x, at.z - here.z) < 7 && this.random() < .7) this.#chase(at);
  }
  // 🤸 Off her feet: thrown along (x, z) and up, whatever she was doing, and `then` once she has picked herself up. Thrown again in the air she goes
  // higher, so she can be kept up. She is a loose thing till she stops: she bounces, slides, and comes down off the bank.
  #fling(x, z, power, then) {
    const here = catAt(this), long = Math.hypot(x, z) || 1, old = this.mood === MOOD.tumble ? this.fly : null;
    this.#set(MOOD.tumble, POSE.limp, 0);
    this.h = 0; this.jump = this.goal = this.next = null;
    this.fly = { x: here.x, y: here.y + .05, z: here.z, vx: x / long * CAT.fling * power, vy: CAT.loft * power + Math.max(0, old?.vy || 0) * .35, vz: z / long * CAT.fling * power, rest: 0, age: 0 };
    this.yaw = Math.atan2(x, z);
    this.then = then;
    this.#fly();
  }
  #fly() {
    const f = this.fly, floor = (r) => this.ice ? 0 : r < WALK.inner ? bowlHeight(r, 0, WALK.inner) : WALK.y;
    f.vy -= CAT.fall * dt; f.age += dt;
    f.x += f.vx * dt; f.y += f.vy * dt; f.z += f.vz * dt;
    let r = Math.hypot(f.x, f.z) || .001;
    const ux = f.x / r, uz = f.z / r, out = f.vx * ux + f.vz * uz;
    // The mast in the middle and the rail round the edge turn her back.
    const edge = Math.max(CAT.near, Math.min(this.ice ? CAT.range : CAT.rail - .35, r));
    if (edge !== r) { r = edge; f.x = ux * r; f.z = uz * r; if (out * (r > 9 ? 1 : -1) > 0) { f.vx -= 1.5 * out * ux; f.vz -= 1.5 * out * uz; } }
    const low = floor(r);
    let down = false;
    if (f.y <= low) {
      down = true; f.y = low;
      if (f.vy < -1.6) { f.vy *= -CAT.bounce; f.vx *= .74; f.vz *= .74; }
      else {
        f.vy = 0; f.vx *= .93; f.vz *= .93;
        const slope = !this.ice && r > CAT.far + .9 && r < WALK.inner + .45 ? 9 : 0; // (nobody lies on the bank: it slides them in)
        f.vx -= ux * slope * dt * 2; f.vz -= uz * slope * dt * 2;
        f.rest = slope ? 0 : f.rest + (Math.hypot(f.vx, f.vz) < .5 ? dt : 0);
      }
    }
    this.r = r; this.a = (Math.atan2(f.x, f.z) + TAU) % TAU; this.arc = f.y - low;
    this.speed = down && !f.vy && f.rest ? 0 : Math.min(20, Math.hypot(f.vx, f.vy, f.vz));
    if (f.rest < CAT.daze && f.age < 8) return;
    // Up again, with something to say about it.
    const then = this.then; this.fly = this.then = null;
    this.#sit(.7, 1.1); this.said = 'mew'; this.next = then;
  }
  // How far along a ray she is, or Infinity.
  ray(from, dir, max) {
    const c = catAt(this), x = c.x - from.x, y = c.y + CAT.middle - from.y, z = c.z - from.z, along = x * dir.x + y * dir.y + z * dir.z;
    const off = CAT.body ** 2 - (x * x + y * y + z * z - along * along), t = along - Math.sqrt(Math.max(0, off));
    return off >= 0 && t <= max && along > 0 ? Math.max(0, t) : Infinity;
  }
  // Back after a round (match.mjs shootCat): somewhere else, and she says so.
  landed(random = this.random) {
    const a = random() * TAU, r = CAT.near + 1 + (CAT.range - CAT.near - 1) * random();
    if (this.ice) { this.a = a; this.r = r; this.yaw = a + Math.PI; }
    this.said = 'meow';
  }
  // A snowball has hit her, thrown along `dir`. She is knocked off her feet, and is in the game when she is up again. Too many, and she yowls and is off.
  struck(dir) {
    this.patience = Math.max(0, this.patience - .3);
    this.energy = Math.max(this.energy, .55);
    this.friend = -1;
    const here = catAt(this), done = this.patience < .15, from = { x: here.x - dir.x * 4, z: here.z - dir.z * 4 };
    const air = this.mood === MOOD.tumble && this.arc > .15, high = !this.ice && here.y > WALK.y - .2;
    // (Off the rail and the walkway she always goes in, over the edge and down.)
    this.#fling(high ? -here.x : dir.x, high ? -here.z : dir.z, air ? 1.12 : 1, () => inBowl(this) ? (done ? this.#flee(from) : this.#romp()) : this.#zoom());
    return done ? 'yowl' : air ? 'wail' : 'mrow';
  }

  // What she has just said, once: the room sends it on (match.mjs). 'meow', 'mew', 'trill', 'yowl', and 'mrow' and 'wail' as she is thrown (bear-voice.mjs).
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
    // 💥 A blast close by does not frighten her: it takes her with it.
    if (BLASTS.has(kind) && Math.hypot(at.x - here.x, at.z - here.z) < reach / 2) {
      const high = !this.ice && here.y > WALK.y - .2;
      this.#fling(high ? -here.x : here.x - at.x, high ? -here.z : here.z - at.z, CAT.blast, () => inBowl(this) ? this.#flee(at) : run());
      return 'wail';
    }
    if (this.mood === MOOD.tumble) return null;
    if (inBowl(this)) this.#flee(at);
    else if (ground(this)) run();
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
    if (this.mood === MOOD.zoom || this.mood === MOOD.swat || this.mood === MOOD.hop || this.mood === MOOD.tumble) return null;
    // She has had enough, or she is too wound up to be held.
    if (this.patience < CAT.pet || (this.energy > .82 && this.random() < .5)) {
      this.patience = 0;
      this.energy = Math.max(this.energy, .6);
      this.yaw = Math.atan2(p.x - at.x, p.z - at.z);
      this.mood = MOOD.swat; this.until = Math.round(CAT.swat * 60); this.speed = 0;
      this.friend = -1; this.pounce = null; this.arc = 0;
      return 'swat';
    }
    this.patience -= CAT.pet;
    this.pounce = null; this.arc = 0;
    if (this.mood !== MOOD.purr) this.before = { mood: this.mood === MOOD.prowl || this.mood === MOOD.play ? MOOD.sit : this.mood, pose: this.mood === MOOD.prowl || this.mood === MOOD.play ? POSE.sit : this.pose, until: Math.max(this.until, 180) };
    if (this.pose === POSE.stand) this.pose = POSE.sit;
    this.mood = MOOD.purr; this.until = Math.round(CAT.purr * 60); this.speed = 0;
    this.friend = p.seat;
    return 'purr';
  }

  // `snow`: the bowl is lying in it (the holiday bowl).
  // `ice`: there is no bowl, and she is on the flat (world.mjs ICE_BOWL).
  step(seats, course, snow = false, ice = false) {
    if (ice !== !!this.ice) this.#settle(ice);
    if (snow !== !!this.snowy) { this.snowy = snow; if (snow) this.until = Math.min(this.until, 180); }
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
    if (this.mood === MOOD.tumble) return this.#fly();
    // 🌊 Water on the deck: up on to the rail from wherever she is, and she stays there.
    if (wet && ground(this) && !inBowl(this)) return this.#leap(true, () => this.#sit(3, 6));

    if (inBowl(this) && this.romp > 0) this.romp--;
    if (this.mood === MOOD.play) {
      if (!snow && !ice && !this.goal.home && !this.pounce) this.#home();
      return this.#play();
    }
    if (this.mood === MOOD.purr) {
      if (this.until <= 0) { const b = this.before || { mood: MOOD.loaf, pose: POSE.loaf, until: 600 }; this.#set(b.mood, b.pose, b.until); }
      return;
    }
    if (this.mood === MOOD.swat) {
      // Then she is gone: down off the rail if she was on it, and away.
      if (this.until > 0) return;
      if (wet) this.#sit(2, 4); // (nowhere to run: she sits with her back up)
      else if (inBowl(this)) { const at = catAt(this); this.#flee({ x: at.x + Math.sin(this.yaw), z: at.z + Math.cos(this.yaw) }); }
      else if (ground(this)) this.#zoom();
      else this.#leap(false, () => this.#zoom());
      return;
    }
    if (this.mood === MOOD.zoom) {
      // 💨 Round the walkway flat out, weaving, and now and then the other way.
      if (this.bolt > 0) this.bolt--; // (straight away from what frightened her)
      else if (this.random() < dt * .45) this.dir = -this.dir;
      this.weave = (this.weave || 0) + dt * 5;
      if (ice) {
        // On the ice it is a ring round the middle, and she drifts wide of it.
        const ring = 7.5 + 2.2 * Math.sin(this.weave * .4);
        this.r += clamp(ring - this.r, -3 * dt, 3 * dt);
        this.a = (this.a + this.dir * CAT.run * dt / this.r + TAU) % TAU;
        this.yaw = this.a + this.dir * Math.PI / 2;
        this.speed = CAT.run;
        if (this.until <= 0 || this.energy <= .02) this.#sit(3, 7);
        return;
      }
      this.r = clamp(this.r + (CAT.lane + .55 * Math.sin(this.weave) - this.r) * .12, WALK.inner + .4, CAT.rail - .5);
      this.a = (this.a + this.dir * CAT.run * dt / this.r + TAU) % TAU;
      this.yaw = this.a + this.dir * Math.PI / 2;
      this.speed = CAT.run;
      if (this.until <= 0 || this.energy <= .02) this.#sit(3, 7);
      return;
    }
    if (this.mood === MOOD.prowl) {
      if (ice) return this.#pace(seats);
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
    if (this.next) { const next = this.next; this.next = null; return next(); } // (what she had in mind when she was knocked down)
    // ⏰ Done lounging or sitting: what next is up to her.
    if (ice) {
      if (this.romp > 0) return this.#chase();
      if (this.energy > .7 && this.random() < .5) return this.random() < .5 ? this.#zoom() : this.#romp();
      return this.random() < .3 ? this.mood === MOOD.loaf ? this.#sit() : this.#loaf() : this.#stroll(seats);
    }
    if (inBowl(this)) return snow && this.romp > 0 ? this.#chase() : this.#home();
    if (snow && !wet && this.random() < .8) return ground(this) ? this.#romp() : this.#leap(false, () => this.#romp());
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
// The ones that throw her, near enough.
const BLASTS = new Set(['blast', 'nade', 'launch']);

// Whether a hand at `p` could reach her, for the prompt on the page. The room decides again.
export function nearCat(cat, p) {
  return !!cat && !!p?.alive && cat.mood !== MOOD.zoom && cat.mood !== MOOD.swat && cat.mood !== MOOD.hop && cat.mood !== MOOD.tumble &&
    Math.hypot(p.x - cat.x, p.z - cat.z) <= CAT.reach && Math.abs(p.y - cat.y) <= CAT.tall;
}
