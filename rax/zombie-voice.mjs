// 🧟 What the co-op zombies sound like, each from where it stands. A throat is
// a low saw with its octave below, shaken fast enough to rasp, through three
// formants that open and close as a mouth does. The kinds differ in size: a
// brute is low and slow, a runner high and short, a spitter gargles.
const KINDS = {
  walker:  { pitch: 82,  moan: [1.2, 1.9], every: [2.6, 6], rough: 27, breath: .25, size: 1 },
  runner:  { pitch: 165, moan: [.32, .6],  every: [1, 2.6], rough: 38, breath: .5,  size: 1.18 },
  brute:   { pitch: 47,  moan: [1.6, 2.5], every: [3, 6],   rough: 19, breath: .3,  size: .76 },
  spitter: { pitch: 104, moan: [.9, 1.5],  every: [2.4, 5], rough: 13, breath: .6,  size: 1.06 },
};
// Formants of "uh", "ah" and "oo", in Hz.
const UH = [520, 1190, 2390], AH = [760, 1290, 2500], OO = [320, 800, 2240];
const LEAST_GAP = .28, MOST_MOANS = 4, MOAN_RANGE = 24;

const between = ([a, b], r) => a + (b - a) * r;
const far = (a, b) => Math.hypot(a.x - b.x, a.y - b.y, a.z - b.z);

// Reads each snapshot once and says what is heard in it: `moan`, `lunge`,
// `spit`, `hurt` or `die`, with the kind and place of the zombie.
export class ZombieEars {
  constructor(random = Math.random) { this.random = random; this.clear(); }
  clear() { this.foes = new Map(); this.moans = []; this.last = -Infinity; }
  // `now` in seconds, `tick` the snapshot before this one.
  read(run, ear, now, tick = 0) {
    const heard = [], here = new Map();
    for (const z of run.foes) {
      const kind = KINDS[z.kind] ? z.kind : 'walker', at = { x: z.x, y: z.y, z: z.z };
      const old = this.foes.get(z.id);
      const mine = { kind, at, hp: z.hp, next: old?.next ?? now + between([.1, KINDS[kind].every[1]], this.random()) };
      here.set(z.id, mine);
      if (z.wind && tick < z.wind.start) {
        heard.push({ call: z.wind.aim ? 'spit' : 'lunge', kind, at });
        mine.next = now + between(KINDS[kind].every, this.random());
      } else if (old && z.hp < old.hp) heard.push({ call: 'hurt', kind, at });
    }
    // A team wipe sends the wave away; nothing died.
    if (run.phase !== 'lost' && run.phase !== 'ready')
      for (const [id, z] of this.foes) if (!here.has(id)) heard.push({ call: 'die', kind: z.kind, at: z.at });
    this.foes = here;
    // One new moan at a time, the nearest zombie that is due, so a full wave is a crowd and not a wall.
    this.moans = this.moans.filter(end => end > now);
    if (ear && now - this.last >= LEAST_GAP && this.moans.length < MOST_MOANS) {
      let pick = null, near = MOAN_RANGE;
      for (const z of here.values()) if (z.next <= now) { const d = far(z.at, ear); if (d < near) { near = d; pick = z; } }
      if (pick) {
        const seconds = between(KINDS[pick.kind].moan, this.random());
        pick.next = now + seconds + between(KINDS[pick.kind].every, this.random());
        this.moans.push(now + seconds);
        this.last = now;
        heard.push({ call: 'moan', kind: pick.kind, at: pick.at, seconds });
      }
    }
    return heard;
  }
}

// One breath through a throat. `pitch` and `mouth` are [start, middle, end].
function throat(sfx, place, { pitch, mouth, seconds, volume, rough, breath, size = 1, delay = 0, attack = .06 }) {
  const slow = sfx.rate || 1, a = sfx.audio, t = a.currentTime + delay / slow, long = seconds / slow, end = t + long;
  const out = sfx.effectOutput(place, end + .05, 3);
  if (!out) return;
  const nodes = [], add = node => (nodes.push(node), node);
  const curve = (param, [from, mid, to], k = 1) => {
    param.setValueAtTime(from * k, t);
    param.exponentialRampToValueAtTime(mid * k, t + long * .4);
    param.exponentialRampToValueAtTime(to * k, end);
  };
  const body = add(a.createGain()), rasp = add(a.createGain()), level = add(a.createGain());
  body.gain.value = 1;
  const sources = [];
  for (const [octave, amount] of [[1, .6], [.503, .5]]) {
    const o = a.createOscillator(), g = add(a.createGain());
    o.type = 'sawtooth';
    curve(o.frequency, pitch, octave * slow);
    g.gain.value = amount;
    o.connect(g).connect(body);
    sources.push(o);
  }
  const air = a.createBufferSource(), wind = add(a.createGain());
  air.buffer = sfx.goreNoise(); air.loop = true;
  wind.gain.value = breath;
  air.connect(wind).connect(body);
  sources.push(air);
  // The rasp: the whole breath shut and opened `rough` times a second, never quite evenly.
  const shake = a.createOscillator(), depth = add(a.createGain());
  shake.type = 'triangle';
  curve(shake.frequency, [rough, rough * 1.22, rough * .7], slow);
  rasp.gain.value = .62;
  depth.gain.value = .38;
  shake.connect(depth).connect(rasp.gain);
  sources.push(shake);
  body.connect(rasp);
  for (let i = 0; i < 3; i++) {
    const f = add(a.createBiquadFilter()), g = add(a.createGain());
    f.type = 'bandpass'; f.Q.value = [5, 7, 8][i];
    curve(f.frequency, mouth.map(m => m[i]), size * slow);
    g.gain.value = [1, .62, .3][i];
    rasp.connect(f).connect(g).connect(level);
  }
  // Some of the chest, under the mouth.
  const chest = add(a.createBiquadFilter()), low = add(a.createGain());
  chest.type = 'lowpass'; chest.frequency.value = 210 * size;
  low.gain.value = .3;
  rasp.connect(chest).connect(low).connect(level);
  const peak = volume * 1.8;
  level.gain.setValueAtTime(.0001, t);
  level.gain.exponentialRampToValueAtTime(peak, t + Math.min(attack / slow, long * .4));
  level.gain.setValueAtTime(peak, t + long * .55);
  level.gain.exponentialRampToValueAtTime(.0001, end);
  level.connect(out);
  sources[0].onended = () => { for (const node of [...nodes, ...sources]) node.disconnect(); };
  for (const s of sources) { s === air ? s.start(t, Math.random() * air.buffer.duration) : s.start(t); s.stop(end + .02); }
}

export function zombieSound(sfx, { call, kind, at, seconds }) {
  if (!sfx.ready) return;
  const k = KINDS[kind] ?? KINDS.walker, p = k.pitch * (.92 + Math.random() * .16);
  const say = voice => throat(sfx, at, { rough: k.rough, breath: k.breath, size: k.size, ...voice });
  if (call === 'moan') {
    const up = Math.random() < .5;
    say({ pitch: up ? [p * .82, p * 1.24, p * .8] : [p * 1.12, p, p * .68], mouth: up ? [OO, AH, UH] : [UH, AH, OO], seconds, volume: .15, attack: .18 });
  } else if (call === 'lunge') {
    // It rises into the blow, which lands about .4 s after it starts.
    say({ pitch: [p * 1.1, p * 2.1, p * 1.3], mouth: [UH, AH, AH], seconds: .55, volume: .3, breath: k.breath + .3, rough: k.rough * 1.5, attack: .03 });
    sfx.noise(.27, { place: at, volume: .06, from: 370, to: 85 });
  } else if (call === 'spit') {
    // The gargle climbs for the length of the warning, then the glob leaves.
    say({ pitch: [p * .8, p, p * 1.7], mouth: [OO, UH, AH], seconds: .92, volume: .24, breath: .9, rough: 17, attack: .1 });
    sfx.noise(.68, { place: at, volume: .08, from: 840, to: 4100 });
    sfx.noise(.13, { place: at, volume: .13, at: .97, from: 2600, to: 420 });
  } else if (call === 'hurt') {
    say({ pitch: [p * 1.9, p * 1.5, p], mouth: [AH, UH, OO], seconds: .26, volume: .22, attack: .012 });
  } else if (call === 'die') {
    say({ pitch: [p * 1.7, p * 1.05, p * .42], mouth: [AH, UH, OO], seconds: kind === 'brute' ? 1.5 : .95, volume: .28, breath: k.breath + .25, rough: k.rough * .8, attack: .015 });
    // The body reaches the floor after it.
    sfx.noise(.2, { place: at, volume: kind === 'brute' ? .22 : .12, at: .42, from: 260, to: 48 });
  }
}
