import { test } from 'node:test';
import assert from 'node:assert/strict';
import { WALK } from '../bowl-walk.mjs';
import { voyage, SEA_PERIOD, deckWaterLevel } from '../bowl-ship.mjs';
import { chimeMounts, VOICE_PANEL } from '../bell-grip.mjs';
import { Raxcat, CAT, FRIGHT, MOOD, POSE, PERCHES, catAt, unpackCat, nearCat } from '../raxcat.mjs';
import { catCall, CAT_CALLS } from '../cat-voice.mjs';
import { RAXCAT_BODIES, RAXCAT_COAT, RAXCAT_LIFT } from '../raxcat-body.mjs';
import { sourceGeometry, sourceFrame, sourceStates, sourceFurs } from '../object-language.mjs';
import { createFurCoat } from '../fur.mjs';
import { browserModules } from '../browser-modules.mjs';
import { playButtons } from '../touch.mjs';

// The same cat every run.
const dice = (seed = 7) => () => (seed = (seed * 16807) % 2147483647) / 2147483647;
const dry = { wash: null };
const beside = (cat, seat = 0, off = 1) => {
  const at = catAt(cat), r = Math.hypot(at.x, at.z) - off;
  return { seat, alive: true, x: Math.sin(cat.a) * r, y: WALK.y + 1.7, z: Math.cos(cat.a) * r, vx: 0, vz: 0 };
};

test('she begins asleep on the rail and never leaves the walkway in an hour of her own choices', () => {
  const cat = new Raxcat(dice()), seen = new Set(), poses = new Set();
  assert.equal(cat.mood, MOOD.loaf);
  assert.equal(catAt(cat).y, WALK.y + WALK.rail);
  let loafing = 0;
  for (let tick = 0; tick < 60 * 3600; tick++) {
    cat.step([], dry);
    const at = catAt(cat), r = Math.hypot(at.x, at.z);
    assert.ok(r >= WALK.inner + .3 && r <= WALK.railAt + .001, `at ${r} m in mood ${cat.mood}`);
    assert.ok(at.y >= WALK.y - .001 && at.y <= WALK.y + WALK.rail + .4, `at height ${at.y}`);
    // Anywhere off the rail she is down on the deck, or in the air between them.
    if (cat.mood !== MOOD.hop) assert.ok(Math.abs(r - CAT.rail) < .001 ? at.y === WALK.y + WALK.rail : at.y === WALK.y);
    seen.add(cat.mood); poses.add(cat.pose);
    if (cat.mood === MOOD.loaf) loafing++;
  }
  for (const mood of [MOOD.loaf, MOOD.sit, MOOD.prowl, MOOD.zoom, MOOD.hop]) assert.ok(seen.has(mood), `never in mood ${mood}`);
  assert.deepEqual([...poses].sort(), [POSE.loaf, POSE.sit, POSE.stand]);
  // Lounging is what she mostly does.
  assert.ok(loafing > 60 * 3600 * .35, `lounged for ${Math.round(loafing / 36 / 60)}% of the hour`);
});

test('her perches are clear of the bells and the voice panel on the rail', () => {
  const hung = [...chimeMounts(), VOICE_PANEL].map(o => Math.atan2(o.x, o.z));
  for (const a of PERCHES) for (const yaw of hung) {
    const gap = Math.abs(((a - yaw + Math.PI) % (2 * Math.PI) + 2 * Math.PI) % (2 * Math.PI) - Math.PI);
    assert.ok(gap * WALK.railAt > 3, `perch ${a} is ${gap * WALK.railAt} m from something on the rail`);
  }
});

test('a hand is welcome until she has had enough, and then she swats and is gone', () => {
  const cat = new Raxcat(dice());
  cat.energy = .2;
  const p = beside(cat);
  assert.equal(cat.pet({ ...p, x: 0, z: 0 }), null, 'out of reach');
  assert.equal(cat.pet({ ...p, alive: false }), null);
  const took = [];
  for (let i = 0; i < 8 && took.at(-1) !== 'swat'; i++) {
    took.push(cat.pet(p));
    for (let t = 0; t < 20; t++) cat.step([{ player: p }], dry);
  }
  assert.deepEqual(took, ['purr', 'purr', 'purr', 'purr', 'swat']);
  assert.equal(cat.pet(p), null, 'she cannot be touched while she swats');
  // Down off the rail and away round the walkway.
  const from = cat.a;
  let ran = false;
  for (let t = 0; t < 240; t++) { cat.step([{ player: p }], dry); ran ||= cat.mood === MOOD.zoom && cat.speed === CAT.run; }
  assert.ok(ran);
  assert.equal(catAt(cat).y, WALK.y);
  assert.notEqual(cat.a, from);
  assert.equal(cat.pet(beside(cat)), cat.mood === MOOD.zoom ? null : cat.pet(beside(cat)));
});

test('left alone after a stroke she goes back to what she was doing, and her patience returns', () => {
  const cat = new Raxcat(dice());
  cat.energy = 0;
  const p = beside(cat);
  assert.equal(cat.pet(p), 'purr');
  assert.equal(cat.mood, MOOD.purr);
  assert.equal(cat.friend, 0);
  for (let t = 0; t < CAT.purr * 60 + 1; t++) cat.step([], dry);
  assert.equal(cat.mood, MOOD.loaf);
  assert.equal(cat.pose, POSE.loaf);
  for (let t = 0; t < CAT.calm * 60; t++) cat.step([], dry);
  assert.equal(cat.patience, 1);
});

test('wound up, she may refuse the first hand', () => {
  let swats = 0;
  for (let seed = 1; seed <= 40; seed++) {
    const cat = new Raxcat(dice(seed));
    cat.energy = 1;
    if (cat.pet(beside(cat)) === 'swat') swats++;
  }
  assert.ok(swats > 8 && swats < 32, `${swats} of 40`);
});

test('she keeps off a wet deck', () => {
  // A moment of the voyage with water over the walkway.
  let course = null;
  for (let s = 0; s < SEA_PERIOD && !course; s += .25) {
    const c = voyage(s, false);
    if (c?.wash && deckWaterLevel(c, 0, CAT.lane) > WALK.y + .1) course = c;
  }
  assert.ok(course, 'the voyage puts water on the deck');
  const cat = new Raxcat(dice());
  Object.assign(cat, { a: 0, r: CAT.lane, h: 0, mood: MOOD.zoom, pose: POSE.stand, until: 600, energy: 1 });
  for (let t = 0; t < 60; t++) cat.step([], course);
  assert.equal(catAt(cat).y, WALK.y + WALK.rail);
  for (let t = 0; t < 60 * 120; t++) { cat.step([], course); assert.ok(cat.mood === MOOD.hop || catAt(cat).y === WALK.y + WALK.rail); }
});

test('she walks over to someone standing still on the walkway and sits looking at them', () => {
  let visits = 0;
  for (let seed = 1; seed <= 30 && !visits; seed++) {
    const cat = new Raxcat(dice(seed)), a = cat.a + 2, r = CAT.lane;
    const p = { seat: 3, alive: true, x: Math.sin(a) * r, y: WALK.y + 1.7, z: Math.cos(a) * r, vx: 0, vz: 0 }, seats = [, , , { player: p }];
    cat.energy = 0;
    for (let t = 0; t < 60 * 600 && !visits; t++) {
      cat.step(seats, dry);
      if (cat.mood !== MOOD.zoom) cat.energy = 0;
      const at = catAt(cat);
      if (cat.mood === MOOD.sit && at.y === WALK.y && Math.hypot(at.x - p.x, at.z - p.z) < 1.6) {
        visits++;
        const want = Math.atan2(p.x - at.x, p.z - at.z);
        assert.ok(Math.abs(Math.sin((cat.yaw - want) / 2)) < .3, 'she faces them');
        assert.ok(nearCat(unpackCat(cat.snapshot()), p));
      }
    }
  }
  assert.ok(visits);
});

test('in the snow she goes down into the bowl, plays, comes home, and never touches the mast', () => {
  const cat = new Raxcat(dice(5)), moods = new Set(); let inside = 0, leapt = 0, homes = 0, was = cat.r;
  for (let t = 0; t < 60 * 600; t++) {
    cat.step([], dry, true);
    const at = catAt(cat), r = Math.hypot(at.x, at.z);
    assert.ok(Number.isFinite(at.y) && r >= CAT.near - 1e-6 && r <= WALK.railAt + .001, `at ${r}`);
    assert.ok(Math.abs(cat.r - was) < .3, 'she does not skip'); was = cat.r;
    if (r < 10) { inside++; assert.ok(at.y < 1.2); if (at.y > .4) leapt++; }
    if (cat.mood === MOOD.loaf) homes++;
    moods.add(cat.mood);
  }
  assert.ok(inside > 60 * 180 && leapt > 200 && homes > 60 * 20 && moods.has(MOOD.play), JSON.stringify([inside, leapt, homes]));
  // The snow goes: so does she.
  for (let t = 0; t < 60 * 60; t++) cat.step([], dry);
  assert.ok(cat.r > WALK.inner);
});
test('a snowball that hits her makes her meow, and one too many sends her off', () => {
  const cat = new Raxcat(dice(5));
  while (!(cat.mood === MOOD.play && cat.r < 9)) cat.step([], dry, true);
  const at = catAt(cat), from = { x: at.x, y: at.y + 3, z: at.z };
  assert.ok(Math.abs(cat.ray(from, { x: 0, y: -1, z: 0 }, 9) - 2.32) < .02);
  assert.equal(cat.ray(from, { x: 0, y: 1, z: 0 }, 9), Infinity);
  assert.equal(cat.ray(from, { x: 0, y: -1, z: 0 }, 1), Infinity);
  assert.deepEqual([0, 0, 0].map(() => cat.struck({ x: 1, y: 0, z: 0 })), ['mrow', 'wail', 'yowl']);
  assert.equal(cat.mood, MOOD.tumble);
  assert.equal(cat.pet(beside(cat, 0, .5)), null, 'nobody strokes a cat in the air');
  assert.ok(!nearCat(unpackCat(cat.snapshot()), beside(cat, 0, .5)));
});
test('a fright near her sends her off the rail and round the walkway away from it, yowling', () => {
  const away = (a, b) => Math.abs(((a - b + 3 * Math.PI) % (2 * Math.PI)) - Math.PI);
  for (const side of [-1, 1]) {
    const cat = new Raxcat(dice(3)), here = catAt(cat), a = cat.a + side * .12;
    // Paint lands on the walkway a little to one side of where she sleeps.
    const at = { x: Math.sin(a) * CAT.lane, y: WALK.y, z: Math.cos(a) * CAT.lane };
    assert.equal(cat.scare({ x: -here.x, y: here.y, z: -here.z }, 'spray'), null, 'too far off');
    assert.equal(cat.scare(at, 'a kind she does not know'), null);
    assert.equal(cat.scare(at, 'spray'), 'yowl');
    assert.equal(cat.mood, MOOD.hop);
    assert.equal(cat.scare(at, 'spray'), null, 'once is enough for now');
    let ran = false, gap = away(cat.a, a);
    for (let t = 0; t < CAT.bolt * 60; t++) {
      cat.step([], dry);
      if (cat.mood !== MOOD.zoom) continue;
      ran = true;
      // (No turning back toward it while she bolts.)
      assert.ok(away(cat.a, a) >= gap - 1e-9, `side ${side} tick ${t}`);
      gap = away(cat.a, a);
    }
    assert.ok(ran && gap > .8, String(gap));
    assert.equal(catAt(cat).y, WALK.y);
  }
  // A blast is heard from much further than paint is felt, and she will not be stroked as she runs.
  const cat = new Raxcat(dice(5)), at = catAt(cat);
  Object.assign(cat, { r: CAT.lane, h: 0, mood: MOOD.sit, pose: POSE.sit, until: 600 });
  assert.equal(cat.scare({ x: at.x + 6, y: at.y, z: at.z }, 'kick'), null);
  assert.equal(cat.scare({ x: at.x + 6, y: at.y, z: at.z }, 'blast'), 'yowl');
  assert.equal(cat.mood, MOOD.zoom);
  assert.equal(cat.pet(beside(cat)), null);
  assert.ok(FRIGHT.blast > FRIGHT.shot && FRIGHT.shot > FRIGHT.spray && FRIGHT.wash > FRIGHT.spray);
});

test('she meows when she comes to sit by someone, calls to them now and then, and trills going up to a perch', () => {
  const heard = new Map();
  for (let seed = 1; seed <= 12; seed++) {
    const cat = new Raxcat(dice(seed)), a = cat.a + 2, r = CAT.lane;
    const p = { seat: 3, alive: true, x: Math.sin(a) * r, y: WALK.y + 1.7, z: Math.cos(a) * r, vx: 0, vz: 0 }, seats = [, , , { player: p }];
    for (let t = 0; t < 60 * 600; t++) {
      const mood = cat.mood;
      cat.step(seats, dry);
      const said = cat.voice();
      if (!said) continue;
      assert.equal(cat.voice(), null, 'said once');
      heard.set(said, (heard.get(said) || 0) + 1);
      const at = catAt(cat), near = Math.hypot(p.x - at.x, p.z - at.z);
      // A meow or a mew is to the one she is by. A trill is as she leaves the ground for a perch.
      if (said === 'trill') assert.equal(cat.mood, MOOD.hop);
      else { assert.ok(near < CAT.call, `${said} from ${near}`); assert.ok(mood === MOOD.prowl || mood === MOOD.sit); }
    }
  }
  for (const say of ['meow', 'mew', 'trill']) assert.ok(heard.get(say) > 0, `${say}: ${[...heard]}`);
  // Alone, she has nobody to call to.
  const alone = new Raxcat(dice(2));
  for (let t = 0; t < 60 * 900; t++) { alone.step([], dry); const said = alone.voice(); assert.ok(!said || said === 'trill', said); }
});

test('the row the room sends is whole numbers and reads back to within a centimetre', () => {
  const cat = new Raxcat(dice());
  for (let t = 0; t < 4000; t++) cat.step([], dry);
  const row = cat.snapshot(), back = unpackCat(row), at = catAt(cat);
  assert.equal(row.length, 8);
  assert.ok(row.every(Number.isInteger));
  for (const k of ['x', 'y', 'z']) assert.ok(Math.abs(back[k] - at[k]) <= .0051);
  assert.equal(back.mood, cat.mood);
  assert.equal(back.pose, cat.pose);
  // Her temper is how much of her patience is gone: none on her own, more with each stroke.
  assert.equal(back.temper, 0);
  const petted = new Raxcat(() => .99);
  petted.pet(beside(petted)); petted.pet(beside(petted));
  assert.ok(Math.abs(unpackCat(petted.snapshot()).temper - 2 * CAT.pet) < .011);
  assert.equal(unpackCat(row.slice(0, 7)).temper, 0, 'a row from before she had a temper');
  assert.equal(nearCat(null, beside(cat)), false);
});

test('her four bodies are admitted, wear the running piece and read what she is doing', () => {
  for (const module of ['raxcat', 'raxcat-body', 'fur', 'fur-shader']) assert.ok(browserModules.includes(module), module);
  // A touch screen has no F: within reach of her the use key is a cap named for what it does.
  assert.deepEqual(playButtons({ body: true, build: true, cat: true }).find(b => b.name === 'pet'), { name: 'pet', code: 'KeyF', key: 'f', color: 0xffb0d0 });
  assert.ok(!playButtons({ body: true, build: true }).some(b => b.name === 'pet'));
  const REST = { hit: 9, hurt: 0, speed: 0, distance: 0, look: 0, temper: 0, voice: 0 };
  const bodies = RAXCAT_BODIES.map(parts => parts.map(source => sourceGeometry({ name: 'Raxcat', source })));
  assert.equal(bodies.length, 4);
  const moves = (shape, state, time = .1) => {
    const still = Float32Array.from(sourceFrame(shape, time, true, undefined, REST).vertices);
    return still.some((v, i) => Math.abs(v - sourceFrame(shape, time, true, undefined, { ...REST, ...state }).vertices[i]) > 1e-4);
  };
  bodies.forEach((parts, pose) => {
    // Each body is a trunk, a head and a tail, drawn at one place.
    assert.equal(parts.length, 3);
    const [trunk, head, tail] = parts;
    parts.forEach((shape, n) => {
      // (As written: a part the dialect had to lift would be drawn at the wrong height.)
      assert.equal(shape.source, RAXCAT_BODIES[pose][n]);
      const frame = sourceFrame(shape, 0, true, undefined, REST);
      assert.ok([...frame.materials.values()].includes('$raxcat'));
      assert.ok(frame.vertices.length / 18 <= 512);
      let low = Infinity;
      for (let i = 1; i < frame.vertices.length; i += 6) low = Math.min(low, frame.vertices[i]);
      assert.ok(low > RAXCAT_LIFT - .03, `nothing of her is under the ground: ${low}`);
      // She is round and furred: no boxes, and fur on every part of her coat.
      assert.ok(!/\(slab /.test(shape.source));
      const furs = sourceFurs(shape), coated = [...frame.wraps.keys()];
      // (All but her eyelids, which are bare.)
      assert.ok(coated.filter(part => furs[part]?.length >= .01).length >= Math.max(4, coated.length - 2));
      assert.ok(createFurCoat(frame, furs)(frame, [2, 4, 8], { time: 1, flow: [0, 0, -.5], shiver: 1 }).vertices.every(Number.isFinite));
    });
    assert.ok(Math.max(...sourceFurs(trunk).filter(Boolean).map(f => f.length)) >= .07);
    // 🤸 Thrown, every part of her swings, and flat out her eyes are shut.
    if (pose === POSE.limp) {
      for (const shape of parts) for (const state of [{ speed: 1 }, { look: 1 }]) assert.ok(moves(shape, state), JSON.stringify(state));
      assert.ok(moves(head, { temper: 1 }));
      assert.ok(trunk.source.length < 8000);
      return;
    }
    // A paw up when she swats.
    assert.ok(moves(trunk, { hurt: 1 }));
    // 😺 Her head turns to who is watching, her ears go flat, her eyes shut when she purrs.
    for (const state of [{ look: 1 }, { hurt: 1 }, { hit: 0 }, { voice: 1 }]) assert.ok(moves(head, state), JSON.stringify(state));
    // 🐾 Her tail has six bones, never holds still, and beats harder as her temper goes.
    assert.equal((RAXCAT_BODIES[pose][2].match(/\(chain 3 /g) || []).length, 1);
    assert.equal(sourceFrame(tail, 0, true, undefined, REST).vertices.length / 18, 6 * (12 + 8));
    assert.notDeepEqual(Float32Array.from(sourceFrame(tail, .2, true, undefined, REST).vertices), Float32Array.from(sourceFrame(tail, 1.1, true, undefined, REST).vertices));
    assert.ok(moves(tail, { temper: 1 }, .37), 'temper');
    assert.ok(sourceStates(tail).includes('temper') && sourceStates(head).includes('look'));
  });
  // Only a cat that is moving moves her legs.
  const stand = bodies[POSE.stand][0], at = (state) => Float32Array.from(sourceFrame(stand, 0, true, undefined, { ...REST, ...state }).vertices);
  assert.deepEqual(at({ hit: 9, hurt: 0, speed: 0, distance: 1 }), at({ hit: 9, hurt: 0, speed: 0, distance: 1.2 }));
  assert.notDeepEqual(at({ hit: 9, hurt: 0, speed: 1, distance: 1 }), at({ hit: 9, hurt: 0, speed: 1, distance: 1.2 }));
});

test('the room keeps her in the bowl, sends her to every screen and gives a use press to her', async () => {
  const { Match } = await import('../match.mjs');
  const { slabOf, STAGE_HALF } = await import('../world.mjs');
  const m = new Match(), seat = m.join();
  m.random = dice(11);
  assert.equal(m.snapshot().cat, undefined, 'no walkway, no cat');
  m.setWalls([{ ...slabOf(STAGE_HALF), round: STAGE_HALF, ship: true }]);
  m.step();
  assert.equal(m.snapshot().cat, undefined, 'not on a stage that is not the bowl at rest');
  m.setStageScheme('practice');
  m.step();
  assert.ok(m.catHere);
  const row = m.snapshot().cat;
  assert.equal(row.length, 8);
  assert.equal(unpackCat(row).y, WALK.y + WALK.rail);
  // A hand from the far side of the bowl gets nothing; beside her, a purr.
  // (The room makes each body afresh every step, so it is found again each time.)
  const body = () => m.seats[seat].player, press = (seq) => {
    // (Let go and press again: a held key strokes her once.)
    for (const use of [false, true]) { m.input(seat, [{ seq: seq * 2 + use, yaw: 0, pitch: 0, fwd: 0, right: 0, use }]); m.step(); }
  };
  m.cat.energy = 0;
  Object.assign(body(), { x: -Math.sin(m.cat.a) * CAT.lane, z: -Math.cos(m.cat.a) * CAT.lane, y: WALK.y + 1.7 });
  press(1);
  assert.equal(m.events.some(e => e.type === 'pet'), false);
  const { x, y, z } = beside(m.cat, seat);
  Object.assign(body(), { x, y, z });
  press(2);
  const pet = m.events.find(e => e.type === 'pet');
  assert.ok(pet, 'the press reached her');
  assert.equal(pet.took, 'purr');
  assert.equal(pet.seat, seat);
  assert.ok(Math.hypot(pet.at.x - x, pet.at.z - z) < CAT.reach);
  assert.equal(unpackCat(m.snapshot().cat).mood, MOOD.purr);
  // 🙀 A shot beside her: she yowls for every screen and is off. One from across the bowl is nothing to her.
  const heard = () => m.events.filter(e => e.type === 'cat');
  m.cat.nerves = 0;
  const here = catAt(m.cat);
  m.emit('shot', { seat, at: { x: -here.x, y: here.y, z: -here.z } });
  assert.equal(heard().length, 0);
  m.emit('shot', { seat, at: { x: here.x * .9, y: here.y, z: here.z * .9 } });
  assert.deepEqual(heard().map(e => e.say), ['yowl']);
  assert.ok(Math.hypot(heard()[0].at.x - here.x, heard()[0].at.z - here.z) < .01);
  assert.ok(m.cat.mood === MOOD.hop || m.cat.mood === MOOD.zoom);
  // Paint or the hose near her is a fright too (the room's spray).
  for (let t = 0; t < 400 && m.cat.mood !== MOOD.sit; t++) m.step();
  m.cat.nerves = 0;
  const now = catAt(m.cat);
  m.scareCat({ x: now.x, y: now.y, z: now.z }, 'wash');
  assert.equal(heard().at(-1).say, 'yowl');
  assert.equal(heard().length, 2);
  // What she says of her own accord goes out the same way.
  m.cat.said = 'meow';
  m.step();
  assert.equal(heard().at(-1).say, 'meow');
  // She is not in a competitive room.
  m.competitive = true;
  assert.equal(m.snapshot().cat, undefined);
});

test('thrown, she flies, bounces, lies there and gets up, inside the bowl and wherever it was from', () => {
  let bounced = 0;
  for (let seed = 1; seed <= 60; seed++) {
    const roll = dice(seed), cat = new Raxcat(roll), rail = seed % 3 === 0, a = roll() * 6.28, turn = roll() * 6.28;
    Object.assign(cat, rail ? {} : { a, r: seed % 3 === 1 ? 3 + 6 * roll() : CAT.lane, h: 0, mood: MOOD.sit, pose: POSE.sit, until: 600 });
    cat.step([], dry, true);
    const from = catAt(cat);
    assert.equal(cat.struck({ x: Math.sin(turn), y: 0, z: Math.cos(turn) }), 'mrow');
    let top = 0, last = catAt(cat), ups = 0, vy = 0, ticks = 0;
    while (cat.mood === MOOD.tumble && ++ticks < 600) {
      cat.step([], dry, true);
      const at = catAt(cat), r = Math.hypot(at.x, at.z), up = at.y - last.y;
      assert.ok(Number.isFinite(at.y) && r >= CAT.near - 1e-6 && r <= CAT.rail && cat.arc >= -1e-6, `${seed}: r ${r} arc ${cat.arc}`);
      assert.ok(Math.hypot(at.x - last.x, up, at.z - last.z) < .5, `${seed}: she skips`);
      if (vy < -.02 && up > .02) ups++;
      vy = up; last = at; top = Math.max(top, at.y - from.y);
    }
    assert.ok(ticks > 90 && ticks < 480, `${seed}: ${ticks} ticks`);
    bounced += ups > 0;
    assert.ok(top > 1.2, `${seed}: ${top} m up, ${ups} bounces`);
    assert.equal(cat.arc, 0); assert.equal(cat.pose, POSE.sit); assert.equal(cat.voice(), 'mew');
    const r = Math.hypot(last.x, last.z);
    assert.ok(r < CAT.far + 1 || r > WALK.inner, `${seed}: she does not rest on the bank (${r})`);
    for (let t = 0; t < 60 * 30; t++) { cat.step([], dry, true); assert.ok(Number.isFinite(catAt(cat).y)); }
  }
  assert.ok(bounced > 50, `${bounced} of 60 bounced`);
});
test('hit again in the air she goes higher, and a blast close by takes her with it', () => {
  const high = (hits) => {
    const cat = new Raxcat(dice(4)); let top = 0;
    Object.assign(cat, { a: 0, r: 6, h: 0, mood: MOOD.sit, pose: POSE.sit, until: 600 });
    assert.equal(cat.struck({ x: 1, y: 0, z: 0 }), 'mrow');
    for (let t = 1; t < 200; t++) { cat.step([], dry, true); if (t % 24 === 0 && --hits > 0) assert.equal(cat.struck({ x: -1, y: 0, z: 0 }), hits === 1 && cat.patience < .15 ? 'yowl' : 'wail'); top = Math.max(top, catAt(cat).y); }
    return top;
  };
  assert.ok(high(2) > high(1) + .5);
  const cat = new Raxcat(dice(3));
  Object.assign(cat, { a: 0, r: 6, h: 0, mood: MOOD.sit, pose: POSE.sit, until: 600 });
  assert.equal(cat.scare({ x: 1, y: 0, z: 6 }, 'nade'), 'wail');
  assert.equal(cat.mood, MOOD.tumble);
  let top = 0; for (let t = 0; t < 120; t++) { cat.step([], dry); top = Math.max(top, catAt(cat).y); }
  assert.ok(top > 2.5, String(top));
});
test('her calls are clean samples, no two alike, and each has its own length and bend', () => {
  for (const say of CAT_CALLS) for (let seed = 1; seed < 9; seed++) {
    const call = catCall(say, 44100, dice(seed)), peak = call.reduce((m, x) => Math.max(m, Math.abs(x)), 0);
    assert.ok(peak > .9 && peak <= 1.0001 && Math.abs(call[0]) < .01 && Math.abs(call.at(-1)) < .01, `${say} ${peak}`);
    assert.ok(call.length > 7000 && call.length < 90000);
  }
  assert.notDeepEqual(catCall('meow', 44100, dice(1)), catCall('meow', 44100, dice(2)));
  assert.equal(catCall('purr'), null);
});
