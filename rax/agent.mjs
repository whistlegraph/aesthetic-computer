// 🦾 rax without eyes or a mouse: one surface for a screen reader, a keyboard
// and an agent driving the page (2026-11-27). The world is a canvas, which
// says nothing to any of them, so beside it stands:
//   - a text mirror (#rax-mirror): where you are, who and what is near,
//     what was last said — kept current, announced politely when it changes;
//   - a button for each thing in reach (walk to it, go through that side);
//   - window.rax: the same, as calls — state(), walkTo(), look(), move(),
//     use(), drop(), jump(), say(), stop(), and rax.help.
// Everything here reads the client's own state and writes the client's own
// inputs (a held stick, a yaw, a queued press): the server sees a player.
import { FLOWER_COUNT, flowerStage, flowerTitle, isFlowerGun } from './freaky-flower.mjs';
import { ENEMIES } from './enemies.mjs';
import { JUNGLE_CHEST, JUNGLE_COINS, JUNGLE_DENS, JUNGLE_HOLE, hasCoin, jungleComplete } from './jungle.mjs';
const deg = (rad) => (rad * 180) / Math.PI;
const round = (n, to = 10) => Math.round(n * to) / to;
const COMPASS = ['north', 'north-east', 'east', 'south-east', 'south', 'south-west', 'west', 'north-west'];
// Forward at yaw 0 is +z, which is north; +yaw turns toward +x, east (geography.mjs).
const bearingTo = (from, to) => deg(Math.atan2(to.x - from.x, to.z - from.z));
const compass = (bearing) => COMPASS[((Math.round(bearing / 45) % 8) + 8) % 8];
const turn = (a, b) => ((((b - a) % 360) + 540) % 360) - 180; // (shortest way from a to b, in degrees)
const clock = (rel) => {
  const a = Math.abs(rel);
  return a < 25 ? 'ahead' : a > 155 ? 'behind' : `${a < 65 ? 'ahead to the' : a > 115 ? 'behind to the' : 'to the'} ${rel > 0 ? 'right' : 'left'}`;
};
const EDGE = { north: [0, 1], south: [0, -1], east: [1, 0], west: [-1, 0] };

import { kick } from './rumble.mjs';
import { CHAT_MAX } from './prompt.mjs';
import { sampleFrames } from './frame-sample.mjs';

export function createAgentSurface({ canvas, read, act, sampleState }) {
  let goal = null; // { x, z, within, until, done, last, stuckAt }
  let held = null; // { fwd, right, until }
  const finish = (result) => {
    const g = goal;
    goal = null;
    g?.done(result);
  };

  // What is here, measured from the body (or the drone's eye).
  function state() {
    const w = read();
    const me = w.player || w.eye || null;
    const near = (thing, kind, name, extra = {}) => {
      if (!me || !Number.isFinite(thing.x) || !Number.isFinite(thing.z)) return null;
      const bearing = bearingTo(me, thing);
      return {
        kind, name, id: thing.id ?? null,
        x: round(thing.x), z: round(thing.z),
        distance: round(Math.hypot(thing.x - me.x, thing.z - me.z)),
        compass: compass(bearing), where: clock(turn(w.yaw, bearing)),
        ...extra,
      };
    };
    const things = [];
    const run = w.jungle?.runners[w.seat];
    if (w.jungle) {
      things.push(near(JUNGLE_CHEST,'chest','treasure chest',{id:'jungle-chest'}));
      if (run?.opened) things.push(near(JUNGLE_HOLE,'way','hole to the bowl',{id:'jungle-hole'}));
      else {
        for (const [id,x,y,z,,kind] of w.jungle.cats)
          things.push(near({x,z},'cat',kind,{id:'head:'+id, y:round(y)}));
        JUNGLE_COINS.forEach((coin,i) => {
          if (!hasCoin(run,i) && me && Math.abs(coin.z-me.z)<12)
            things.push(near(coin,'coin','gold coin',{id:'coin-'+i,y:round(coin.y)}));
        });
      }
    }
    if (w.gun) things.push(near(w.gun,'gun','wall gun',{y:round(w.gun.y)}));
    for (const [id,x,y,z,,kind] of w.heads || [])
      things.push(near({id:'head:'+id,x,z},'head',ENEMIES[kind || 'head']?.name || 'flying head',{y:round(y)}));
    for (const part of w.flowerParts || []) {
      things.push(near(part, 'flower', part.name, {id:part.id, y:round(part.y), hp:w.flower.hp[part.flowerPart], exposed:part.exposed}));
    }
    for (const z of w.survival?.foes || []) {
      things.push(near(z,'zombie',z.kind,{id:'zombie:'+z.id,y:round(z.y),hp:z.hp,...(z.wind && {wind:z.wind})}));
    }
    // Aim a walk at the far side of the sill so it finishes inside.
    for (const g of w.gates || []) if (g.open) {
      things.push(near({x:g.x+2*g.dx,z:g.z+2*g.dz},'gate',g.name,
        {id:'gate:'+g.x+','+g.z,y:g.floor,wave:g.wave}));
    }
    for (const soldier of w.officePatrol?.soldiers || []) {
      things.push(near(soldier,'soldier','office soldier',{id:'soldier:'+soldier.id, y:round(soldier.y), hp:soldier.hp}));
    }
    for (const b of w.balloons || []) things.push(near(b, 'balloon', b.tethered ? 'inflating balloon' : 'floating balloon', { id: 'balloon:' + b.id, y: round(b.y), radius: round(b.r), tethered: b.tethered }));
    for (const p of w.people) things.push(near(p, 'person', p.name, { handle: p.handle || null }));
    for (const o of w.objects) things.push(near(o, o.vehicle ? 'vehicle' : 'thing', o.name, {
      ...(Number.isFinite(o.y) && { y: round(o.y) }), ...(o.code && { code: o.code }), ...(o.description && { description: o.description }), ...(o.vehicle && { rider:o.rider })
    }));
    for (const s of w.screens) things.push(near(s, 'screen', s.name, Number.isFinite(s.y) ? {y:round(s.y)} : {}));
    const half = w.half || 0;
    for (const side of w.edges || []) {
      const [ex, ez] = EDGE[side] || [];
      if (ex === undefined || !me) continue;
      // The nearest point of that side: straight across from where you stand.
      const at = { x: ex ? ex * half : me.x, z: ez ? ez * half : me.z };
      things.push(near(at, 'way', `${side} side${w.neighbours?.[side] ? `, to ${w.neighbours[side]}` : ''}`, { side, to: w.neighbours?.[side] || null }));
    }
    const nearby = things.filter(Boolean).sort((a, b) => a.distance - b.distance);
    return {
      ...(w.lifecycle && {lifecycle:w.lifecycle}),
      ...(w.voyage && {voyage:w.voyage}),
      room: w.room, place: w.place, cube: w.cube || null, connected: w.connected, // (cube: { level, x, y, z } of the lattice, lattice.mjs, when the room is one)
      you: {
        name: w.name, handle: w.handle, signedIn: !!w.handle, seated: w.seat >= 0,
        x: me ? round(me.x) : null, y: me ? round(me.y) : null, z: me ? round(me.z) : null,
        yaw: round(w.yaw), pitch: round(w.pitch), facing: compass(w.yaw),
        health: w.player?.health ?? null, holding: w.holding || null,
        ...(w.player?.medallion && {medallion:true}),
        ...(w.player?.balloon ? { ridingBalloon: w.player.balloon, onTop: w.player.balloonGrip === 0 } : {}),
        ...(w.player?.highBar && { highBar:{...w.player.highBar} }),
      },
      ...(w.survival && {survival:{phase:w.survival.phase, wave:w.survival.wave, total:w.survival.total, space:w.survival.space,
        kills:w.survival.kills, left:w.survival.foes.length}}),
      ...(w.officePatrol && {officePatrol:{phase:w.officePatrol.phase, remaining:w.officePatrol.soldiers.length}}),
      ...(w.bowlMode && {bowlMode:w.bowlMode}),
      ...(w.bowlScheme && {bowlScheme:w.bowlScheme}),
      ...(w.bowlScheme === 'soccer' && w.soccer?.players &&
        {raxball:{playing:w.soccer.players.includes(w.seat),players:[...w.soccer.players]}}),
      ...(w.court && {court:{...w.court, ...(w.court.winners && {winners:[...w.court.winners]})}}),
      ...(w.flowerProgress && {flowerProgress:{fought:[...w.flowerProgress.fought], beaten:[...w.flowerProgress.beaten]}}),
      ...(w.headsRound && {headsRound:w.headsRound}),
      ...(run && {jungle:{gold:run.gold, total:JUNGLE_COINS.length, cleared:run.cleared, totalCats:JUNGLE_DENS.length,
        locked:!run.opened && !jungleComplete(run.gold,run.cleared), opened:!!run.opened, bitten:run.bitten}}),
      ...(w.duel && {duel:w.duel}),
      ...(w.flower?.number && {flower:{number:w.flower.number,total:FLOWER_COUNT,
        title:flowerTitle(w.flower.number),stage:flowerStage(w.flower)}}),
      ...(w.flower?.charge && w.flower.charge.seat === w.seat && {dodgeAt:w.flower.charge.at}),
      nearby,
      said: w.said,
      ...(w.voice && { voice: w.voice }), // (/voice listening: the meter's level and the words heard)
      notice: w.notice || null,
      walking: goal ? { x: goal.x, z: goal.z } : null,
    };
  }

  const sentence = (t) => `${t.name}, ${t.distance < 1.5 ? 'right here' : `${Math.round(t.distance)} metres ${t.where}`}`;
  function describe(s = state()) {
    const lines = [];
    lines.push(`${s.place}. ${s.connected ? '' : 'Not connected. '}You are ${s.you.name || 'a guest'}${s.you.seated ? '' : ', looking on'}, facing ${s.you.facing}.`);
    if (s.bowlMode === 'focused-bowl') lines.push('The bowl is focused.');
    if (s.bowlMode === 'ice') lines.push('The origin is empty ice: only Raxcat and the maypole stand on it. Jump at a ribbon to catch it. /foundry, /silt and /blackout go to the zombies.');
    if (s.bowlMode === 'times') lines.push('The origin has Times Tower on its ice: a tower of trampolines that asks the times tables. Walk on to the start trampoline to be in it; fall to the ice to be out of it. In it, land on the pad with the right answer to be thrown to the next one, and steer with the arrows or a touch, or type the answer. A wrong pad ends the body and sends it through the Gib Shop.');
    if (s.bowlMode === 'holiday') lines.push('It is snowing in the bowl, and the one game is a snowball fight: use makes a snowball where there is snow underfoot, and with one in hand, use held draws it back and let go throws it. A body is one point, a head two, and the first to ten takes the round.');
    if (s.bowlScheme === 'obby') lines.push('Obby is active in the bowl.');
    if (s.bowlScheme === 'soccer') lines.push(s.raxball
      ? (s.raxball.playing ? 'Playing Raxball.' : 'Watching Raxball.') : 'Raxball is active in the bowl.');
    if (s.bowlScheme === 'flying-heads') lines.push('Flying Heads is active in the bowl.');
    if (s.flowerProgress && (s.flower || s.nearby.some(item=>item.id==='flower-stone'))) {
      const {fought, beaten} = s.flowerProgress;
      lines.push(`Freaky Flowers. Fought ${fought.length} of ${FLOWER_COUNT}, beat ${beaten.length}.`);
    }
    if (s.jungle) {
      const {gold,total,cleared,totalCats,locked,opened,bitten} = s.jungle;
      lines.push(`${gold} of ${total} gold coins. ${cleared} of ${totalCats} cats defeated.`);
      if (bitten) lines.push(`A ${bitten} bit you. Returning to the bowl.`);
      else if (opened) lines.push('Gold medallion! The hole behind the chest leads to the bowl.');
      else {
        lines.push(locked ? 'Collect every coin and defeat every cat to unlock the chest. Coins reload your shotgun. One bite ends the run.' : 'The chest is unlocked. Go to the ruins.');
        for (const kind of ['cat','coin']) {
          const next=s.nearby.find(t=>t.kind===kind);
          if (next) lines.push(sentence(next)+'.');
        }
      }
    }
    if (s.headsRound) {
      const {lineup,left,result}=s.headsRound;
      if (result) lines.push(result==='won' ? 'All clear!' : 'Try again!');
      else {
        lines.push(lineup.every(Boolean) ? lineup.join(', ')+'.' : 'Spinning for one wave.');
        const next=s.nearby.find(t=>t.kind===(s.you.holding ? 'head' : 'gun'));
        if (next && s.you.seated) lines.push((s.you.holding ? 'Shoot ' : 'Grab ')+sentence(next)+'.');
        if (left) lines.push(left+' left.');
      }
    }
    if (s.duel) {
      const {phase,count,fighters,winner} = s.duel;
      const rockets=s.duel.kind==='rocket', game=rockets ? 'Rocket Fight' : 'Raxette';
      if (phase==='solo') lines.push(game+'. '+(fighters[0].launcher===s.you.holding
        ? 'Solo practice. Choose Use to fire. Aim at the stone floor under your feet to rocket jump. A rocket can bounce off the open trampoline and hit you. Choose Drop to return the launcher.'
        : 'Seat '+fighters[0].seat+' is practicing. Take the other launcher to join.'));
      else if (phase==='waiting') lines.push(game+' is waiting for the second player to draw a saber.');
      else if (phase==='won') lines.push('Seat '+winner+' won '+game+'. Both '+(rockets ? 'launchers' : 'sabers')+' are back.');
      else if (count) lines.push(game+' starts in '+count+'.');
      else lines.push(game+'. '+fighters.map(f=>(rockets ? 'Seat '+f.seat : f.blade)+
        (f.health == null ? ' out of sight' : ' '+f.health+' health')).join(', ')+'.');
    }
    if (s.flower) lines.push(`Flower ${s.flower.number} of ${s.flower.total}, ${s.flower.title}, ${s.flower.stage}.`);
    if (s.dodgeAt != null) lines.push('Fireball! Sidestep now.');
    if (s.notice) lines.push(s.notice);
    const by = (kind) => s.nearby.filter((t) => t.kind === kind);
    const list = (label, items, most = 6) => items.length && lines.push(`${label}: ${items.slice(0, most).map(sentence).join('; ')}${items.length > most ? `; and ${items.length - most} more` : ''}.`);
    if (s.survival) {
      const {phase,wave,total,left}=s.survival;
      const gate=by('gate').find(g=>g.wave===wave+1);
      lines.push(phase==='fight' ? `Wave ${wave}/${total}, ${left} zombies left.`
        : phase==='break' && gate ? 'Opened '+sentence(gate)+'.' : 'Zombies · '+phase);
    }
    if (s.officePatrol) lines.push(s.officePatrol.phase === 'cleared' ? 'Office patrol cleared.' : 'An office patrol is here.');
    list('Office soldiers', by('soldier'));
    list('Exposed', by('flower').filter(part => part.exposed));
    list('People', by('person'));
    list('Screens', by('screen'));
    list('Things', by('thing'));
    list('Balloons', by('balloon'));
    list('Ways out', by('way'));
    if (s.said.length) lines.push(`Last said: ${s.said.slice(-3).map((c) => `${c.name}: ${c.text}`).join(' / ')}`);
    return lines.join('\n');
  }

  function targetNamed(nearby, target) {
    const name = target.trim().toLowerCase();
    return nearby.find(t => t.id === target || t.side === name || t.handle === name ||
      t.name?.toLowerCase() === name || (t.code && '$' + t.code === name))
      || nearby.find(t => t.name?.toLowerCase().includes(name));
  }

  // 🚶 Walking somewhere is turning to it and holding forward until there.
  function walkTo(target, { within = 1.5, seconds = 30 } = {}) {
    const s = state();
    let at = null;
    if (typeof target === 'string') {
      at = targetNamed(s.nearby, target);
      if (!at) return Promise.resolve({ ok: false, error: `nothing here called "${target}"`, nearby: s.nearby.map((t) => t.name) });
      if (at.kind === 'way') within = 0; // (a way out is walked through: the room changes under you)
    } else if (target && Number.isFinite(target.x) && Number.isFinite(target.z)) at = target;
    if (!at) return Promise.resolve({ ok: false, error: 'walkTo takes a name, an id, a side, or { x, z }' });
    if (s.you.x === null) return Promise.resolve({ ok: false, error: 'not in the room yet' });
    finish({ ok: false, error: 'replaced by another walk' });
    held = null;
    act.look({}); // (an input: a drone on its idle tour comes back to hand)
    return new Promise((done) => {
      goal = { x: at.x, z: at.z, side: at.side || null, room: s.room, within, until: performance.now() + seconds * 1000, done, last: null, stuckAt: performance.now() };
    });
  }

  // Called by the client each tick, before it builds the command: the stick
  // this surface holds, and the yaw it wants (or undefined to leave it).
  function drive(player, now, room) {
    if (goal) {
      if (!player) return { fwd: 0, right: 0 };
      if (room !== goal.room) { finish({ ok: true, arrived: true, room }); return { fwd: 0, right: 0 }; }
      const far = Math.hypot(goal.x - player.x, goal.z - player.z);
      if (far <= goal.within) { finish({ ok: true, arrived: true, distance: round(far) }); return { fwd: 0, right: 0 }; }
      if (now > goal.until) { finish({ ok: false, error: 'ran out of time', distance: round(far) }); return { fwd: 0, right: 0 }; }
      // Not moving for a second and a half: something is in the way.
      if (!goal.last || Math.hypot(player.x - goal.last.x, player.z - goal.last.z) > 0.4) { goal.last = { x: player.x, z: player.z }; goal.stuckAt = now; }
      else if (now - goal.stuckAt > 1500) { finish({ ok: false, error: 'blocked', distance: round(far) }); return { fwd: 0, right: 0 }; }
      // A way out is walked straight at its side, past the edge.
      const to = goal.side ? { x: player.x + EDGE[goal.side][0] * 4, z: player.z + EDGE[goal.side][1] * 4 } : goal;
      return { fwd: 1, right: 0, yaw: bearingTo(player, to) };
    }
    if (held) {
      if (now > held.until) held = null;
      else return { fwd: held.fwd, right: held.right };
    }
    return null;
  }

  const api = {
    help: 'rax.state() → where you are and what is near. rax.describe() → the same in words. rax.camera(metres) steps the view back behind you, 0 for your eyes. rax.walkTo(name | id | side | {x,z}) → Promise once there. rax.look({ yaw, pitch } | name) turns. rax.move({ fwd, right, seconds }) holds the stick. rax.use(), rax.drop(), rax.jump(). rax.say(text). rax.elevator(floor | handle). rax.spectate() and rax.takeBody(). rax.stop(). rax.perf({ ms }) → frame pace, what each part of a frame cost, and with ms the costliest functions. Distances are metres; yaw is degrees, 0 = north (+z), 90 = east (+x).',
    state,
    describe: () => describe(),
    walkTo,
    look(at = {}) {
      if (typeof at === 'string') {
        const s = state();
        const t = targetNamed(s.nearby, at);
        if (!t || s.you.x === null) return { ok: false, error: `nothing here called "${at}"` };
        at = { yaw: bearingTo(s.you, t) };
        if (Number.isFinite(t.y)) at.pitch = Math.atan2(t.y - s.you.y, Math.hypot(t.x - s.you.x, t.z - s.you.z)) * 180 / Math.PI;
      }
      act.look(at);
      return { ok: true, ...at };
    },
    move({ fwd = 0, right = 0, seconds = 1 } = {}) {
      finish({ ok: false, error: 'replaced by a move' });
      act.look({});
      const until = performance.now() + Math.min(Math.max(seconds, 0), 20) * 1000;
      held = { fwd: Math.max(-1, Math.min(1, fwd)), right: Math.max(-1, Math.min(1, right)), until };
      return new Promise((done) => setTimeout(() => done({ ok: true, you: state().you }), until - performance.now() + 60));
    },
    stop() { finish({ ok: false, error: 'stopped' }); held = null; return { ok: true }; },
    use: () => (act.press('use'), { ok: true }),
    drop: () => (act.press('drop'), { ok: true }),
    jump: () => (act.press('jump'), { ok: true }),
    say(text) {
      text = String(text ?? '').trim();
      if (!text) return { ok: false, error: 'nothing to say' };
      act.say(text);
      return { ok: true };
    },
    // ⏱️ How this tab is running, for an agent that cannot see the screen: the frame pace and what each part of a frame cost (always), and with `ms` the profiler's functions for that long (probe mode, which works on any page; the browser's own sampler wants ?profile). Read-only, changes nothing in the room.
    async perf(options = {}, signal) {
      if (options.sampleMs !== undefined) return sampleFrames(sampleState, options, { signal });
      const { ms = 0, mode = 'probe', top = 12 } = options;
      const w = globalThis;
      if (typeof w.raxFrames !== 'function') return { ok: false, error: 'this page has no frame stats yet' };
      const seconds = Math.min(Math.max(Number(ms) || 0, 0), 10000);
      const out = seconds >= 200 && typeof w.raxProfile === 'function'
        ? await w.raxProfile({ ms: seconds, mode: mode === 'sample' ? 'sample' : 'probe', top: Math.min(Math.max(Number(top) || 12, 1), 20) })
        : { ok: true, mode: 'frames', pace: w.raxFrames(300, 25), sections: w.raxSections?.() || null };
      // 📱 (And what it runs on: a phone's browser says "Android 10; K" whatever it is, so the true version is asked for. `webgpu` is whether the browser offers it at all; `backend` is what draws.)
      const device = await navigator.userAgentData?.getHighEntropyValues?.(['platformVersion', 'model', 'fullVersionList'])
        .then((d) => ({ platform: d.platform, version: d.platformVersion, model: d.model || null, browser: (d.fullVersionList || []).filter((b) => !/not.?a.?brand/i.test(b.brand)).map((b) => `${b.brand} ${b.version}`).join(', ').slice(0, 120) }))
        .catch(() => null) || null;
      // 🔭 (And why a page's pace may be empty: frames are only watched, and the picture only made smaller when it is slow, while `watch` holds. `drawn` is what the picture cost this frame.)
      const s = canvas.raxStats || {};
      const drawn = { cpuMs: s.cpuMs ?? null, gpu: s.gpu ?? null, qualityLevel: s.qualityLevel ?? null, triangles: s.triangles ?? null, role: s.role ?? null };
      return { ...out, backend: s.backend ?? canvas.dataset.engine ?? null, canvas: [innerWidth, innerHeight, devicePixelRatio], webgpu: !!navigator.gpu, agent: navigator.userAgent.slice(0, 200), device, watch: w.raxWatch?.() ?? null, drawn };
    },
    // 📊 Show (or put away) this screen's own ` panel: the pace and what each part of a frame cost, drawn over the picture. Nothing in the room changes.
    stats(on = true) {
      if (typeof globalThis.raxStatsPanel !== 'function') return { ok: false, error: 'this page has no ` panel to show' };
      return { ok: true, shown: globalThis.raxStatsPanel(on !== false) };
    },
    elevator: (to) => (act.elevator(String(to)), { ok: true }),
    signIn: () => (act.signIn(), { ok: true }),
    // 🚁 Step back to look on as a drone, and take the body again (signed in).
    spectate: () => (act.drone() ? { ok: true } : { ok: false, error: 'only a signed-in body can step back to a drone' }),
    takeBody: () => (act.body() ? { ok: true } : { ok: false, error: 'there is no body to take' }),
    // 🎥 Look on from behind your own body, so many metres back (1.5 to 14), or through its eyes again with 0. Needs the wrist's camera.
    camera(behind = 0) { const on = act.behind(Number(behind) || 0); return behind > 0 && !on ? { ok: false, error: 'no camera to step back to here' } : { ok: true, behind: on }; },
    // 🫨 Feel one of the room's kicks now (rumble.mjs): 'shot', 'auto', 'hit', 'left', 'right', 'death', 'frag', 'headshot'.
    rumble(kind = 'hit') {
      const done = kind === 'auto' ? kick.shot(true) : kind === 'left' ? kick.hit(-1) : kind === 'right' ? kick.hit(1) : kick[kind]?.();
      return done === undefined ? { ok: false, error: `no kick called "${kind}"` } : { ok: done };
    },
  };

  // 🪞 The mirror: text and buttons beside the canvas. Off screen, not hidden:
  // a screen reader and an agent's DOM read both find it; keyboard focus
  // brings it into view (it is not a trap for a sighted keyboard user).
  const mirror = document.getElementById('rax-mirror');
  const style = document.createElement('style');
  style.textContent = `#rax-mirror button,#rax-mirror input{font:inherit;margin:3px 4px 3px 0;padding:6px 10px;min-height:32px;background:#fff;color:#111;border:2px solid #111;border-radius:4px}`;
  const words = Object.assign(document.createElement('p'), { id: 'rax-words' });
  const live = document.createElement('p'); // (only what changed: a place, a notice, a line of chat)
  live.id = 'rax-live';
  live.setAttribute('role', 'status');
  live.setAttribute('aria-live', 'polite');
  const reach = Object.assign(document.createElement('div'), { id: 'rax-reach' });
  reach.setAttribute('role', 'group');
  reach.setAttribute('aria-label', 'In reach');
  const actions = document.createElement('div');
  actions.setAttribute('role', 'group');
  actions.setAttribute('aria-label', 'Actions');
  const button = (label, press, parent = actions) => {
    const b = Object.assign(document.createElement('button'), { type: 'button', textContent: label });
    b.addEventListener('click', press);
    parent.append(b);
    return b;
  };
  const told = (said) => { live.textContent = ''; live.textContent = said; };
  button('Use', () => api.use());
  const left = button('Step left', () => api.move({right:-1,seconds:.25}));
  const right = button('Step right', () => api.move({right:1,seconds:.25}));
  left.hidden = right.hidden = true;
  button('Drop', () => api.drop());
  button('Jump', () => api.jump());
  button('Stop walking', () => api.stop());
  button('Turn left', () => api.look({ yaw: read().yaw - 45 }));
  button('Turn right', () => api.look({ yaw: read().yaw + 45 }));
  button('Step forward', () => api.move({ fwd: 1, seconds: 1 }));
  const signIn = button('Sign in', () => api.signIn());
  const form = document.createElement('form');
  const line = Object.assign(document.createElement('input'), { type: 'text', id: 'rax-say', maxLength: CHAT_MAX, autocomplete: 'off' });
  line.setAttribute('aria-label', 'Say something to the room');
  form.append(line, Object.assign(document.createElement('button'), { type: 'submit', textContent: 'Say' }));
  form.addEventListener('submit', (e) => {
    e.preventDefault();
    if (api.say(line.value).ok) line.value = '';
  });
  // (keys typed here are for these controls, not the game)
  for (const type of ['keydown', 'keyup', 'keypress']) mirror.addEventListener(type, (e) => e.stopPropagation());
  mirror.append(style, words, live, reach, actions, form);

  let lastDodge, shown = '', reachKey = '', lastPlace = '', lastNotice = '', lastSaid = 0;
  function refresh() {
    let s;
    try { s = state(); } catch { return; }
    const text = describe(s);
    if (text !== shown) words.textContent = shown = text;
    signIn.hidden = s.you.signedIn;
    left.hidden = right.hidden = !isFlowerGun(s.you.holding);
    // The buttons are rebuilt only when what is in reach changes, so focus holds.
    // (every way out, and the ten nearest things within forty metres)
    const inReach = [...s.nearby.filter((t) => t.kind !== 'way' && t.distance <= 40).slice(0, 10), ...s.nearby.filter((t) => t.kind === 'way')];
    const key = inReach.map((t) => `${t.kind}:${t.id ?? t.name}:${t.exposed ?? ''}`).join('|');
    if (key !== reachKey) {
      reachKey = key;
      const focused = document.activeElement?.parentElement === reach ? document.activeElement.dataset.key : null;
      reach.replaceChildren();
      for (const t of inReach) {
        if (t.kind === 'flower' && !t.exposed) continue;
        const b = t.kind === 'flower' || t.kind === 'zombie' ? button('Aim at ' + t.name, () => api.look(t.id), reach)
          : button(`${t.kind === 'way' ? 'Go through the' : 'Walk to'} ${t.name}`, () =>
          walkTo(t.kind === 'way' ? t.side : t.id ?? { x: t.x, z: t.z }).then((r) => told(r.ok ? `Arrived: ${t.name}.` : `Did not get to ${t.name}: ${r.error}.`)), reach);
        b.dataset.key = `${t.kind}:${t.id ?? t.name}`;
        if (b.dataset.key === focused) b.focus();
      }
    }
    if (s.dodgeAt != null && s.dodgeAt !== lastDodge) told('Fireball! Sidestep now.');
    else if (s.place !== lastPlace) { lastPlace = s.place; told(`${s.place}.`); }
    else if (s.notice && s.notice !== lastNotice) told(s.notice);
    else if (s.said.length && s.said.at(-1).at !== lastSaid) told(`${s.said.at(-1).name}: ${s.said.at(-1).text}`);
    lastDodge = s.dodgeAt;
    lastNotice = s.notice || '';
    lastSaid = s.said.at(-1)?.at ?? lastSaid;
  }
  setInterval(refresh, 500);
  try { window.rax = api; } catch {}
  return { drive, api };
}
