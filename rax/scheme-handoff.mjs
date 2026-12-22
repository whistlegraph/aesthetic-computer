// A planned restart stops the room clock. Only the next process, in the
// same state directory, may reattach verified visits to that clock.
import { createHash } from 'node:crypto';
import { readFileSync, statSync, unlinkSync } from 'node:fs';
import { mkdir, rename, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { BARE_STAGE, PLAIN_ROOF, HZ, MAX_PLAYERS, PROTOCOL } from './world.mjs';
import { rejoinKey } from './rejoin.mjs';
import { Obby } from './obby.mjs';
import { MOVES, isLauncher } from './raxette.mjs';
import { houseSmg } from './armory.mjs';
import { isFlowerGun } from './freaky-flower.mjs';
import { TRAINING } from './drone-training.mjs';
import { stageModes } from './stage-furniture.mjs';

const format = [1, PROTOCOL, HZ, MAX_PLAYERS, BARE_STAGE, PLAIN_ROOF].join('/');
const lifetime = 60000, gather = 8000, maxBytes = 8 << 20;
const checksum = text => createHash('sha256').update(text).digest('hex');
const pick = (o, keys) => Object.fromEntries(keys.filter(k => o[k] !== undefined).map(k => [k, o[k]]));

// A quiet court can still have a score to carry into the next game.
export function playingScheme(m) {
  // A flower can still be folding after the last borrower leaves. Keep
  // the stones muted during cleanup, but the release window may open.
  const game = m.count && m.stageScheme === 'practice' && m.bowlScheme;
  return !!(m.arena && m.count || m.training || m.obby ||
    (game === 'flower' ? m.flowerPlayers().length || m.flowerWaiting.size : game) ||
    m.waves && (m.wave || m.openingWaveAt != null) || m.officePatrol.phase === 'active');
}

const roundFields = [
  'tick','phase','until','winner','eventId','wave','waveChangedAt','openingWaveAt',
  'headsRound','headsOwed','headAt','headId','headQueue','bossOwed','drones','flower','lastFlower',
  'practiceDrone','trainingSpawn','nextPracticeDrone','trainingSupplyAt',
  'lastWash','washedWrist','waveItems','backwash','paintFlights','bikes','bikeId','skim','looseSkims','nextSkim',
];
const progressFields = ['kills','deaths','bops','combo','pending','best','pop','moves','entryUntil','sideDroneStowed',
  'skimId','skimCooldown','flowerFought'];
const itemFields = ['id','kind','holder','wearer','ammo','spent','x','y','z','vx','vy','vz',
  'spin','ready','awayUntil','rackAt','fuseAt','issuing','chalkLeft','hp','thrownBy','lyingSince','stageSlot',
  'onHatch','issuedAt','loot','popAt'];
const projectileFields = ['x','y','z','vx','vy','vz','dir','owner','born','id','safeUntil','bounces','rox','weaponId','tally'];

// A checksum catches torn writes. Also reject incompatible records before
// a bad roster or collection can enter the room's simulation loop.
function validRun(run) {
  if (!Number.isSafeInteger(run?.round?.tick) || run.round.tick < 0 ||
      !Array.isArray(run.players) || !run.players.length || run.players.length > MAX_PLAYERS) return false;
  const seats = new Set(), ids = new Set();
  for (const p of run.players) {
    if (!Number.isInteger(p?.seat) || p.seat < 0 || p.seat >= MAX_PLAYERS ||
        !/^[0-9a-f]{64}$/.test(p.id) || seats.has(p.seat) || ids.has(p.id) ||
        !p.progress || !p.player || ![p.player.x,p.player.y,p.player.z].every(Number.isFinite)) return false;
    seats.add(p.seat);
    ids.add(p.id);
  }
  const records = [run.items,run.heads,run.rockets,run.bullets,run.flowerGuns,run.round.bikes,
    run.round.drones,run.office?.soldiers];
  const rows = [run.obby?.steps,run.obby?.scores,run.ball?.scores,run.ball?.bops];
  return Array.isArray(run.office?.participants) && (!run.obby || Array.isArray(run.obby.steps)) &&
    records.every(a => Array.isArray(a) && a.every(v => v && typeof v === 'object')) &&
    rows.every(a => a == null || (Array.isArray(a) && a.every(Array.isArray)));
}

// Use the objects installed by the new build. Model geometry, controllers,
// command queues, credentials, names and messages don't belong to a run.
function capture(room, now) {
  const m = room.match;
  const ball = m.bowlBall?.checkpoint();
  // The guns return on the last hit, while the defeated flower is still falling.
  if (!playingScheme(m) && !m.loot?.length && !m.flower?.clearedBy &&
      !m.waves && m.stageScheme !== 'tower-trampoline' &&
      !ball?.scores && !ball?.bops && !m.officePatrol.phase) return;
  const players = [];
  for (const member of room.sessions.values()) {
    if (!member.ready) continue;
    const seat = member.seat >= 0 ? member.seat : room.parked.get(room.person(member))?.seat;
    const s = m.seats[seat], id = rejoinKey(member);
    if (!s || !id || players.some(p => p.seat === seat || p.id === id)) continue;
    const {midlife, ...player} = s.player;
    if (midlife) player.respawnAt = m.tick + 1;
    players.push({id, seat, player, progress:pick(s, progressFields),
      stowed:s.flowerStowed?.id, waiting:m.flowerWaiting.has(s)});
  }
  if (!players.length) return;
  const training = m.training && pick(m.training, ['seat','weapon','goal','startedAt','kills','oneHit',
    'original','phase','since','life','to','emptyAt']);
  return {at:now, players, mode:m.stageScheme, arena:!!m.arena, round:pick(m,roundFields),
    training, ball, duel:m.bowlScheme === m.duel.kind ? {...m.duel.snapshot(), lastAction:m.duel.lastAction} : undefined,
    obby:m.obby?.snapshot(m.seats), office:pick(m.officePatrol,['run','phase','participants','soldiers']),
    heads:m.heads.map(({box,collider,...h})=>h),
    flowerGuns:m.flowerGuns.map(({id,x,z})=>({id,x,z})),
    items:[...m.items.values()].map(it => pick(it,itemFields)),
    // Keep rounds in flight but never replay a trigger or a scored event.
    bullets:m.bullets.map(b => pick(b,projectileFields)), rockets:m.rockets.map(r => pick(r,projectileFields))};
}

// A restart can cross the change in bowl rules. Player-launched skims and
// the wrist running a drone lesson are independent of the next delivery.
function discardWaveGear(m, run, pilot) {
  delete m.waveItems;
  delete m.backwash;
  delete m.skim;
  if (!pilot || !run.items.some(it => it.kind === 'wrist' && it.wearer === run.training.seat))
    delete m.washedWrist;
  const waveSkim = id => typeof id === 'string' && id.startsWith('skimboard-wave-');
  m.looseSkims = m.looseSkims.filter(it => !waveSkim(it.id));
  for (const {seat, player, progress} of run.players) {
    // An orphaned bike flag would spawn a replacement on the first tick.
    if (m.bikes.some(b => b.washed && b.rider === seat)) {
      player.bike = false;
      delete player.monowheel;
    }
    if (waveSkim(progress.skimId)) {
      delete progress.skimId;
      delete player.boat;
    }
    if (waveSkim(progress.skimCooldown?.id)) delete progress.skimCooldown;
  }
  m.bikes = m.bikes.filter(b => !b.washed);
}

function restore(room, run, returned, pausedMs) {
  const m = room.match;
  // Mode changes set up the current walls and the right loan rack. Restore
  // the tick first so all tick-relative deadlines keep their remaining time.
  m.tick = run.round.tick;
  const pilot = run.training && returned.get(run.training.seat);
  if (pilot) m.training = {...run.training, eye:pilot.eye, name:pilot.droneName || 'Drone'};
  if (run.mode) m.setStageScheme(run.mode === TRAINING && !pilot ? 'practice' : run.mode);
  Object.assign(m, pick(run.round, roundFields));
  if (m.slab?.ship && !m.waveDeliveries) discardWaveGear(m,run,pilot);
  if (!pilot) m.practiceDrone = m.trainingSpawn = null;
  if (!returned.has(m.winner)) m.winner = null;
  if (m.flower?.clearedBy) m.flower.clearedBy = m.flower.clearedBy.filter(i => returned.has(i));
  Object.assign(m.officePatrol, run.office);
  m.officePatrol.participants = m.officePatrol.participants.filter(i => returned.has(i));
  m.heads = run.heads;
  m.aimHeads();
  for (const {seat,player,progress} of run.players) {
    if (!returned.has(seat)) continue;
    const s = m.seats[seat] = {...pick(progress,progressFields), player};
    // Lifetime totals already include events before this process started.
    s.restoredCounts = [s.kills || 0, s.deaths || 0, 0];
    m.handover(seat);
  }
  // The ordinary flight file has no owners. Replace its projectiles once,
  // preserving credit only for people who actually came back.
  const projectile = p => returned.has(p.owner) ? p : {...p, owner:-1};
  m.rockets = run.rockets.map(projectile);
  m.bullets = run.bullets.filter(b => returned.has(b.owner) || !isFlowerGun(b.weaponId)).map(projectile);
  for (const {seat} of run.players) if (!returned.has(seat)) m.removeBowlBoard(seat);
  for (const bike of m.bikes) if (!returned.has(bike.rider)) bike.rider = -1;
  if (m.waveItems) m.onWaveItems?.(m.waveItems);
  // Only rebuild a loan for a returning borrower. A missing person's own
  // stowed item stays in its new build's ordinary rack.
  const loans = new Set(run.items.filter(it => returned.has(it.holder) && isFlowerGun(it.id)).map(it => it.id));
  if (loans.size) m.setFlowerGuns(run.flowerGuns.filter(g => loans.has(g.id)).map(houseSmg));
  const unclaimed = new Set(run.players.filter(p => !returned.has(p.seat) && p.stowed).map(p => p.stowed));
  const slots = run.items.filter(it => returned.has(it.holder) && it.stageSlot != null).map(it => it.stageSlot);
  m.stageChanged?.(slots);
  const loot=run.items.filter(it=>it.loot==='fire' && it.kind==='torch'
    ? /^obby-torch-\d+$/.test(it.id) && (it.holder<0 || returned.has(it.holder))
    : it.loot==='obby' && it.kind==='wings' &&
    /^obby-wings-\d+$/.test(it.id) && (it.wearer<0 || returned.has(it.wearer)));
  if (loot.length && m.stageScheme==='practice') m.setLoot(loot.map(it=>it.id));
  // A missing borrower leaves a spare in the back, never a second gun
  // on the same tray. Restore all other trays before filling any gaps.
  if (m.headsRound) for (const it of m.items.values()) if (it.stageSlot != null)
    Object.assign(it,{onHatch:false,awayUntil:Infinity,rackAt:null,y:-50});
  for (const saved of run.items) {
    const it = m.items.get(saved.id);
    if (!it || saved.kind !== it.kind || unclaimed.has(it.id)) continue;
    if (saved.holder >= 0 && !returned.has(saved.holder) || saved.wearer >= 0 && !returned.has(saved.wearer)) continue;
    Object.assign(it, pick(saved, itemFields));
    if (saved.awayUntil === null) it.awayUntil = Infinity;
    if (!returned.has(it.thrownBy)) it.thrownBy = -1;
  }
  if (m.headsRound) for (const it of m.items.values()) if (it.awayUntil === Infinity && it.stageSlot != null) m.deal(it);
  for (const {seat,stowed,waiting} of run.players) {
    const s = m.seats[seat];
    if (s && waiting) m.flowerWaiting.add(s);
    if (s && stowed) s.flowerStowed = m.items.get(stowed);
  }
  if (m.flower && !loans.size && !m.flowerWaiting.size && !m.flower.clearedBy) m.clearFlower();
  // Earlier releases could save overlapping runs. Preserve an existing
  // loadout first, then a climb, a valid pair and finally an open hatch.
  if (run.obby && run.mode === 'practice' && !m.flower) m.obby = Obby.restore(run.obby,m.seats,pausedMs);
  // A reservation follows its holder. A started bout needs the same pair.
  // A missing fighter cannot turn a running duel into a new reservation.
  const duel = run.duel, holders = duel?.holders;
  if (run.mode === 'practice' && (!m.bowlScheme || m.bowlScheme === 'soccer') &&
      Array.isArray(holders) && holders.length === 2 && holders[0] !== holders[1]) {
    const seats = holders.filter(i => i !== null);
    const waiting = duel.startedAt === null && seats.length === 1;
    const fighting = Number.isSafeInteger(duel.startedAt) && duel.startedAt >= 0 &&
      duel.startedAt <= m.tick && seats.length === 2;
    if ((waiting || fighting) && seats.every(i => returned.has(i) && m.seats[i].player.alive && !m.held(i))) {
      m.duel.holders = holders;
      m.duel.startedAt = duel.startedAt;
      m.duel.lastAction = Number.isSafeInteger(duel.lastAction) && duel.lastAction >= (duel.startedAt ?? 0) &&
        duel.lastAction <= m.tick ? duel.lastAction : m.tick;
      if (duel.kind==='rocket') {
        m.duel.kind='rocket';
        m.setLaunchers(holders);
        for (const seat of seats) {
          const gun = m.held(seat);
          const saved = run.items.find(it=>it.id===gun.id && it.holder===seat);
          if (saved) Object.assign(gun,pick(saved,['ammo','ready','issuedAt']));
        }
      } else if (fighting && Array.isArray(duel.moves) && duel.moves.length === 2 && duel.moves.every(move =>
        move === null || (Object.hasOwn(MOVES,move.name) && Number.isSafeInteger(move.at) &&
          move.at <= m.tick && move.at >= duel.startedAt))) m.duel.moves = duel.moves;
    }
  }
  m.rockets = m.rockets.filter(r=>!isLauncher(r.weaponId) || m.liveLauncher(r));
  if (run.ball) room.bowlBall?.restore(run.ball);
  else if (m.bowlScheme !== 'soccer') room.bowlBall?.reset();
  room.ballJoin = true;
  for (const [seat,member] of returned) {
    member.seat = seat;
    member.lastSeatInputAt = Date.now();
    delete member.onSpawn;
    if (member.drone) room.park(member);
  }
}

export class SchemeHandoff {
  constructor(directory, now = Date.now) {
    this.now = now;
    this.saved = new Map();
    if (!directory) return;
    this.directory = directory;
    this.path = join(directory,'scheme-handoff.json');
    try {
      if (statSync(this.path).size > maxBytes) { unlinkSync(this.path); return; }
      const file = readFileSync(this.path,'utf8');
      unlinkSync(this.path);
      const text = file.slice(65);
      if (checksum(text) !== file.slice(0,64)) return;
      const data = JSON.parse(text);
      if (data.format !== format) return;
      for (const [key,run] of data.rooms)
        if (typeof key === 'string' && this.fresh(run) && validRun(run)) this.saved.set(key,run);
    } catch (error) {
      if (error.code !== 'ENOENT') console.warn('[rax] ignoring invalid scheme handoff');
    }
  }
  fresh(run) {
    const age = this.now() - run?.at;
    return age >= 0 && age < lifetime;
  }
  pending() {
    for (const [key,run] of this.saved) {
      if (this.fresh(run)) return true;
      this.saved.delete(key);
    }
    return false;
  }
  keeping(member) {
    const room = member.room;
    if (!this.path || !member.ready) return false;
    const id = rejoinKey(member);
    if (!id) return false;
    if (room.handoff) return room.handoff.run.players.some(p => p.id === id);
    // Keep a prize through a restart without delaying updates while it is worn.
    return (playingScheme(room.match) || room.match.loot?.length>0) &&
      (member.seat >= 0 || room.parked.has(room.person(member)));
  }
  defer(room) {
    if (room.handoff && this.fresh(room.handoff.run)) this.saved.set(room.key,room.handoff.run);
  }
  // Called synchronously through JSON.stringify before the first socket
  // closes. A second quick update can pass on a still-unclaimed room.
  async save(rooms) {
    if (!this.path) return;
    const pending = new Map(this.saved);
    for (const [key,room] of rooms) {
      if (room.match.competitive) continue;
      const run = room.handoff?.run ?? capture(room,this.now());
      if (run) pending.set(key,run);
    }
    const active = [...pending].filter(([,run])=>this.fresh(run));
    if (!active.length) return;
    const text = JSON.stringify({format,rooms:active});
    if (Buffer.byteLength(text) + 65 > maxBytes) throw Error('scheme handoff too large');
    await mkdir(this.directory,{recursive:true});
    await writeFile(this.path+'.tmp',checksum(text)+'\n'+text,{mode:0o600});
    await rename(this.path+'.tmp',this.path);
  }
  open(room) {
    const run = this.saved.get(room.key);
    if (!run) return;
    this.saved.delete(room.key);
    if (!this.fresh(run) || run.arena !== !!room.match.arena ||
        (run.mode && !stageModes.includes(run.mode))) return;
    room.handoff = {run, until:Math.min(run.at + lifetime, this.now() + gather), claims:new Map()};
  }
  claim(member) {
    const pending = member.room.handoff;
    if (!pending || !member.ready) return false;
    const id = rejoinKey(member);
    const row = pending.run.players.find(p=>p.id === id);
    if (!row) return false;
    const other = pending.claims.get(row.seat);
    if (!other || !member.drone || other.drone) pending.claims.set(row.seat,member);
    return true;
  }
  // Don't simulate absent players, spend round time while authenticating,
  // or give a newcomer a returning player's score.
  waiting(room) {
    const pending = room.handoff;
    if (!pending) return false;
    const {run, claims, until} = pending;
    for (const [seat,member] of claims)
      if (!room.sessions.has(member.ws) || !member.ready ||
          rejoinKey(member) !== run.players.find(p=>p.seat === seat).id) claims.delete(seat);
    if (claims.size < run.players.length && this.now() < until) return true;
    delete room.handoff;
    if (claims.size) restore(room,run,claims,this.now()-run.at);
    room.assign();
    const restored = new Set();
    for (const [seat,member] of claims) {
      const player = room.match.seats[seat]?.player;
      if (!player || (member.seat !== seat && room.parked.get(room.person(member))?.seat !== seat)) continue;
      if (member.seat === seat)
        room.send(member.ws,{type:'arrival', seat, yaw:player.yaw, pitch:player.pitch});
      room.send(member.ws,{type:'scheme-resumed', tick:room.match.tick});
      restored.add(member);
    }
    for (const member of room.sessions.values())
      if (!restored.has(member)) room.send(member.ws,{type:'scheme-ready'});
    return false;
  }
}
