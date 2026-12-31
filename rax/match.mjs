import { bellNear, canRing } from './bell-grip.mjs';
import { approachingEntry, entryGrace, drop as sinkSeconds, falling, gate as shopGate } from './midlife.mjs';
import { POP_COST } from './pop.mjs';
import { SUNGLASSES_COST, lensFor } from './sunglasses.mjs';
import { TEE_COST, teeWorn } from './gib-t-product.mjs';
import {droneContact, damagedFlight} from './drone-parts.mjs';
import { CUT, cutBox, addBox, cutsDone, rebuilt, holeAt } from './cuts.mjs';
import { TRAINING, TRAINING_GUN, trainingOptions, trainingLoan, trainingWeapon } from './drone-training.mjs';
import { CHALK_COLORS, CHALK_METRES } from './bowl-chalk.mjs';
import { OfficePatrol } from './office-patrol.mjs';
import { revolverId, sidearmOf } from './battlefields.mjs';
import { BERETTA, berettaId, glances } from './beretta.mjs';
import { ICE_FALL, landingDamage } from './landing.mjs';
import { Trampoline, TOWER_TRAMPOLINE, BOWL_TRAMPOLINE, trampolineGeometry, trampolineHeight } from './trampoline.mjs';
import { TRAMP_BOWL, TRAMP_BED, inTrampBowl, trampFloor, trampBank } from './tramp-bowl.mjs';
import { SKATE } from './skateboard.mjs';
import { skateTip, skateWheelSpots, surfaceBank } from './skateboard-model.mjs';
import { cameraLenses, sprayEye } from './flyover.mjs';
import { wetSpray, PAINT_HALF, PAINT_SIZE, PAINT_SCALE, PAINT_TILE, keyOf } from './bowl-paint.mjs';
import { paintScale, RIM_SCALE } from './bowl-surface.mjs';
import { washNozzle, sprayShape } from './skate-bowl.mjs';
import { launchTicks, sprayFlight } from './spray-flight.mjs';

// Use ordinary tile edits so peers receive the exact displaced pigment, even
// when they have not loaded the source tile yet.
function washPaint(paint, p, point, nozzle) {
  const r = Math.hypot(point.x,point.z);
  const radius = nozzle.radius * Math.sqrt(Math.min(1, Math.max(0, point.pressure ?? 1)));
  if (!(radius > 0) || r > PAINT_HALF) return;
  const dx = point.x-p.x, dz = point.z-p.z, distance = Math.hypot(dx,dz);
  const shift = nozzle.push * PAINT_SCALE * paintScale(r) * radius / nozzle.radius;
  const du = Math.round(shift * (distance > .001 ? dx/distance : 0));
  const dv = Math.round(shift * (distance > .001 ? dz/distance : 1));
  const moved = [], mid = PAINT_SIZE/2, limit = (mid*RIM_SCALE)**2;
  let changed = false;
  paint.brush(point.x, point.z, radius, (u,v,x,z) => x*x+z*z <= radius*radius, (u,v) => {
    const id = keyOf(u,v), bytes = paint.tiles.get(id)?.bytes;
    const i = ((v & 31)*PAINT_TILE + (u & 31))*4;
    if (!bytes?.[i+3]) return;
    if (nozzle.push) {
      if ((u+du+.5-mid)**2 + (v+dv+.5-mid)**2 > limit) return;
      moved.push([u+du,v+dv,bytes[i]<<16 | bytes[i+1]<<8 | bytes[i+2],bytes[i+3]]);
    }
    // Register the edit before clearing RGBA so finish advances this tile's revision.
    paint.pixel(u,v,0,255);
    bytes.fill(0,i,i+4);
    changed = true;
  });
  // Read the whole footprint before depositing anything into overlapping pixels.
  for (const pixel of moved) paint.pixel(...pixel);
  if (changed) paint.finish();
}
import { BOWL_COURT, bowlHeight, bowlChalkPoint, BOWL_CHALK_REACH, SPRAY_REACH, SPRAY_INK, sprayInk, canRideAndPaint } from './skate-bowl.mjs';
import { GLASS, GLASS_HEAL, GLASS_SMASH, glassAt, glassNormal, glassPoint } from './glass.mjs';
import { tide, voyage, oilContact, WASH_AT, bowlLevel, bowlSurface, waterSurface, drainCurrent, drainStrength, DRAIN_RADIUS, boardWaterline, poolLean, matOpening, matCountdown, skylightRadius, SKYLIGHT } from './bowl-ship.mjs';
import { clock, skyOf, skyAt } from './sky.mjs';
import { WALK, walkTop } from './bowl-walk.mjs';
import { atFlower, atHeads, stoneEnabled } from './bank-stone.mjs';
import { popOut } from './jungle-door.mjs';
import { jungleSpawn, jungleGun, trailY } from './jungle.mjs';
import { JungleRun } from './jungle-run.mjs';
import { approachHatch, hatchPoint, spinHeads } from './heads-round.mjs';
import { Duel, saberFor, rival, launchers, isLauncher, ROCKET_SPEED, ROCKET_CLIP, ROCKET_SECONDS, rocketCooldown } from './raxette.mjs';
import { Obby, OBBY_BUTTON, WING_POP_TICKS, atObby, obbyWalls, spikeHit, wingDrop, wingPrize, torchPrize } from './obby.mjs';
import { WHEEL_BAYS, isRollerSkates, boardType, isRideBoard, wheelGrade } from './monowheel.mjs';
import { itemHand, nadePower, nadeLaunch, ITEM_GRAVITY, NADE_FUSE_SECONDS } from './nade-throw.mjs';
import {
  HZ, DRONE_RESPAWN_MS, SCHEME_LEAD, PAX_PULL_TICKS, FOCUSED_BOWL, HOLIDAY_BOWL, ICE_BOWL, TIMES_BOWL,
  DT,
  FRAG_LIMIT, KICK,
  MAX_PLAYERS,
  FIRE_COOLDOWN,
  spawn, spawnPoint,
  move, domeContact, surfaceSwimmer,
  direction,
  rayBox, airSprayPoint,
  wallDistance,
  bodyBox,
  along, clamp, eyeHeightOf, seatColor,
  surfaceHit,
  reflect,
  WORLD, STAGE,
  CFG,
  PLAIN_ROOF, inTowerOffice,
  stepLifts,
  cityBoxes,
 HORIZON, FALL_Y, skyEntry, sinkPhase, SWIM_TICKS, muzzleOf, muzzleAt, clearHand, actionRay, actionOrigin, eyeTurn, onSlab, overLedge, BARE_STAGE, EVENT_TICKS } from './world.mjs';
import { airAt } from './air.mjs';
import { RemoteRace } from './rc-cars.mjs';
import { Raxbear, catAt, FRIGHT } from './raxbear.mjs';
import { highBarWalls } from './high-bar.mjs';
import { CLEAN_PAD, pickupReach, schemeSwitchFor, schemeScreenRow, stageModes, reachesSchemeSwitch, tableNade, STAGE_CLOUD_BOTTOM, WAVE_PLATFORM_TICKS, wavePlatformTop, paintPlatformAt, platformPaintPoint, platformTopRay } from './stage-furniture.mjs';
import { command, commandActive, deviceBox, waveArt, bowlMovement } from './net.mjs';
import { burstBang } from './bang-nade.mjs';
import { SnowFight, SNOW_SCHEME } from './snowball.mjs';
import { Fireworks, fireworkSeason } from './fireworks.mjs';
import { fly, arrive, back, enter, onStart, FLIGHT } from './times.mjs';
import { Ribbons } from './ribbons.mjs';
import { holdRibbons } from './maypole.mjs';
import { BalloonDispenser, rayBalloon } from './balloons.mjs';
import { objectBoxes } from './objects.mjs';
import { RACK_RETURN_SECONDS, chalkFor, houseSmg, houseRox, waveSprays } from './armory.mjs';
import { NOODLE, waveNoodles, noodleReaches } from './noodle.mjs';
import { actorRay, bossCollider } from './boss-shape.mjs';
import { FIRE_RADIUS, FLOWER_GUN, FLOWER_KIND, drawFlowerNumber, fireballAt, fireDirections, flowerFoot, flowerFrame, flowerSize,
  flowerStage, flowerStats, flowerTargets, flowerWalls, inFlowerFoot, isFlowerGun, plantFlower, resetAt, strikeFlower, trackFlower } from './freaky-flower.mjs';
import { ENEMIES, bellStrike, bossFor, kiteStroke, waveOf, missionWave, missionBoss } from './enemies.mjs';
import { clearFootwork } from './footwork.mjs';
import { EMOTES, EMOTE_MOST } from './emotes.mjs';
import { WINGS, endWings, wingHit } from './wings.mjs';
import { bikeYaw, clearBikeTricks, mountTarget, jumpsOffBoard } from './bike.mjs';
import { BOP, DRONE, lands, landsOnDrone, arenaSpawn, drones, stepDrone } from './bop.mjs';
import { ROUND_SPEED, PICKUP, bodyRay, localRay, bodyLocal, NECK, bitePoint, biteReach, biteWindupMs, gunAim, catAim, lockDirection, sightDirection, cube, watcherBox, targetBox } from './hitboxes.mjs'; // 🔲 the sizes things are met at, kept where the debugging layer draws them from

// Input from a real network arrives late and in bursts. A batch carries the
// newest commands again so a dropped message costs nothing; the queue holds
// what a burst can bring; the grace is how long a silent player is held
// still and owed their time before the body runs on without them.
// 🔫 Rounds in a gun. The last one fired, it is dropped and breaks.
export const CLIP = 12;
// 🔫 A shotgun: the shot in one pull, how wide it is thrown (radians, either side of the aim), its shells, and the time before the next.
export const SCATTER = 7, SCATTER_SPREAD = 0.075, SCATTER_CLIP = 6, SCATTER_SECONDS = 0.8;
export const RAIL_CLIP = 4, RAIL_SECONDS = 1.2, RAIL_RANGE = 64;
// 🚀 A rox (armory.mjs): its rockets, the time before the next, and the part of its own blast its shooter is hurt by (a jump off one costs half).
export { ROCKET_CLIP, ROCKET_SECONDS };
export const ROCKET_SELF = 0.5, ROCKET_KNOCK = 20; // (its throw, metres a second at the burst's middle: any other blast's is 15)
const readyForFlower = p => p.alive && !p.skyEntry && !p.seaTicks && !p.frozen;
const clipOf = (it) => (sidearmOf(it.id)?.shots ?? (it.rocket ? ROCKET_CLIP : it.rail ? RAIL_CLIP : it.scatter ? SCATTER_CLIP : it.auto ? AUTO_CLIP : CLIP));
export const AUTO_CLIP = 32, AUTO_SECONDS = 0.09; // 🔫 an SMG's magazine, and the time between its rounds
const AUTO_TICKS = Math.round(HZ * AUTO_SECONDS);
// At most half a second of confirmed fire can wait for its normal world tick.
const AUTO_PENDING = Math.floor(HZ * 0.5 / AUTO_TICKS);
export const STAINS = 240; // 🩸 the most stains and marks a floor keeps
// 👹 A flying head: its size, its speed (and the fastest a late wave flies), how near it must come to bite, how far outside the room it comes from, the seconds between two of a wave and between waves, how many the first wave has less one, and how long a bitten body lies before it stands again.
export const HEAD = { r: ENEMIES.head.r, speed: 3.2, fastest: 7, bite: biteReach({}), from: 14, gap: 0.9, rest: 4, first: 1, down: 5, hp: 3, knock: 4, spring: 0.6 }; // (hp, knock, spring: the knocks a head can take, how hard it must meet a thing for one to count (m/s), and how much of that speed it comes back off with)
export const INPUT_BATCH = 12, INPUT_QUEUE = HORIZON, INPUT_GRACE = HORIZON;
// 🩸 Where on a body a round struck (gore.mjs takes it apart there): the
// head, an arm or leg by side, or the torso. Heights from the feet, as the
// body is drawn (view.mjs fighters): legs to 0.68, shoulders at 1.27, the
// head from 1.38; the arms hang 0.3 to either side.
export function hitZone(p, at) {
  return localHitZone(p,bodyLocal(p,at));
}
function localHitZone(p, at) {
  const feet = p.y - 1.7, h = at.y - feet;
  const yaw = (p.yaw * Math.PI) / 180, side = (at.x - p.x) * Math.cos(yaw) - (at.z - p.z) * Math.sin(yaw); // (+ is the body's left: direction(yaw + 90))
  const which = side >= 0 ? 'left' : 'right';
  if (h >= 1.38) return 'head';
  if (h < 0.68) return `leg-${which}`;
  if (h > 0.8 && Math.abs(side) > 0.22) return `arm-${which}`;
  return 'torso';
}

const TELEPORT_TOP = 400; // (metres: the highest a typed place may be)
const LINGER_MOST = 30 * HZ; // (ticks: the most a death is watched before the body stands anyway)

// A deck across the bank is level nose to tail. Gravity still turns it
// downhill, so it must keep stepping even at zero speed.
function onSkateBank(b, half) {
  if (!half || Math.abs(b.y - CFG.eyeHeight - bowlHeight(b.x, b.z, half)) > .02) return false;
  return wheelGrade(b.x, b.z, b.yaw, half) !== 0 || wheelGrade(b.x, b.z, b.yaw + 90, half) !== 0;
}

function coastingBoard(b, rider) {
  // Leave pending kicks and the rider's jump behind.
  const { speed = 0, roll = 0, slope, h, pipe, escape } = rider?.monowheel || {};
  return {
    alive: true, bike: true, riderless: true, onGround: rider?.onGround ?? true,
    x: b.x, y: b.y, z: b.z, yaw: b.yaw, pitch: 0, crouchT: 0,
    vx: rider?.vx ?? 0, vy: rider?.vy ?? 0, vz: rider?.vz ?? 0,
    monowheel: { type: 'skateboard', speed, roll, slope, h, pipe, escape },
  };
}

const floatDepth = item => item.kind === 'skimboard' ? 0 : item.noodle ? NOODLE.floats : item.kind === 'chalk' || item.loot ? .04 : .21;

// Stagger lanes so chalk and paint from consecutive waves can coexist.
// Even the outermost pair stays inside the handrail during arrival.
function rimDrop(cycle, slot) {
  const a = slot * Math.PI / 5 + .18 * Math.sin(cycle * 2.4 + slot * 4);
  const radius = WALK.inner + 1 + .35 * Math.cos(cycle + slot * 3);
  return {a, radius, x:Math.sin(a)*radius, z:Math.cos(a)*radius};
}

function bikeRow(b, tick) {
  // A slow current can move a loose deck just a few mm per tick.
  const looseDeck = b.rider < 0 && (b.washed || b.bowlSeat != null);
  const scale = looseDeck ? 1000 : 100;
  const round = v => Math.round(v * scale) / scale;
  const yaw = looseDeck ? Math.round(b.yaw * 10) / 10 : Math.round(b.yaw);
  const since = tick - b.lidAt;
  const row = [b.id, round(b.x), round(b.y), round(b.z), yaw, b.rider, since < 60 ? since : -1];
  if (b.rider >= 0 && b.from && since < 60) row.push(...b.from.map(round));
  // Only an empty rolling deck needs its own sound state. A rider's
  // speed and contact are already in the player snapshot.
  if (b.rider < 0 && b.coast) {
    const { speed, slope } = b.coast.monowheel;
    row.push({ speed: round(speed), slope: round(slope || 0), onGround: b.coast.onGround });
  }
  return row;
}

export class Match {
  constructor() {
    this.tick = 0;
    this.paintFlights = [];
    this.objects = [];
    this.adds = []; this.addsNow = []; // 🧱 (and boxes put in: cuts.mjs addBox)
    this.cuts = []; this.cutsNow = []; this.cutSeq = 0; // ✂️ (boxes of the room taken out while it runs: cuts.mjs)
    this.walls = [];
    this.waveSolids = [];
    this.officePatrol = new OfficePatrol();
    this.officeSolids = [];
    this.officeCover = [];
    this.bikes = []; // Boards and skates: { id, x, y, z, yaw, rider, vy, lidAt, home }
    this.bikeId = 0;
    this.open = null; // The sides that lead to a neighbour (world.mjs move).
    this.half = WORLD; // The room's half-width (world.mjs halfOf); the server sets it.
    this.phase = 'waiting';
    this.until = 0;
    this.winner = null;
    this.seats = Array(MAX_PLAYERS).fill(null);
    this.flowerWaiting = new Set();
    this.duel = new Duel(holders=>this.setLaunchers(holders));
    this.flowerGuns = [];
    this.loot = [];
    this.rockets = [];
    this.nadeEffects = [];
    this.events = [];
    this.eventId = 0;
    // Items: transient pose and physics for objects that can be picked up.
    this.items = new Map();
    this.waveDeliveries = true; // Each wave brings gear ashore. False keeps the tide without it.
    this.looseSkims = [];
    this.nextSkim = 0;
    this.wristMode = 'attached';
    this.bullets = [];
    // Chalk: strokes of points in the air, per seat; sent when they change.
    this.chalk = Array.from({ length: MAX_PLAYERS }, () => []);
    this.chalkDirty = false;
    this.chalking = Array(MAX_PLAYERS).fill(false);
    // New points since the last broadcast, [seat, stroke, x, y, z]; a seat
    // whose old points were trimmed or cleared is re-sent whole instead.
    this.chalkOps = [];
    this.chalkWhole = new Set();
    // 🍄 botbop's arena (setArena): its ledges, or null in any other room.
    this.arena = null;
    this.drones = [];
    // 🎯 Things built to be hit (a scarecrow, a dummy, a zombie): they
    // stand, take every hit and say how much (setObjects).
    this.targets = [];
    // 🚁 Those looking on from their drones, [{ eye, x, y, z }], set each
    // tick by the server: a round that meets one blows it up.
    this.watchers = [];
    this.offlineEyes = new Map();
    // 🛸 The devices out behind their bodies, [{ seat, x, y, z }], set each tick by the server (net.mjs devicePose): a round from anyone but its own body breaks one. Nothing else here reads them.
    this.devices = [];
    this.nearOpponent = false;
    this.zombies = []; // 🧟 the horde's walkers standing here, set each tick (horde.mjs inRoom)
    this.zombieKills = [];
    // 👹 Heads (stepHeads): on where `waves` is set. They fly in from outside the room in waves and make for the nearest body; a round ends one, and one that reaches a body ends the body, which comes apart.
    this.waves = false;
    this.jungle = null;
    // The drawings room still uses a finite sequence of waves.
    this.mission = null;
    this.missionDone = null;
    this.heads = [];
    this.practiceDrone = null;
    this.nextPracticeDrone = 0;
    this.training = null;
    this.trainingSpawn = null;
    this.trainingSupplyAt = null;
    this.wave = 0; // the wave now flying (0: none yet)
    this.headsOwed = 0; // still to come in this wave
    this.headAt = 0; // the tick the next one comes, or the next wave starts
    this.headId = 0;
    this.random = Math.random;
    // 🩸 Stains: the roof's own record of what was spilled on it, the same for everyone there. Each [x, z, size, shade]; the oldest go as new ones come (STAINS at the most). Told as they are made (a `stain` event) and whole now and then in the snapshot, so whoever comes later sees the floor as it is.
    this.openingWaveAt = null;
    this.now = Date.now;
    this.decalEpoch = 0;
    this.stains = [];
    this.stainsNew = false; // …and the ids a round has met, for the server to take off the horde
    // 🏙️ Instagib: a body a round meets comes apart, and comes back on the
    // tower's roof. The server says whether there is a roof to go to
    // (roofBound) and takes the seats queued here up to it after the tick.
    this.roofBound = false;
    this.toRoof = [];
    // 🎒 Carried-in things left lying long enough to go home (server.mjs takes them).
    this.goingHome = [];
    // 🔫 Guns that fired their last round, fell and broke: the server takes each out of the room (it is in what was removed, to be put back).
    this.broken = [];
    // ☠️ Bodies that died this tick, [{ seat, attacker }]: the server counts each against its handle (deaths.mjs).
    this.deaths = [];
    // 🌐 Rounds that flew out over an open side, for the room beside (server.mjs).
    this.outbound = [];
    // 🎯 Kills made here by rounds from other rooms, owed to their shooters there.
    this.credits = [];
    this.nameOf = null; // (seat → who fired, for a round that leaves: server.mjs sets it)
  }

  // 🍄 A side-on arena: bodies keep to one plane, the ledges are the map,
  // and play never stops for a countdown or a round.
  setArena(ledges) {
    this.clearDecals();
    this.arena = ledges;
    this.walls = ledges;
    this.drones = drones(ledges);
    this.phase = 'playing';
  }
  // A fresh body for a seat, set down where this room sets bodies down.
  // (`run`: the tower run of a body that was out on a wrong pad. It comes back with it, at the bottom of its floor.)
  fresh(seat, life = 1, run = null) {
    const p = spawn(seat, life, this.half);
    // A room with fixed things in it (the tower's car) says where bodies land.
    if (this.spawnAt) Object.assign(p, this.spawnAt(seat));
    if (this.stageScheme === 'flying-heads') Object.assign(p, this.waveSpawn(seat));
    if (this.stageScheme === 'tower-trampoline') this.liftOntoMat(p);
    if (this.times && run) return arrive({ ...p, times: back(run) }, null, run.n);
    return this.arena ? Object.assign(p, arenaSpawn(seat, life)) : p;
  }
  // Keep the eye and its stance across a restart. A new body gets fresh
  // health, velocity, inventory and input, even when its seat has changed.
  returnPose(p) {
    if (!p?.alive || p.skyEntry || p.fell || p.midlife || p.shut > 0 || p.sinkPitch != null ||
        this.arena || this.waves || this.jungle || this.training) return null;
    const {x, y, z, yaw, pitch} = p;
    if (![x,y,z,yaw,pitch].every(Number.isFinite)) return null;
    return {x, y, z, yaw, pitch, onGround:!!p.onGround, crouchT:p.crouchT || 0,
      ...(p.skylight && {skylightCycle:matCountdown(tide(this.now()/1000)).round}),
      ...(p.sitting && {sitting:true}), ...(p.proneT && {proneT:p.proneT, prone:!!p.prone})};
  }

  restorePose(s, saved) {
    if (!s?.player?.alive || !saved || this.arena || this.waves || this.jungle || this.training) return false;
    const {x, y, z, yaw, pitch} = saved;
    if (![x,y,z,yaw,pitch].every(Number.isFinite) || y <= FALL_Y) return false;
    const pose = {x, y, z, yaw, pitch, onGround:!!saved.onGround,
      crouchT:Number.isFinite(saved.crouchT) ? clamp(saved.crouchT,0,1) : 0};
    if (saved.sitting) pose.sitting = true;
    if (saved.proneT && Number.isFinite(saved.proneT)) {
      pose.proneT = clamp(saved.proneT,0,1);
      pose.prone = !!saved.prone;
    }
    // Use today's geometry, including cuts, ledges and built objects. A
    // removed stone can leave a lower floor under the same point.
    const walls = this.walls, slab = walls.find(b => b.slab);
    const height = eyeHeightOf(pose), feet = y - height;
    let floor = -Infinity;
    if (saved.skylightCycle!=null) {
      // A reconnect can keep a swim after the cloth returns, until the
      // next cover. Keep the ordinary solid and headroom checks below.
      const wash = tide(this.now()/1000);
      const limit = y>SKYLIGHT.ceiling ? SKYLIGHT.rim : SKYLIGHT.radius;
      if (!slab?.ship || this.trampoline?.geometry!==BOWL_TRAMPOLINE ||
          matOpening(wash.age)<1 || saved.skylightCycle!==matCountdown(wash).round || y>=height || pose.onGround ||
          Math.hypot(x,z)>limit-CFG.playerRadius+.001) return false;
      floor = SKYLIGHT.bottom;
      pose.skylight = pose.swimming = true;
    } else if (this.trampBowl && inTrampBowl(x,z)) {
      floor = trampFloor(voyage(this.now()/1000,this.focusedBowl,true)) + trampBank(x,z);
      // A saved rider may have been at the bottom of a compression.
      if (pose.onGround && feet >= floor-TRAMP_BED.pit-2*TRAMP_BOWL.heave) pose.y = floor+height;
    } else if (slab) {
      if (onSlab(slab,x,z)) floor = slab.round ? bowlHeight(x,z,slab.round) : 0;
      if (holeAt(slab,x,z,floor)) floor = -Infinity;
    } else {
      if (Math.max(Math.abs(x),Math.abs(z)) > this.half) return false;
      floor = walls.find(b=>b.water)?.bottom ?? 0;
    }
    const boxes = [...walls, ...objectBoxes(this.objects,this.tick/HZ)];
    for (const b of boxes) {
      if (b.slab || b.water || b.ceiling || b.walk === 'rail') continue;
      if (b.yMax <= feet + .02 && overLedge(b,pose)) floor = Math.max(floor,b.yMax);
    }
    if (!Number.isFinite(floor) || pose.y-height < floor - .32) return false;
    if (pose.onGround || feet < floor) pose.y = floor + height;
    // The body meets the rail's circle, not the square posts used by shots.
    if (this.walkway && pose.y >= WALK.y && pose.y - height <= WALK.y + WALK.rail &&
        Math.abs(Math.hypot(x,z) - WALK.railAt) < CFG.playerRadius - .001) return false;
    const bounds = bodyBox(pose);
    for (const b of boxes) {
      if (b.slab || b.water || b.platform || b.stair || b.walk === 'rail') continue;
      if (b.yMax > bounds.yMin + .001 && b.yMin < bounds.yMax - .001 &&
          b.xMax > bounds.xMin + .001 && b.xMin < bounds.xMax - .001 &&
          b.zMax > bounds.zMin + .001 && b.zMin < bounds.zMax - .001) return false;
    }
    Object.assign(s.player, pose, {vx:0, vy:0, vz:0});
    delete s.player.skyEntry;
    delete s.entryUntil;
    return true;
  }

  trialGuest(seat) { return !!this.seats[seat]?.trial; }

  shopper(seat, life) {
    const s = this.seats[seat];
    if (!s || s.trial || s.player.life !== life) return;
    if (this.shop ? s.player.alive : s.player.midlife?.phase === 'hall') return s;
  }

  buyPop(seat, life) {
    const s = this.shopper(seat, life);
    if (!s || s.pop || !(s.bops >= POP_COST)) return false;
    s.bops -= POP_COST;
    s.pop = true;
    return true;
  }

  buySunglasses(seat, life, lens) {
    const s = this.shopper(seat, life);
    if (!s || s.sunglasses || !lensFor(lens)?.opacity || !(s.bops >= SUNGLASSES_COST)) return false;
    s.bops -= SUNGLASSES_COST;
    s.sunglasses = lens;
    return true;
  }

  // An @handle tee, bought once with bops and put on.
  buyTee(seat, life, tee) {
    const s = this.shopper(seat, life);
    if (!s || !teeWorn(tee) || s.tees?.includes(tee) || !(s.bops >= TEE_COST)) return false;
    s.bops -= TEE_COST;
    s.tees = [...s.tees || [], tee];
    s.tee = tee;
    return true;
  }

  // Only the balance travels to the shop or across a handoff. Lifetime
  // stats count newly earned points on this visit, even after a purchase.
  earnBops(s, points) {
    s.bops = (s.bops || 0) + points;
    s.earnedBops = (s.earnedBops || 0) + points;
  }

  // 🔗 One more bop in the air: the k-th of a chain is worth k.
  chain(s) {
    s.combo = (s.combo || 0) + 1;
    s.pending = (s.pending || 0) + s.combo;
  }
  // 🍄 Whoever `s` is coming down on is bopped: the stomper bounces and
  // counts it. In the arena the bopped body is gone for a second; anywhere
  // else it only feels it.
  bop(s, input, before) {
    if (this.focusedBowl) return;
    if (this.shop) return;
    const a = s.player;
    // 🔗 Touching down ends the chain and banks what it earned; a body that
    // is bopped out of the air loses it.
    if (s.pending && (a.onGround || !a.alive)) {
      if (a.alive) {
        this.earnBops(s, s.pending);
        s.best = Math.max(s.best || 0, s.combo);
        this.emit('bank', { seat: a.seat, points: s.pending, combo: s.combo, count: s.bops });
      }
      s.pending = s.combo = 0;
    }
    // A pass under the bar is a swing, so it cannot earn a stomp or bounce.
    if (!a.alive || a.onGround || a.highBar) return;
    // A self bop pays one immediately, like a noodle. There is no victim,
    // head cooldown, combo multiplier or Raxball opponent to credit.
    if (before && a.flipBop && !before.flipBop) {
      const surface = a.flipBop;
      const points = this.trialGuest(a.seat) ? 0 : 1;
      if (points) this.earnBops(s, points);
      const y = surface === 'ceiling' ? a.y : a.y - eyeHeightOf(a) * (surface === 'floor' ? 1 : .5);
      this.emit('bop', {self:true, surface, attacker:a.seat, seq:a.footStartSeq, points,
        at:{x:a.x, y, z:a.z}});
      return;
    }
    // 🤖 A drone under the feet is a bop too.
    for (const d of this.drones) {
      if (!landsOnDrone(a, d)) continue;
      a.vy = BOP.bounce;
      a.onGround = false;
      const counted = !this.trialGuest(a.seat);
      if (counted) this.chain(s);
      d.alive = false;
      d.backAt = this.tick + DRONE.away;
      this.emit('bop', { drone: d.id, attacker: a.seat, combo: counted ? s.combo : 0, points: counted ? s.pending : 0, at: { x: d.x, y: d.y + DRONE.tall, z: 0 } });
      return;
    }
    for (const o of this.seats) {
      if (!o || o === s || this.tick < (o.bopRest || 0) || !lands(a, o.player)) continue;
      const q = o.player;
      // A live Raxball hit always clears the other player's recovery time.
      // In free play the same longer arc still requires holding jump.
      const counted = !this.trialGuest(a.seat) && !this.trialGuest(q.seat);
      const rally = counted && this.onPlayerBop?.(s, o);
      a.vy = !this.arena && (rally || (input.buttons & 1)) ? BOP.multiBounce : BOP.bounce;
      a.onGround = false;
      if (counted) this.chain(s);
      o.bopRest = this.tick + BOP.rest;
      this.emit('bop', { seat: q.seat, attacker: a.seat, combo: counted ? s.combo : 0, points: counted ? s.pending : 0, at: { x: q.x, y: q.y + 0.2, z: q.z } });
      if (this.arena) {
        q.alive = false;
        q.midlife = falling(this.tick);
        q.respawnAt = this.tick + HZ;
        o.pending = o.combo = 0; // bopped out of the air: the chain is lost
      }
      return;
    }
  }

  bowlChalk(p, at) {
    const tool = this.held(p.seat)?.kind;
    if (at.pressure === 0 || !p.alive || !this.stageScheme || (tool !== 'chalk' && tool !== 'spraypaint')) return null;
    if (!canRideAndPaint(p) || (tool === 'spraypaint' && !this.bowlPaint)) return null;
    const reach = tool === 'spraypaint' ? SPRAY_REACH : BOWL_CHALK_REACH;
    p = actionOrigin(p);
    if (at.air) {
      if (tool !== 'spraypaint') return null;
      // Allow a little movement since the input was sampled, then enforce reach.
      if (Math.hypot(at.x-p.x,at.y-p.y,at.z-p.z)>reach+.25) return null;
      const tip=airSprayPoint(p,at,this.half,[...this.walls,...objectBoxes(this.objects,this.tick/HZ)]);
      return tip && sprayShape(p,tip,at);
    }
    const x = Math.round(at.x * 100) / 100, z = Math.round(at.z * 100) / 100;
    const board=this.stageScheme === 'flying-heads' ? paintPlatformAt(this.walls,x,z,at.y,.18) : null;
    const walk = tool === 'spraypaint' && this.walkway ? WALK : null;
    const r = Math.hypot(x,z);
    const y = board ? board.yMax : walk && r > this.half ? walk.y : bowlHeight(x,z,this.half);
    if ((!board && r > (walk?.outer ?? this.half)) || Math.abs(y-at.y) > .15) return null;
    const dx=x-p.x, dy=y-p.y, dz=z-p.z, distance=Math.hypot(dx,dy,dz);
    if (distance < .01 || distance > reach) return null;
    const dir = {x:dx/distance, y:dy/distance, z:dz/distance};
    const point = board ? platformTopRay(this.walls,p,dir,reach) : bowlChalkPoint(p,dir,this.half,reach,walk);
    if (!point || Math.hypot(point.x-x,point.z-z) > .06) return null;
    const before = distance-.03;
    const boxes = [...this.walls, ...objectBoxes(this.objects,this.tick/HZ)];
    if (boxes.some(b => !b.slab && rayBox(p,dir,b,before) < before)) return null;
    const contact={x,y,z,...(at.pressure != null ? {pressure:at.pressure} : {}),...(board ? {platform:board.wavePlatform} : {})};
    return tool==='spraypaint' ? sprayShape(p,contact,at) : contact;
  }
  spray(can, p, point, seq = this.tick, washing = false) {
    if (!point || point.platform) { delete can.sprayTip; return; }
    this.scareCat(point, washing ? 'wash' : 'spray');
    p = actionOrigin(p);
    const nozzle = washing && washNozzle(can.id);
    const ink = nozzle ? nozzle.ink : sprayInk(can.sprayColor, seq);
    const hit = this.guestSessions && sprayEye(p,point,this.guestSessions(),
      i=>this.seats[i]?.player,this.now()/1000,this.half,this.offlineEyes);
    if (hit) {
      point=hit.tip;
      if (!nozzle && (can.lastLens!==hit.key || this.tick-can.lensAt>=HZ/5)) {
        this.emit('eye-paint',{key:hit.key,normal:hit.normal,ink});
        can.lastLens=hit.key;
        can.lensAt=this.tick;
      }
    }
    const last = can.sprayTip;
    const gap = last ? Math.hypot(last.x-point.x,last.y-point.y,last.z-point.z) : Infinity;
    // A release clears the tip immediately. Keep nearby samples joined
    // through a slow frame, but break after a stall or handoff.
    const join = gap < 1.5 && last.size===point.size && last.fan===point.fan && !!last.washing === !!nozzle && last.air === point.air && can.painter === p.seat && this.tick-can.tipAt < HZ;
    can.tipAt = this.tick;
    if (join && gap < .035 && this.tick-can.paintAt < HZ/18) return;
    const range = Math.hypot(p.x-point.x,p.y-point.y,p.z-point.z);
    if (point.air && !hit && !nozzle) {
      // At most fifteen launches per can per second, even if a packet
      // brings several commands. Released paint outlives the trigger.
      if (this.tick-can.arcAt < launchTicks) return;
      can.arcAt=this.tick;
      const arc=sprayFlight(p,point,this.half,[...this.walls,...objectBoxes(this.objects,this.tick/HZ)],this.walkway ? WALK : null,seq+p.seat);
      if (arc) {
        point={...point,arc};
        if (arc.paint) {
          const {x,y,z,seconds}=arc;
          this.paintFlights.push({tick:this.tick+Math.max(1,Math.ceil(seconds*HZ)),ink,seed:arc.seed,
            point:sprayShape(p,{x,y,z,pressure:(point.pressure ?? 1)*.65},point),
            distance:arc.distance});
        }
      }
    }
    if (!point.air && nozzle) washPaint(this.bowlPaint,p,point,nozzle);
    else if (!point.air) this.bowlPaint.spray(join ? last : null,point,ink,this.tick+p.seat,range,
      wetSpray(can,point,this.tick/HZ,join));
    if (!nozzle && !join) this.onAction?.('paint', {seat:p.seat, detail:'spraypaint'});
    can.painter = p.seat;
    can.sprayTip = {...point, ink, ...(nozzle ? {washing:true} : {})};
    can.paintAt = this.tick;
  }
  addChalk(seat, at, stick = null) {
    const p = this.seats[seat]?.player;
    if (!p || Math.hypot(at.x - p.x, at.y - p.y, at.z - p.z) > 9) return;
    const strokes = this.chalk[seat];
    const tail = strokes.at(-1)?.at(-1);
    const gap = this.stageScheme && tail && (tail.platform !== at.platform || tail.color !== stick?.chalkColor || Math.hypot(tail.x-at.x,tail.y-at.y,tail.z-at.z)>1);
    if (!this.chalking[seat] || !strokes.length || gap) strokes.push([]);
    const stroke = strokes[strokes.length - 1];
    const last = stroke[stroke.length - 1];
    if (last && Math.hypot(last.x - at.x, last.y - at.y, last.z - at.z) < 0.08) return;
    if (stick) {
      // One fresh stick covers 48 metres. A dab costs four centimetres;
      // staying on the same point or moving through the air costs nothing.
      const length = last ? Math.hypot(at.x-last.x, at.y-last.y, at.z-last.z) : .04;
      const left = stick.chalkLeft ?? 1, used = Math.min(length, left * CHALK_METRES);
      if (last && used < length) {
        const t = used / length, x = last.x + (at.x-last.x)*t, z = last.z + (at.z-last.z)*t;
        at = {...at, x, y:at.platform ? at.y : bowlHeight(x,z,this.half), z};
      }
      stick.chalkLeft = Math.max(0, left - used / CHALK_METRES);
      if (stick.chalkLeft <= 1e-8) {
        this.emit('dust', { at });
        Object.assign(stick, { chalkLeft:0, holder:-1, grab:null, x:stick.home.x, y:-50, z:stick.home.z,
          spin:0, vx:0, vy:0, vz:0, thrownBy:-1, lyingSince:0, awayUntil:waveArt(stick) ? Number.MAX_SAFE_INTEGER : this.tick+3*HZ });
        delete stick.chalkTip;
      }
    }
    const point = { x: Math.round(at.x * 100) / 100, y: Math.round(at.y * 100) / 100, z: Math.round(at.z * 100) / 100, ...(stick ? {color:stick.chalkColor ?? CHALK_COLORS[0]} : {}), ...(at.platform ? {platform:at.platform} : {}), ...(at.pressure != null ? {pressure:at.pressure} : {}) };
    const board = at.platform && this.walls.find(b=>b.wavePlatform===at.platform);
    const paint = board ? this.platformPaint : this.bowlPaint;
    if (this.stageScheme && paint) {
      const color = stick ? stick.chalkColor ?? CHALK_COLORS[0] : seatColor(seat);
      const elapsed = Math.max(1,this.tick-(stick?.paintAt ?? this.tick)) / HZ;
      const speed = last ? Math.hypot(point.x-last.x,point.y-last.y,point.z-last.z)/elapsed : 0;
      if (board) paint.chalk(last && platformPaintPoint(board,last.x,last.z),platformPaintPoint(board,point.x,point.z),color,seat,speed,point.pressure,last?.pressure);
      else paint.chalk(last,point,color,seat,speed,point.pressure,last?.pressure);
      if (stick) stick.paintAt=this.tick;
    }
    if (!last && stick) this.onAction?.('paint', {seat, detail:'chalk'});
    stroke.push(point);
    this.chalkOps.push([seat, strokes.length - 1, point.x, point.y, point.z, ...(stick ? [point.color, ...(point.platform ? [point.platform] : [])] : [])]);
    // Keep the newest 800 points per player.
    let total = strokes.reduce((n, s) => n + s.length, 0);
    while (total > 800 && strokes.length) {
      strokes[0].shift();
      if (!strokes[0].length) strokes.shift();
      total--;
      this.chalkWhole.add(seat);
    }
    this.chalkDirty = true;
  }

  clearChalk(seat) {
    this.chalk[seat] = [];
    this.chalkWhole.add(seat);
    this.chalkDirty = true;
  }
  // Walking through chalk dusts it (2026-11-03): every point within reach of
  // the body column goes, strokes split where they were cut. Returns the
  // points that fell.
  dustChalk(x, z, r = 0.5) {
    const fallen = [];
    this.chalk = this.chalk.map((strokes, seat) => {
      const out = [];
      let cut = false;
      for (const stroke of strokes) {
        let run = [];
        for (const p of stroke) {
          const near = Math.hypot(p.x - x, p.z - z) < r && p.y >= 0 && p.y < 2.2;
          if (near) {
            fallen.push(p);
            cut = true;
            if (run.length > 1) out.push(run);
            run = [];
          } else run.push(p);
        }
        if (run.length > 1) out.push(run);
      }
      if (cut) {
        this.chalkWhole.add(seat);
        this.chalkDirty = true;
      }
      return cut ? out : strokes;
    });
    return fallen;
  }

  cleanBowl({ wave = false } = {}) {
    this.paintFlights.length=0;
    if (wave) this.bowlPaint.weather();
    else this.bowlPaint.clear();
    for (const it of this.items.values()) delete it.sprayTip;
    this.chalk.forEach((strokes, seat) => {
      const kept = strokes.filter(stroke => stroke[0]?.platform);
      if (kept.length === strokes.length) return;
      this.chalk[seat] = kept;
      this.chalking[seat] = false;
      this.chalkWhole.add(seat);
      this.chalkDirty = true;
    });
  }

  // Raxball gets fresh cans every wave. Other courts alternate chalk and paint.
  washAshore(cycle, landed = this.now() / 1000) {
    if (this.focusedBowl) return;
    const chalk = !this.soccer && cycle % 2 === 0;
    const kind = chalk ? 'chalk' : 'spraypaint';
    // A player's can or chalk remains theirs while the stone has it.
    const kept = o => this.items.get(o.id)?.holder >= 0 || this.seats.some(s=>s?.flowerStowed?.id === o.id);
    const cargo = (this.waveItems || []).filter(o => !o.noodle && ((!this.soccer && o.item !== kind) || kept(o)));
    // 🍝 Two pool noodles ride in on every wave (noodle.mjs). One in a hand stays there.
    const noodles = (this.waveItems || []).filter(o => o.noodle && kept(o));
    const drops = [];
    // Replace only loose wave gear. Keep worn pairs and borrowed decks.
    this.bikes = this.bikes.filter(b => !b.washed || b.rider >= 0 || (!this.soccer && !chalk && !isRollerSkates(b)));
    const park = (kind, slot) => {
      const {a, radius, x, z} = rimDrop(cycle, slot);
      const id = `${kind}-wave-${cycle}`;
      const home = {x, z, y:walkTop(x,z) + CFG.eyeHeight, yaw:a*180/Math.PI + 90};
      this.bikes.push({id, ...home, home, rider:-1, vy:0, lidAt:-999, washed:true});
      drops.push({id, a, radius, lane:0, board:true});
    };
    if (this.soccer || (chalk && !this.count)) park('skateboard', 5);
    park('skates', 2);
    if (this.soccer) {
      // The skimboard needs swimming depth. Moor it beside the bank.
      const {a} = rimDrop(cycle, 9), radius = BOWL_COURT + 1.6;
      this.skim = {id:'skimboard-wave-' + cycle, kind:'skimboard', holder:-1,
        x:Math.sin(a)*radius, z:Math.cos(a)*radius, y:bowlLevel(WASH_AT), vx:0, vz:0, spin:0};
    }
    // Use the bowl's sunset and sunrise at the instant the wave landed,
    // even when the first tick after the wash comes late.
    const night = !skyAt(skyOf(clock(landed * 1000), this.weather?.rise, this.weather?.set)).day;
    const batch = chalk ? chalkFor(STAGE) : waveSprays(this.soccer ? 2*cycle : cycle, cargo, night);
    const start = chalk ? (cycle / 2 * 3) % batch.length : 0;
    for (const lane of [-1, 0, 1]) {
      const {a, radius, x, z} = rimDrop(cycle, (lane+1)*3 + (chalk ? 1 : 0));
      const id = `${chalk ? 'chalk' : 'spray'}-wave-${cycle}-${lane+1}`;
      cargo.push({...batch.at((start+lane+1) % batch.length), id, x, z});
      drops.push({id, a, radius, lane, board:false});
    }
    waveNoodles(cycle, noodles).forEach((noodle, k) => {
      const {a, radius, x, z} = rimDrop(cycle, (k ? 7 : 4) - (chalk ? 1 : 0)); // (the slots this wave's cans or chalk leave free)
      const id = `noodle-wave-${cycle}-${k}`;
      noodles.push({...noodle, id, x, z});
      drops.push({id, a, radius, lane:k ? 1 : -1, board:false});
    });
    cargo.push(...noodles);
    this.waveItems = cargo;
    this.onWaveItems?.(cargo);
    this.backwash = drops;
  }

  // One chance per wash. A worn drone stays with its owner, a loose one washes away.
  washWrist(seconds) {
    if (this.focusedBowl || this.wristMode !== 'pickup') return;
    const id='bowl-wrist';
    if (this.items.get(id)?.wearer >= 0) return;
    this.items.delete(id);
    this.washedWrist=null;
    if (this.random() >= .2) return;
    const {a,radius,x,z}=rimDrop(tide(seconds-WASH_AT).cycle, 8);
    this.washedWrist={id,item:'wrist',x,z};
    this.setObjects(this.tapeObjects);
    (this.backwash ??= []).push({id,a,radius,lane:0});
  }

  driftAshore(age) {
    if (this.skim) this.skim.y = Math.max(bowlLevel(WASH_AT + age), bowlHeight(this.skim.x, this.skim.z, this.half));
    if (!this.backwash) return;
    for (const {id, a, radius, lane, board} of this.backwash) {
      const item = board ? this.bikes.find(b => b.id === id) : this.items.get(id);
      if (!item || item.drifting === false) continue;
      if (item.rider >= 0 || item.holder >= 0 || item.wearer >= 0) { item.drifting = false; continue; }
      const t = clamp(age / (7 + lane*.45), 0, 1);
      const r = radius + (WALK.railAt-.6-radius)*(1-t)**2;
      const angle = a + (.08 + lane*.02)*Math.sin(Math.PI*t);
      const x = Math.sin(angle)*r, z = Math.cos(angle)*r;
      const lift = (1-t*t)*(.34 + .055*Math.sin(age*6 + lane));
      item.x = x;
      item.z = z;
      item.y = walkTop(x,z) + lift + (board ? CFG.eyeHeight : 0);
      if (board) item.yaw = item.home.yaw + 130*(1-t);
      item.drifting = t < 1;
    }
    if (age >= 7.45) this.backwash = null;
  }

  // Released decks coast on the water independently of incoming wave cargo.
  stepLooseSkims(course) {
    const wash = course.wash;
    this.looseSkims = this.looseSkims.filter(it => {
      if (it.offshore ? this.tick >= it.expires : !bowlLevel(wash.age)) return false;
      const x = it.x + it.vx*DT, z = it.z + it.vz*DT;
      if (it.offshore) {
        if (Math.hypot(x,z) > this.half || it.y < 0) {
          it.x = x;
          it.z = z;
        }
        it.y = waterSurface(course,it.x,it.z,it.y);
        it.vx *= .90;
        it.vz *= .90;
      } else {
        if (Number.isFinite(bowlSurface(wash,x,z))) {
          it.x = x;
          it.z = z;
        } else {
          it.vx = it.vz = 0;
        }
        const level = bowlSurface(wash,it.x,it.z);
        if (Number.isFinite(level)) it.y = level;
      }
      return true;
    });
  }

  // Resolve pickups and mounts first. Float the rest, then slow the spiral
  // at the grate so loose gear leaves the jumping surface clear.
  drainDrops(wash) {
    const age = wash.age, level = bowlLevel(age);
    if (!level) { this.skim = null; return; }
    const flow = drainStrength(age);
    const sweep = (item, board) => {
      // The incoming wave already sets the height as cargo clears the bank.
      if (item.drifting) return;
      const base = board ? CFG.eyeHeight : 0;
      // The pool stands higher on the low side of a rolling bowl.
      const y = item.y - base, top = level + poolLean(wash,item.x,item.z);
      if (y < -.5 || y > top + .1 || item.backAt || item.awayUntil ||
          bowlHeight(item.x,item.z,this.half) >= top) return;
      if (board) delete item.coast;
      else {
        item.vx *= .90;
        item.vz *= .90;
      }
      const current = drainCurrent(wash,item.x,item.z);
      if (current) {
        const r = Math.hypot(item.x,item.z);
        const dt = DT * clamp((r - DRAIN_RADIUS - (board ? .65 : .08))*3,0,1);
        // Decks parked on the bank have farther to travel than wave cargo.
        const pull = r > 4 ? (1-4/r)*flow*.12 : 0;
        item.x += (current.x - pull*item.x)*dt;
        item.z += (current.z - pull*item.z)*dt;
        if (board) item.yaw -= current.turn*dt*180/Math.PI;
      }
      const bed = bowlHeight(item.x,item.z,this.half);
      const water = board ? boardWaterline(wash,item.x,item.z) :
        bowlSurface(wash,item.x,item.z) - floatDepth(item);
      item.vy = 0;
      item.y = base + Math.max(bed,water);
    };
    for (const b of this.bikes) {
      if ((b.washed || b.bowlSeat != null) && b.rider < 0) sweep(b,true);
    }
    for (const skim of this.looseSkims) if (!skim.offshore) sweep(skim,false);
    const wrist=this.items.get('bowl-wrist');
    if (wrist?.wearer < 0) sweep(wrist,false);
    for (const {id} of this.loot) {
      const item=this.items.get(id);
      if (item?.holder<0 && !(item.wearer>=0) && item.popAt==null) sweep(item,false);
    }
    for (const {id} of this.waveItems || []) {
      const item = this.items.get(id);
      if (item && item.holder < 0) sweep(item,false);
    }
  }

  // What to send since last time: whole seats first, then point ops.
  takeChalk() {
    const whole = [...this.chalkWhole].map((seat) => ({ type: 'chalk', seat, strokes: this.chalk[seat] }));
    const ops = this.chalkOps.filter((op) => !this.chalkWhole.has(op[0]));
    this.chalkWhole.clear();
    this.chalkOps = [];
    this.chalkDirty = false;
    return ops.length ? [...whole, { type: 'chalk-ops', ops }] : whole;
  }

  // Solid objects collide; items are carried, thrown and run over instead.
  // The place's own solid boxes: a block's house walls.
  // ✂️ The walls are read with the cuts that have happened taken out of them (cuts.mjs carve), whoever set them.
  get walls() {
    const walls = this.cutsNow.length || this.addsNow.length ? rebuilt(this.wallsWhole, this.addsNow, this.cutsNow) : this.wallsWhole;
    const fixed = this.flower ? flowerWalls(walls,this.flower) : walls;
    return this.obby ? obbyWalls(fixed,this.obby,this.tick) : fixed;
  }
  set walls(boxes) { this.wallsWhole = boxes; }
  // The keeper's agent cordons a box off (`raw`: its middle and size, or its six sides): the room is warned for `warn` seconds, then it is cut. null when it is no fair box, or there are too many.
  cut(raw, warn = CUT.warn) {
    const c = this.cuts.length < CUT.most ? cutBox(raw, `c${++this.cutSeq}`, this.tick + Math.max(1, Math.round(Math.max(0, Math.min(120, warn)) * HZ))) : null;
    if (c) this.cuts = [...this.cuts, c];
    return c;
  }
  // 🧱 …or puts a box in: warned of the same way, then solid, with a top to stand on.
  add(raw, warn = CUT.warn) {
    const c = this.adds.length < CUT.most ? addBox(raw, `a${++this.cutSeq}`, this.tick + Math.max(1, Math.round(Math.max(0, Math.min(120, warn)) * HZ))) : null;
    if (c) this.adds = [...this.adds, c];
    return c;
  }
  // …and undoes one, a cut or an addition (or, with no id, all of them).
  uncut(id) {
    const before = this.cuts.length + this.adds.length;
    this.cuts = id == null ? [] : this.cuts.filter(c => c.id !== String(id));
    this.adds = id == null ? [] : this.adds.filter(c => c.id !== String(id));
    this.cutsNow = cutsDone(this.cuts, this.tick);
    this.addsNow = cutsDone(this.adds, this.tick);
    return before - this.cuts.length - this.adds.length;
  }
  setWalls(boxes = []) {
    this.walls = this.arena ? [...this.arena, ...boxes] : boxes;
    this.officeSolids = boxes.filter(b => b.office);
    this.officeCover = this.officeSolids.filter(b => b.office === 'wall' || b.office === 'furniture');
    this.waveSolids = boxes.filter(b => b.wavePlatform);
    // 🪞 The glass by the mat (glass.mjs): rounds meet it as they meet the block, and break it. Broken (`glassBrokenAt`: the tick it broke), it is out of the walls: nothing stops at an empty rim.
    // (It stands turned on the court, so its solid is a run of small boxes along it: glass.mjs glassBoxes.)
    this.glassBox = boxes.some(b => b.glass) ? boxes.filter(b => b.glass) : null;
    this.wholeWalls = this.wallsWhole;
    if (!this.glassBox) this.glassBrokenAt = null;
    else if (this.glassBrokenAt != null) this.walls = this.wholeWalls.filter(b => !b.glass);
    this.partitionCover = boxes.filter(b => b.glass || (b.ship && !b.slab && !b.platform) || (b.dive && !b.water));
    this.walkway = boxes.some(b => b.walk); // 🛤️ (the deck round the bowl's lip, bowl-walk.mjs)
    this.slab = boxes.find((b) => b.slab) || null; // 🧱 a platform's block (world.mjs slabOf): rounds meet it and nothing round it
    this.#syncTrampBowl();
  }
  // A preview can opt into a second hull. Changing modes alone never adds one.
  #syncTrampBowl() {
    if (this.enableSideBowl && this.slab?.ship && !this.slab.ice && !this.focusedBowl) {
      this.trampBowl ??= new Trampoline([], TRAMP_BED);
      this.trampY ??= trampFloor(voyage(this.now()/1000,false,true));
    } else {
      this.trampBowl = null;
      this.trampY = undefined;
    }
  }
  setObjects(list = []) {
    if (this.focusedBowl || this.stageScheme === 'tower-trampoline') list = list.filter(o => !o.item || (this.focusedBowl === ICE_BOWL && berettaId(o.id)));
    this.tapeObjects = list;
    // Scheme rewards live in the room's item snapshots, like the washed
    // wrist. Rebuilding the object list must never replace a worn pair.
    if (this.loot.length) list = list.concat(this.loot);
    if (this.wristMode === 'pickup' && this.washedWrist) list = [...list,this.washedWrist];
    this.objects = list.filter((o) => !o.item);
    // One box around each target's parts: what a round, a poke or a throw meets.
    this.targets = list.filter((o) => o.target && !o.item).map((o) => {
      const box = targetBox(o);
      if (!box) return null;
      const was = this.targets?.find((t) => t.id === o.id);
      return { id: o.id, box, total: was?.total || 0 };
    }).filter(Boolean);
    const ids = new Set();
    for (const o of list.filter((o) => o.item)) {
      ids.add(o.id);
      const it = this.items.get(o.id);
      const pigment = o.item === 'chalk' ? {chalkColor:o.chalkColor ?? CHALK_COLORS[0]}
        : o.item === 'spraypaint' ? {sprayColor:o.sprayColor ?? SPRAY_INK} : {};
      const shelf = this.headsRound && o.stageSlot != null ? o.shelf : o.stageSlot != null || (this.waves && o.item==='chalk') ? this.waveDeckHeight() : o.house ? o.shelf || 0 : 0;
      if (it?.kind==='chalk' && it.holder<0 && !it.awayUntil && it.x===it.home.x && it.z===it.home.z && Math.abs(it.y-it.shelf)<.08) it.y=shelf;
      if (it) Object.assign(it, { ...pigment, kind: o.item, noodle: !!o.noodle, rail: !!o.rail, rocket: !!o.rocket, auto: !!o.auto, scatter: !!o.scatter, effect: o.effect || null, home: { x: o.x, z: o.z }, shelf, house: !!o.house, carried: !!o.carried, stageSlot: o.stageSlot, twin: o.twin || null, muzzle: o.item === 'shoot' ? muzzleOf(o.geometry) : null });
      else
        this.items.set(o.id, {
          muzzle: o.item === 'shoot' ? muzzleOf(o.geometry) : null, ammo: o.item === 'shoot' ? clipOf(o) : 0, spent: false, noodle: !!o.noodle, rail: !!o.rail, rocket: !!o.rocket, auto: !!o.auto, scatter: !!o.scatter,
          ...pigment, id: o.id, kind: o.item, effect: o.effect || null, home: { x: o.x, z: o.z }, house: !!o.house, carried: !!o.carried, stageSlot: o.stageSlot, twin: o.twin || null, fuseAt: 0, awayUntil: o.trainingLoan ? Number.MAX_SAFE_INTEGER : 0,
          x: o.x, y: o.trainingLoan ? -50 : shelf, z: o.z, shelf,
          vx: 0, vy: 0, vz: 0, spin: 0, holder: -1, thrownBy: -1, cool: {}, ready: 0,
          ...(o.item === 'wings' ? { wearer: -1, hp: WINGS.hp } : {}),
          ...(this.loot.includes(o) && {loot:o.item==='torch' ? 'fire' : 'obby'}),
          ...(o.item === 'wrist' ? { wearer:-1 } : {}),
          ...(o.item === 'phones' ? { wearer: -1, tint: o.tint || 1 } : {}), // 🎧
        });
    }
    for (const id of this.items.keys()) if (!ids.has(id)) this.items.delete(id);
    this.jungle?.equip(this);
    this.survival?.rack(this);
    for (const it of this.items.values()) if (it.twin && !it.dealt) this.deal(it);
  }

  // 🎲 Guns may share one slot (armory.mjs `twin`: the stage's pistol, SMG and shotgun) and one of them lies there at a time.
  // Each time the one that was out comes back, it is any of them again, evenly; the others wait out of sight.
  deal(it, wait = 0) {
    const all = this.headsRound && it.stageSlot != null
      ? [...this.items.values()].filter(gun => gun.stageSlot === it.stageSlot && gun.twin)
      : [it, ...[].concat(it.twin).map((id) => this.items.get(id)).filter(Boolean)];
    if (all.length < 2) return;
    const rank = (gun) => gun.rail ? 3 : gun.scatter ? 2 : gun.auto ? 1 : 0;
    all.sort((a, b) => rank(a) - rank(b));
    const rest = { vx: 0, vy: 0, vz: 0, spin: 0, holder: -1, thrownBy: -1, lyingSince: 0, spent: false, dealt: true };
    if (this.headsRound && it.stageSlot != null) {
      // Keep one gun out front. Only draw from the spares, never a weapon
      // already in someone's hand, on its way there or loose on the deck.
      for (const gun of all) if (!gun.dealt || (gun === it && gun.holder < 0))
        Object.assign(gun,rest,{onHatch:false,awayUntil:Infinity,rackAt:null,y:-50});
      if (all.some(gun => gun.onHatch)) return;
      const spares = all.filter(gun => gun.awayUntil === Infinity && gun.holder < 0);
      if (!spares.length) return;
      const next = spares[Math.min(spares.length-1, Math.floor(this.random()*spares.length))];
      Object.assign(next, hatchPoint(it.stageSlot,0), {onHatch:true, rackAt:this.tick+wait,
        awayUntil:wait ? this.tick+wait : 0, ammo:clipOf(next), ready:0, cool:{}});
      return;
    }
    const out = all[Math.min(all.length - 1, Math.floor(this.random() * all.length))];
    for (const bench of all) if (bench !== out) Object.assign(bench, rest, { x: bench.home.x, y: -50, z: bench.home.z, awayUntil: Infinity, rackAt: null });
    Object.assign(out, rest, { x: out.home.x, y: (out.shelf || 0) - 1, z: out.home.z, rackAt: this.tick + wait, awayUntil: wait ? this.tick + wait : 0, ammo: clipOf(out) });
  }

  ballBodies() {
    return this.seats.filter(s => s?.player.alive && !s.trial &&
      (!this.bowlBall?.active || this.bowlBall.playing(s))).map(s => {
      const p = s.player, steps = s.ballSteps;
      const end = steps?.at(-1);
      // A room change or a respawn can replace the body between the two clocks.
      if (!end || end.life !== p.life || end.x !== p.x || end.y !== p.y || end.z !== p.z) return p;
      return { ...p, kickSteps: steps };
    });
  }

  held(seat) {
    const blade = saberFor(this.duel,seat);
    if (blade) return blade;
    for (const it of this.items.values()) if (it.holder === seat) return it;
    return null;
  }
  // 🦋 The bag on a body's back (wings.mjs): apart from the hand, so a body holds a gun and wears wings at once. 🎧 And a pair of headphones on its head (phones.mjs), one of each kind a body. (`kind`: which; none, either.)
  hasWrist(seat) {
    return !this.trialGuest(seat) && !!this.seats[seat]?.player.alive && (this.wristMode === 'attached' ||
      (this.wristMode === 'pickup' && !!this.worn(seat, 'wrist')));
  }
  worn(seat, kind) {
    for (const it of this.items.values()) if (it.wearer === seat && seat >= 0 && (!kind || it.kind === kind)) return it;
    return null;
  }
  // …let go off the back (or off the head), a little behind and up. The body's wings, or its loudness, go with it.
  unwear(it, p) {
    const head = it.kind === 'phones';
    const {origin, dir:f} = actionRay(p, head ? .2 : .6, 0);
    Object.assign(it, { wearer: -1, x: origin.x - f.x * 0.4, y: Math.max(0.05, origin.y - f.y * .4), z: origin.z - f.z * 0.4,
      vx: -f.x * 1.5 + (p.vx || 0) * 0.5, vy: 1 - f.y * 1.5, vz: -f.z * 1.5 + (p.vz || 0) * 0.5, spin: 0 });
    it.cool[p.seat] = this.tick + HZ;
    if (head) { delete p.phones; delete p.loud; }
    else if (it.kind === 'wrist') {
      delete p.raxRadio;
      delete p.paxPull;
      delete p.tabFit;
      it.droppedBy = p.seat;
    }
    else if (it.kind === 'wings') { delete p.wings; endWings(p); }
  }
  // …and shot: a round through the wings, or a blast by them, takes a hit off them. At none the bag is ruined: worn, dropped or picked up again, it neither flaps nor glides (until it goes back to its place on the roof and is mended).
  tearWings(q, attacker, at, n = 1) {
    const it = this.worn(q.seat, 'wings');
    if (!(it?.hp > 0)) return;
    it.hp = Math.max(0, it.hp - n);
    q.wings = it.hp;
    this.emit('wingtear', { seat: q.seat, attacker, hp: it.hp, at: { x: at.x, y: at.y, z: at.z } });
  }

  // The hand: a little right of and ahead of the eye, below it.
  hand(p) {
    return itemHand(p);
  }

  release(it, p, speed, lift, f = actionRay(p).dir) {
    if (isLauncher(it.id)) return this.duel.leave(p.seat);
    if (isFlowerGun(it.id)) return this.returnFlowerGun(it);
    const h = clearHand(p, this.hand(p), this.slab);
    const seat = this.seats[p.seat];
    if (seat?.autoFire?.gun === it) delete seat.autoFire;
    if (it.kind === 'spraypaint') delete it.sprayTip;
    Object.assign(it, {
      holder: -1,
      x: h.x, y: Math.max(0.05, h.y), z: h.z,
      vx: f.x * speed + (p.vx || 0) * 0.5,
      vy: f.y * speed + lift,
      vz: f.z * speed + (p.vz || 0) * 0.5,
      spin: speed ? 9 : 0,
    });
    it.cool[p.seat] = this.tick + HZ; // no instant re-pickup
  }

  throwItem(it, p, c) {
    const hand = this.hand(p), {origin, dir:facing} = actionRay(p), speed = 17;
    const target = c.lock?.startsWith('flower:') ? this.flowerTarget(c.lock) :
      c.lock?.startsWith('head:') && this.headTarget(c.lock.slice(5));
    const locked = target && this.lockAim(c.lock, origin, facing, hand, speed);
    const aim = locked || sightDirection(c.sight, hand) || this.aimFrom(origin, facing, hand);
    const point = locked ? target : c.sight;
    const travel = point ? Math.hypot(point.x-hand.x, point.y-hand.y, point.z-hand.z) / speed : 0;
    const lift = travel ? Math.min(8, ITEM_GRAVITY * (travel + DT) / 2) : 2;
    this.release(it, p, speed, lift, aim);
    it.spent = it.kind === 'shoot' && it.ammo === 0;
    it.thrownBy = p.seat;
    if (it.kind==='shoot' && this.stageScheme==='practice') {
      it.schemeThrower=this.trainerEyeOf?.(p.seat);
      it.schemeEligible=!!this.mayTrain?.(p.seat);
      it.schemeContact=false;
    }
    this.emit('throw', { seat:p.seat, item:it.id });
  }

  inOffice(p) {
    return !!(this.stageScheme && this.slab?.towerOffice && inTowerOffice(p));
  }
  officeFighting(p) {
    return p?.alive && this.officePatrol.phase === 'active' && this.inOffice(p);
  }
  officePlayers() {
    return this.seats.flatMap(s => s?.player.alive && this.inOffice(s.player) ? [s.player] : []);
  }
  updateOffice() {
    const players = this.officePlayers();
    this.officePatrol.occupy(players, this.tick, (type, fields) => this.emit(type, fields));
    return players;
  }
  // Pose once per tick, invalidating on a hit so a second shot can pass
  // through the gap left by the first, including within a shotgun blast.
  flowerParts() {
    if (!this.flower) return [];
    if (this.flowerPose?.tick !== this.tick || this.flowerPose.state !== this.flower)
      this.flowerPose = { tick:this.tick, state:this.flower, parts:flowerTargets(this.flower, this.tick/HZ) };
    return this.flowerPose.parts;
  }
  flowerTarget(id) {
    return this.flowerParts().find(part => part.exposed && part.id === id);
  }
  creatureTargets(from, owner) {
    if (this.survival) return this.survival.foes;
    if (this.inOffice(from)) return this.officeFighting(this.seats[owner]?.player) ? this.officePatrol.soldiers : [];
    const actors = this.practiceDrone ? [...this.zombies, this.practiceDrone] : this.zombies;
    return this.flower ? actors.concat(this.flowerParts()) : actors;
  }

  get gunSafe() {
    if (this.phase === 'countdown' || this.phase === 'finished') return true;
    if (this.stageScheme === TRAINING) return !this.training || !['approach','resupply','giving','positioning','attack','rebuild'].includes(this.training.phase);
    if (this.stageScheme === 'practice' && this.items.get(TRAINING_GUN)?.shelf === 0) return true;
    if (BARE_STAGE && this.stageScheme === 'practice' && this.items.has('house-smg-stage')) return false;
    if (this.balloons || this.jungle || this.slab?.fieldKey) return false;
    if (this.waves) return !this.heads.length;
    return !this.nearOpponent && !this.zombies.length && !this.drones.some(d => d.alive) &&
      this.seats.filter(s => s?.player.alive).length < 2;
  }
  // 🪞 Whether a body has the glass by the mat in its sights (glass.mjs), whole, within 60 m: the glass is there to be shot at, so on it, alone, the safety is off.
  aimsAtGlass(p) {
    if (!p?.alive || !this.glassBox || this.glassBrokenAt != null) return false;
    const {origin, dir} = actionRay(p);
    return this.glassBox.some(b => rayBox(origin, dir, b, 60) < 60);
  }
  gunSafeFor(seat) {
    if (berettaId(this.held(seat)?.id)) return this.phase === 'countdown' || this.phase === 'finished'; // (there is always a cat to shoot at)
    if (this.flower && isFlowerGun(this.held(seat)?.id)) return flowerStage(this.flower) === 'down';
    if (this.aimsAtGlass(this.seats[seat]?.player) && this.phase !== 'countdown' && this.phase !== 'finished') return false;
    return this.gunSafe || (!!this.training && this.training.seat!==seat);
  }
  safetyClick(s) {
    if (this.tick < (s.nextSafetyClick || 0)) return;
    s.nextSafetyClick = this.tick + Math.ceil(HZ / 3);
    this.emit('safety', { seat: s.player.seat });
  }
  // A bitten runner or the winner at the chest lands by the palm.
  popFromJungle(seat) {
    const s=this.seats[seat], p=s?.player;
    if (this.focusedBowl || !p?.alive || !this.slab?.ship || s.popped || this.tick-s.joinedAt>6*HZ) return false;
    s.popped=true;
    const at=popOut();
    delete p.skyEntry;
    Object.assign(p,{...at,y:at.y+eyeHeightOf(p),vx:0,vy:0,vz:0,onGround:true});
    return true;
  }
  // A window opens beside the south wall. Only issue the gun that would
  // have been picked up at this seat's own spawn if it is still on its rack.
  takeFieldKit(seat) {
    const p=this.seats[seat]?.player;
    if (!this.slab?.fieldKey || !p?.alive || this.held(seat) || this.trialGuest(seat)) return;
    for (const it of this.items.values()) {
      if (!it.house || it.kind!=='shoot' || it.awayUntil>this.tick || it.holder>=0 ||
          it.spent || it.cool[seat]>this.tick || Math.hypot(it.vx,it.vy,it.vz)>=PICKUP.slow ||
          Math.abs(it.home.x-p.x)>.01 || Math.abs(it.home.z-p.z)>.01 ||
          Math.abs(it.y-(p.y-CFG.eyeHeight))>=PICKUP.under || Math.hypot(it.x-p.x,it.z-p.z)>=PICKUP.reach) continue;
      it.holder=seat;
      it.thrownBy=-1;
      this.emit('pickup',{seat,item:it.id});
      return;
    }
  }
  startJungle(award) {
    this.spawnAt = jungleSpawn;
    this.jungle = new JungleRun(SCATTER_CLIP, award);
    this.jungle.equip(this);
  }
  startMission(mission) {
    this.mission = mission;
    this.missionDone = null;
    this.waves = true;
  }
  waveDeckHeight() {
    return !BARE_STAGE && this.stageScheme === 'flying-heads' ? wavePlatformTop(this.wave, this.tick - this.waveChangedAt) : 0;
  }
  waveSpawn(seat) {
    const y = this.waveDeckHeight() + CFG.eyeHeight;
    if (this.headsRound) return {...approachHatch(seat), y, onGround:true, vx:0, vy:0, vz:0};
    return { x: (seat % 4 - 1.5) * 1.15, y, z: -3 + Math.floor(seat / 4) * 1.15,
      yaw: 0, pitch: 0, onGround: true, vx: 0, vy: 0, vz: 0 };
  }
  // 📍 A body sent to a place in its own room, by coordinates typed at the prompt. Not in a game,
  // nor with something holding the body, nor into a solid or under the floor (restorePose).
  teleport(seat, point) {
    const s = this.seats[seat], p = s?.player;
    if (this.competitive || (this.bowlScheme && this.bowlScheme !== SNOW_SCHEME) || s?.grab ||
        p?.rcDrive || p?.highBar || p?.balloon || p?.skylight) return false;
    const pose = this.returnPose(p);
    if (!pose || !point || ![point.x, point.y, point.z].every(Number.isFinite) || point.y > TELEPORT_TOP) return false;
    const { x, y, z } = point;
    if (!this.restorePose(s, { yaw: pose.yaw, pitch: pose.pitch, x, y, z, onGround: false })) return false;
    p.sitting = p.prone = false;
    p.proneT = p.crouchT = 0;
    s.pending = s.combo = 0; // (a chain is made by jumping)
    return true;
  }
  liftOntoMat(p) {
    if (!p.alive || this.inOffice(p) || Math.hypot(p.x,p.z) > TOWER_TRAMPOLINE.half) return;
    const top = trampolineHeight(this.trampoline,p.x,p.z,TOWER_TRAMPOLINE) + eyeHeightOf(p);
    if (p.y < top) Object.assign(p,{y:top,vy:0,onGround:true});
  }
  // A closed court uses the marble plane, also for projectiles, snapshots
  // and flight files. Reopen with a fresh bed, never a suspended bounce.
  lockBowlMat(closed) {
    if (closed || this.focusedBowl) {
      if (this.trampoline?.geometry === BOWL_TRAMPOLINE) this.trampoline = null;
    } else if (BARE_STAGE && this.stageScheme === 'practice' && !this.trampoline) {
      this.trampoline = new Trampoline([],BOWL_TRAMPOLINE);
    }
  }
  // Focus is a room setting, never a running game. Keep the clock, bodies,
  // cuts, paint and earned scores. Invalidate presses on both transitions.
  // `on` is false, true, or 'holiday' (world.mjs bowlFocused): focus with a snowball fight in it.
  focusedBowl = false;
  snowFight = null;
  // 🎆 The New Year's rockets and batteries on the bowl's walkway (fireworks.mjs): there for as long as the bowl is and the season lasts.
  fireworks = new Fireworks();
  get fireworksHere() { return !!this.slab?.ship && this.focusedBowl !== ICE_BOWL && fireworkSeason(this.now()); }
  ribbons = null; // 🪢 the maypole's, where there is one (ribbons.mjs)
  // ✖️ Times Tower (times.mjs) stands on the ice. A body walks the ice as it does anywhere; from the start tramp
  // on it is in the tower, flown by the tower's own step from a seed of its own, until it is down on the ice again.
  times = false;
  timesSeed() { return Math.floor(this.random() * 0x7fffffff) + 1; }
  // 💥 A wrong pad is a gib pad (times.mjs FLIGHT.out): the body comes apart on it and is out, watched from overhead.
  wrongPad(s) {
    const p = s.player;
    this.damage(p.seat, p.health, -1);
    if (p.alive) return;
    delete p.midlife; // (no passage through the air: it comes back in the tower, where its run stands)
    p.gibbed = true;
    p.vx = p.vy = p.vz = 0;
    p.respawnAt = this.tick + Math.round(FLIGHT.out * HZ);
    s.combatRespawn = true; // (it comes back here, even on a host with a roof to go to)
    s.last = {};
    const feet = p.y - eyeHeightOf(p);
    this.emit('gib', { seat: p.seat, attacker: -1, kind: 'blast', zone: 'legs', at: { x: p.x, y: feet + .9, z: p.z }, hit: { x: p.x, y: feet + .1, z: p.z }, dir: { x: 0, y: 1, z: 0 } });
  }
  setTimes(on) {
    if (this.times === !!on) return;
    this.times = !!on;
    for (const s of this.seats) if (s?.player) {
      if (!on && s.player.times) {
        delete s.player.times;
        if (s.player.alive) Object.assign(s.player, spawnPoint(s.player.seat, this.half), { y: CFG.eyeHeight, vx: 0, vy: 0, vz: 0, onGround: true });
      }
    }
    this.bowlTurn++;
  }
  setFocusedBowl(on) {
    if (this.focusedBowl === on) return;
    // Bring riders home before removing the floor under them.
    if (on && this.trampBowl) for (const s of this.seats) {
      const p = s?.player;
      if (!p?.alive || !inTrampBowl(p.x,p.z) || p.seaTicks) continue;
      Object.assign(p, spawnPoint(p.seat, this.half), { y: eyeHeightOf(p), vx: 0, vy: 0, vz: 0, onGround: true });
    }
    // 🧊 The ground itself changes with the ice: whoever is far out is put back in the middle.
    if (on === ICE_BOWL || this.focusedBowl === ICE_BOWL) for (const s of this.seats) if (s?.player?.alive) {
      const p = s.player;
      if (Math.hypot(p.x, p.z) > 9) Object.assign(p, spawnPoint(p.seat, this.half));
      Object.assign(p, { y: Math.max(p.y, CFG.eyeHeight), vx: 0, vy: 0, vz: 0 });
    }
    this.focusedBowl = on;
    this.#syncTrampBowl();
    this.snowFight = on === HOLIDAY_BOWL ? new SnowFight() : null;
    this.ribbons = on === HOLIDAY_BOWL ? new Ribbons() : null;
    for (const s of this.seats) if (s) {
      delete s.snow;
      delete s.snowball;
      delete s.player?.ribbon;
      delete s.player?.ribbonNear;
      delete s.player?.ribbonCooldown;
      delete s.player?.pole;
      delete s.player?.poleCooldown;
    }
    this.#clearRace();
    this.bowlTurn++;
    this.#occupied = false;
    if (!on) {
      this.lockBowlMat(false);
      this.stageChanged?.();
      this.syncBowl();
      return;
    }
    this.bowlBall?.reset();
    this.setStageScheme('practice', null, true);
    this.bikes.length = this.looseSkims.length = this.paintFlights.length = 0;
    this.skim = this.washedWrist = this.backwash = null;
    this.waveItems = [];
    this.onWaveItems?.([]);
    this.setObjects(this.tapeObjects);
    for (const s of this.seats) if (s) {
      const p = s.player;
      // A skater or a climber rejoins ordinary movement at the same spot.
      if (p.bike) { p.bike = false; delete p.monowheel; clearBikeTricks(p); }
      if (p.boat) { delete p.boat; p.swimming = true; }
      if (p.wings !== undefined) { delete p.wings; endWings(p); }
      for (const key of ['bell','phones','loud','obbyRide','obbyGrip','punchL','punchR','kickTick','raxRadio','paxPull','tabFit'])
        delete p[key];
      for (const key of ['skimId','skimCooldown','autoFire','trainingResult','flowerStowed','bopRest'])
        delete s[key];
      s.pending = s.combo = 0;
      s.queue = s.queue.map(c => bowlMovement(c));
      s.last = bowlMovement(s.last);
      p.wrist = this.hasWrist(p.seat);
    }
  }
  // Racing is free play. A stone takes the whole court immediately, even
  // while a second player is still on the way to the rack.
  #clearRace() {
    if (!this.rc) return;
    for (const seat of this.rc.owners.keys()) this.rc.release(seat,true);
    this.rc=null;
  }
  remoteControl(seat,action,id,turn) {
    const s=this.seats[seat];
    if (!s || this.syncBowl() || !this.rc || turn!==this.bowlTurn || !Number.isInteger(id) ||
        s.grab || this.held(seat)) return false;
    return this.rc.control(s,action,id,voyage(this.now()/1000,this.focusedBowl));
  }
  // The live games own the court. A lone saber reserves the rack for a
  // second player. Results, saved scores and flower retries are not games.
  get bowlScheme() {
    if (this.stageScheme && this.stageScheme !== 'practice') return this.stageScheme;
    if (this.snowFight) return SNOW_SCHEME; // ❄️ (whoever joins is in it)
    if (this.flower) return 'flower';
    if (this.obby || this.loot.some(o => this.items.get(o.id)?.popAt != null)) return 'obby';
    if (this.duel.holders.some(id => id != null)) return this.duel.kind;
    if (this.bowlBall?.active) return 'soccer';
    return null;
  }
  canPlay(stone) {
    return !this.focusedBowl && stoneEnabled(this.bowlScheme, stone);
  }
  get catHere() {
    // Raxbear is retired from all bowl modes.
    return false;
  }
  // A turn includes the idle approach and the run it starts. Two players
  // can draw sabers together. A delayed press from that turn cannot start
  // a fresh run after the last player drops out, even within the same tick.
  bowlTurn = 0;
  #occupied = false;
  // 🪞 (What a rewind cannot read from outside: replica.mjs REWIND.)
  [Symbol.for('rax.rewind')]() { const occupied = this.#occupied; return () => { this.#occupied = occupied; }; }
  syncBowl() {
    const active = this.bowlScheme;
    if (this.#occupied && !active) this.bowlTurn++;
    this.#occupied = !!active;
    if (!this.enableRC || active || this.focusedBowl || this.competitive || !this.slab?.ship || this.stageScheme!=='practice') this.#clearRace();
    else this.rc ??= new RemoteRace(voyage(this.now()/1000,this.focusedBowl));
    return active;
  }
  pressStone(stone, seat, turn) {
    if (this.focusedBowl || (this.trialGuest(seat) && stone !== 'obby')) return false;
    const active = this.syncBowl();
    if (this.stageScheme !== 'practice' || !this.seats[seat] ||
        (turn !== undefined && turn !== this.bowlTurn) || !stoneEnabled(active, stone)) return false;
    // Validate and mutate synchronously, before accepting another event.
    const started = stone === 'saber' || stone === 'rocket' ? this.duel.take(this, seat, stone)
      : stone === 'flower' ? this.pressFlower(seat)
      : stone === 'flying-heads' ? this.#pressHeads(seat)
      : stone === 'obby' ? this.pressObby(seat)
      : stone === 'soccer' && this.bowlBall?.open(this.seats[seat].player);
    if (!started) return false;
    this.onAction?.(active ? 'join' : 'start', {seat, detail:stone});
    this.#clearRace();
    this.headsResult = null;
    if (this.duel.result) this.duel.reset();
    this.#occupied = true;
    if (active !== 'flower') this.onStone?.(stone);
    return true;
  }
  #pressHeads(seat) {
    const s = this.seats[seat];
    if (!this.slab?.ship || !atHeads(s.player) || this.held(seat) || s.grab) return false;
    this.setStageScheme('flying-heads', spinHeads(this.tick, this.random));
    return true;
  }
  setStageScheme(mode, round = null, reset = false) {
    if (!stageModes.includes(mode) || (this.stageScheme === mode && !reset) ||
        (this.focusedBowl && mode !== 'practice')) return;
    // A forced stage change (including restoration) must also close a
    // suspended shot so it cannot reappear on returning to practice.
    if (mode !== 'practice') this.bowlBall?.reset();
    this.duel.reset();
    this.stageScheme = mode;
    this.headsRound = round;
    this.headsResult = null;
    this.obby = null;
    if (this.loot.length) this.setLoot([]);
    this.clearFlower();
    this.practiceDrone = null;
    this.nextPracticeDrone = 0;
    this.trainingSpawn = null;
    this.trainingSupplyAt = null;
    if (mode !== TRAINING) this.training = null;
    const towerMat = mode === 'tower-trampoline';
    if (this.waves) this.clearWaveState();
    const mat = trampolineGeometry(mode,BARE_STAGE);
    this.trampoline = this.focusedBowl || mode === 'flying-heads' || !mat ? null : new Trampoline([],mat); // 🤸 (on the bare roof it is the mat sunk in the bowl's court: trampoline.mjs BOWL_TRAMPOLINE)
    this.chalking.fill(false);
    this.waves = mode === 'flying-heads';
    if (mode !== 'practice') {
      this.skim = null;
      this.looseSkims.length = 0;
      for (const s of this.seats) if (s) {
        delete s.skimId;
        delete s.skimCooldown;
      }
    }
    if (mode !== TRAINING && (mode !== 'practice' || this.soccer)) this.bikes.length = 0;
    this.waveChangedAt = this.tick;
    for (const s of this.seats.filter(Boolean)) {
      const balloon = this.balloons?.balls.find(b => b.id === s.player.balloon);
      if (balloon) this.balloons.release(s.player, balloon);
      surfaceSwimmer(s.player);
      if (!this.trampBowl || !inTrampBowl(s.player.x,s.player.z)) {
        delete s.player.trampoline;
        delete s.player.trampolineBeat;
      }
      delete s.player.balloonVault;
      delete s.drawNade;
      delete s.grab;
      if (this.inOffice(s.player)) continue;
      if (towerMat && s.player.wings !== undefined) { delete s.player.wings; endWings(s.player); }
      if ((this.waves || towerMat) && s.player.alive) {
        if (s.player.bike) { s.player.bike = false; delete s.player.monowheel; clearBikeTricks(s.player); }
        if (this.waves) Object.assign(s.player, this.waveSpawn(s.player.seat));
        else this.liftOntoMat(s.player);
      }
    }
    this.balloons = mode === 'practice' && !BARE_STAGE ? new BalloonDispenser() : null; // 🪨 (no balloons on the bare roof)
    if (towerMat) this.setObjects(this.tapeObjects || []);
    this.nadeEffects = [];
    this.bullets = this.bullets.filter(b => this.inOffice(b));
    this.rockets = this.rockets.filter(r => this.inOffice(r));
    this.zombies = this.zombies.filter(z => !z.head);
    if (this.waves) {
      this.clearDecals();
      this.openingWaveAt = this.tick + SCHEME_LEAD;
    }
    this.stageChanged?.();
    if (this.slab?.ship) this.syncBowl();
    if (mode === 'practice' || mode === TRAINING) {
      this.seats.forEach((s, seat) => { if (s) this.parkBowlBoard(seat); });
      this.parkBikes();
    }
  }
  // The first press arms the court. Later presses let one person join
  // or come back in without disturbing anyone else.
  pressFlower(seat) {
    const s = this.seats[seat], p = s?.player;
    if (s?.trial || !this.slab?.ship || this.stageScheme !== 'practice' || !this.canPlay('flower') || !atFlower(p) ||
        this.held(seat) || s.grab || (this.flower && flowerStage(this.flower) === 'down')) return false;
    const book = this.flowerBook?.(seat);
    if (!this.flower) {
      const number = drawFlowerNumber(book?.progress, this.lastFlower, this.flowerRandom);
      this.flower = plantFlower(this.tick/HZ, number);
      this.lastFlower = number;
      for (const other of this.seats)
        if (other && !other.trial && !saberFor(this.duel,other.player.seat)) this.flowerWaiting.add(other);
    } else this.flowerWaiting.add(s);
    this.lendFlowerGuns();
    this.fightFlower(seat, book);
    return true;
  }
  // Everyone can get a loan. Only pressing the stone or landing a hit
  // starts a personal attempt. Keep the account off the public player.
  fightFlower(seat, book) {
    this.seats[seat].flowerFought = book?.id || true;
    book?.record(this.flower.number, false);
  }
  lendFlowerGuns() {
    // A player still arriving from the sky or respawning gets their turn
    // on landing. Keep the seat object so a replacement never inherits it.
    const ready = [...this.flowerWaiting].filter(s=>readyForFlower(s.player));
    if (!ready.length) return;
    const guns = [];
    for (const {player:p} of ready) {
      const id = FLOWER_GUN + p.seat;
      if (!this.items.has(id)) guns.push(houseSmg({id,x:p.x,z:p.z}));
    }
    // Rebuild and broadcast the room's models once, even for a full court.
    if (guns.length) this.setFlowerGuns(this.flowerGuns.concat(guns));
    for (const s of ready) {
      this.flowerWaiting.delete(s);
      const p = s.player, seat = p.seat, held = this.held(seat);
      if (held) {
        s.flowerStowed = held;
        this.release(held,p,0,0);
        Object.assign(held,{awayUntil:Infinity,y:-50});
        delete s.drawNade;
        this.chalking[seat] = false;
      }
      Object.assign(this.items.get(FLOWER_GUN+seat),this.hand(p),{holder:seat,awayUntil:0,justGrabbed:true,issuedAt:this.tick});
    }
  }
  setFlowerGuns(guns) {
    if (!guns.length) {
      this.flowerWaiting.clear();
      for (const gun of this.flowerGuns) {
        const it = this.items.get(gun.id);
        if (it?.holder >= 0) this.returnFlowerGun(it);
      }
    }
    this.flowerGuns = guns;
    this.setBowlGuns(guns);
  }
  // Only the active game can lend weapons. Rebuild the models for every
  // viewer, but the server alone assigns hands, ammo and fire times.
  setBowlGuns(guns) {
    if (this.onBowlGuns) this.onBowlGuns(guns);
    else this.setObjects((this.tapeObjects || []).filter(o => !isFlowerGun(o.id) && !isLauncher(o.id)).concat(guns));
  }
  setLaunchers(holders) {
    const guns = [];
    holders.forEach((seat,i)=>{
      if (seat==null) return;
      const {x,z}=this.seats[seat].player;
      guns.push(houseRox({id:launchers[i],x,z}));
    });
    if (!guns.length) this.rockets = this.rockets.filter(r=>!isLauncher(r.weaponId));
    this.setBowlGuns(guns);
    holders.forEach((seat,i)=>{
      if (seat==null) return;
      const gun=this.items.get(launchers[i]);
      gun.issuedAt ??= this.tick;
      Object.assign(gun,this.hand(this.seats[seat].player),{holder:seat});
    });
  }
  rocketStart(holders) {
    // A practice shot must never reach a new opponent. Both players
    // start the countdown with a full clip and a fresh trigger.
    this.rockets = this.rockets.filter(r=>!isLauncher(r.weaponId));
    // A rocket crosses the space between hands at the panel in under a
    // tenth of a second. Give each player half a second to dodge instead.
    const {wash}=voyage(this.now()/1000);
    holders.forEach((seat,i)=>{
      const p=clearFootwork(this.seats[seat].player);
      const x=i ? 7.5 : -7.5, z=0;
      Object.assign(p,{x,z,y:Math.max(eyeHeightOf(p),bowlSurface(wash,x,z)+.48),
        yaw:i ? 270 : 90,pitch:0,vx:0,vy:0,vz:0,onGround:!p.swimming,sitting:false});
      Object.assign(this.held(seat),this.hand(p),{ammo:ROCKET_CLIP,ready:this.tick+SCHEME_LEAD,shotAt:null});
    });
  }
  liveLauncher(r) {
    const gun = this.items.get(r.weaponId);
    return this.duel.kind==='rocket' && this.duel.fighting(r.owner) && gun?.holder===r.owner &&
      r.born >= (this.duel.startedAt==null ? gun.issuedAt : this.duel.startedAt+SCHEME_LEAD);
  }
  returnFlowerGun(it) {
    const seat = it.holder, s = this.seats[seat];
    // Keep its model until the run ends, but never leave a pickup on the court.
    Object.assign(it,{holder:-1,awayUntil:Number.MAX_SAFE_INTEGER,y:-50});
    if (!s) return;
    delete s.autoFire;
    delete s.flowerFought;
    const held = s.flowerStowed;
    delete s.flowerStowed;
    if (held && this.items.get(held.id) === held) {
      Object.assign(held,this.hand(s.player),{holder:seat,awayUntil:0,justGrabbed:true,vx:0,vy:0,vz:0});
      if (!s.player.alive) this.release(held,s.player,0,0);
    }
  }
  clearFlower() {
    if (!this.flower) return;
    this.flower = this.flowerPose = null;
    this.bullets = this.bullets.filter(b => !isFlowerGun(b.weaponId));
    if (this.flowerGuns.length) this.setFlowerGuns([]);
  }
  flowerPlayers() {
    // Only the stone's borrowers participate. A skater can pass through
    // either line of fire without stopping a shot or taking damage.
    const players = [];
    this.seats.forEach((s,seat) => {
      const p = s?.player;
      if (p && readyForFlower(p) && this.items.get(FLOWER_GUN+seat)?.holder === seat) players.push(p);
    });
    return players;
  }
  stepFlower(waterLevel=0) {
    if (flowerStage(this.flower) === 'down') return;
    const now = this.tick/HZ, players=this.flowerPlayers(), last=this.flower;
    this.flower = trackFlower(last,players,now,DT,waterLevel);
    const {charge,ball,older} = this.flower;
    if (charge && charge !== last.charge) this.emit('flowercharge', {seat:charge.seat,windup:charge.windup});
    if (!ball && !older) return;
    if (this.flower===last) this.flower={...last};
    if (older) {
      const live=older.map(shot=>this.stepFlowerVolley(shot,players,now)).filter(Boolean);
      if (live.length) this.flower.older=live;
      else delete this.flower.older;
    }
    if (ball && ball!==last.ball) {
      this.emit('flowerspit', {seat:ball.seat,at:fireballAt(ball,now)});
    } else if (ball) {
      const live=this.stepFlowerVolley(ball,players,now);
      if (live) this.flower.ball=live;
      else delete this.flower.ball;
    }
    if (!players.some(p=>p.alive)) this.clearFlower();
  }
  stepFlowerVolley(ball,players,now) {
    // Sweep each seed separately. A close-range fan can hit each player
    // once, even where all three paths still overlap at the mouth.
    const live=[], struck=[...(ball.struck || [])], radius=ball.radius??FIRE_RADIUS;
    for (const dir of fireDirections(ball)) {
      const from=fireballAt(ball,now-DT,dir), step=ball.speed*DT;
      const surface=surfaceHit(from,dir,step,this.objects,now,this.half,this.open,this.slab,this.roundSolids(from),this.trampY);
      let distance=surface?.t ?? Infinity, victim;
      for (const p of players) {
        if (!p.alive || struck.includes(p.seat)) continue;
        const d = bodyRay(from,dir,p,step,this.tick,radius);
        if (d<distance) { distance=d; victim=p; }
      }
      if (!Number.isFinite(distance) && now-ball.at<2.35) { live.push(dir); continue; }
      this.emit('flowerpop',{at:along(from,dir,Math.min(distance,step))});
      if (!victim) continue;
      struck.push(victim.seat);
      this.hit(victim,-1,flowerStats(this.flower).damage,dir,3.5,FLOWER_KIND);
      if (!victim.alive) this.returnFlowerGun(this.items.get(FLOWER_GUN+victim.seat));
    }
    if (live.length===1+(ball.flanks?.length || 0)) return ball;
    if (live.length) return {...ball,dir:live[0],flanks:live.slice(1),struck};
  }
  pressObby(seat) {
    const p=this.seats[seat]?.player, song=atObby(p,'fire') ? 'fire' : 'imab';
    if (this.focusedBowl || this.bowlScheme || !this.slab?.ship || this.stageScheme !== 'practice' ||
        !atObby(p,song)) return false;
    this.obby = new Obby(this.tick,this.now(),song);
    return true;
  }
  setLoot(ids) {
    const {x,z}=OBBY_BUTTON;
    this.loot=ids.map(id=>({id,x,z,item:id.startsWith('obby-torch-') ? 'torch' : 'wings'}));
    this.setObjects(this.tapeObjects);
  }
  popWings() {
    if (this.focusedBowl) return;
    const id='obby-wings-'+this.tick;
    this.setLoot([...this.loot.map(o=>o.id),id]);
    Object.assign(this.items.get(id),{popAt:this.tick,y:OBBY_BUTTON.y});
  }
  takeWings(seat) {
    if (this.focusedBowl || this.trialGuest(seat)) return false;
    const p=this.seats[seat]?.player, it=wingPrize(this.items.values(),p);
    if (!it || this.worn(seat,'wings')) return false;
    it.wearer=seat;
    it.lyingSince=0;
    p.wings=it.hp;
    this.emit('pickup',{seat,item:it.id});
    return true;
  }
  lightTorch(seat) {
    if (this.focusedBowl) return;
    const p=this.seats[seat]?.player, held=this.held(seat);
    if (!p?.alive || held?.kind==='torch') return;
    const id='obby-torch-'+this.tick;
    this.setLoot([...this.loot.map(o=>o.id),id]);
    const torch=this.items.get(id);
    Object.assign(torch,this.hand(p));
    // Guests can win the ride and light. Ordinary pickup still requires a handle.
    if (held) this.release(held,p,0,0);
    torch.holder=seat;
    this.emit('pickup',{seat,item:id});
  }
  takeTorch(seat) {
    if (this.focusedBowl || this.trialGuest(seat) || this.held(seat)) return false;
    const p=this.seats[seat]?.player, it=torchPrize(this.items.values(),p);
    if (!it || this.tick<(it.cool[seat] || 0)) return false;
    Object.assign(it,this.hand(p),{holder:seat,lyingSince:0,spin:0,thrownBy:-1,vx:0,vy:0,vz:0});
    this.emit('pickup',{seat,item:it.id});
    return true;
  }
  stepLoot(it) {
    if (it.wearer>=0 || it.holder>=0) return false;
    if (it.popAt!=null) {
      const age=this.tick-it.popAt, {flight:t,spit}=wingDrop(age);
      const {x,y,z,bearing}=OBBY_BUTTON;
      if (spit) this.emit('wings-pop',{at:{x,y,z}});
      it.x=x-5.2*t*Math.sin(bearing);
      it.z=z-5.2*t*Math.cos(bearing);
      // Launch above the full pool and settle on the current waterline.
      const surface=bowlSurface(voyage(this.now()/1000).wash,it.x,it.z);
      const floor=Math.max(0,surface-floatDepth(it));
      it.y=y+(floor-y)*t+14*t*(1-t);
      if (age<WING_POP_TICKS) return true;
      delete it.popAt;
    }
    if (!it.lyingSince) it.lyingSince=this.tick;
    if (this.tick-it.lyingSince<30*HZ) return false;
    this.emit('dust',{at:{x:it.x,y:it.y,z:it.z}});
    this.setLoot(this.loot.filter(o=>o.id!==it.id).map(o=>o.id));
    return true;
  }
  useItem(s, c) {
    const p = s.player,
      it = this.held(p.seat);
    if ((this.focusedBowl && this.focusedBowl !== ICE_BOWL) || p.remote!=null || p.highBar) return;
    // 🧊 On the ice there is one gun, and one cat.
    if (this.focusedBowl && !berettaId(it?.id)) {
      if (c.use && !c.repeatUse && !it && p.alive && !s.grab) this.strokeCat(p);
      return;
    }
    if (this.duel.holders.includes(p.seat)) return this.duel.use(this,p,c);
    if (!p.alive || (c.punch && it && !c.drop)) return;
    // 🎐 Empty hands at a bell on the bowl's rail take its cord (bell-grip.mjs): one hand to a bell.
    if (c.use && !c.repeatUse && !c.drop && !it && !p.bell && !s.grab && this.slab?.ship && canRing(p)) {
      const n = bellNear(p);
      if (n >= 0 && !this.seats.some(o => o?.player.alive && o.player.bell?.n === n)) {
        p.bell = {n, pull:0, age:0};
        p.sitting = false;
        this.emit('pickup', { seat: p.seat, bell: n }); // (heard and grinned at as any thing taken in hand is)
        return;
      }
    }
    // 🐻 An empty hand near Raxbear strokes her. Whether she lets it is up to her (raxbear.mjs pet).
    if (c.use && !c.repeatUse && !c.drop && !it && !p.bell && !s.grab && this.cat && this.catHere) {
      if (this.strokeCat(p)) return;
    }
    // 🎆 An empty hand at a fuse lights it (fireworks.mjs). A bell's cord or Raxbear, if nearer the hand, has it first.
    if (c.use && !c.repeatUse && !c.drop && !it && p.alive && p.remote == null && !p.bell && !s.grab && this.fireworksHere && this.fireworks.light(this, p, actionRay(p).dir)) return;
    if (!this.competitive && this.stageScheme && c.use && !c.repeatUse && !c.drop && !p.bike) {
      const {origin, dir:f} = actionRay(p);
      const mode = c.stageScheme ?? (this.stageScheme === 'practice' ? 'flying-heads' : null);
      const panelAvailable = BARE_STAGE
        ? this.stageScheme === 'practice' && c.stageScheme === 'flying-heads'
        : this.stageScheme !== TRAINING;
      if (mode && mode !== TRAINING && panelAvailable &&
          !(this.stageScheme === 'practice' && this.bowlScheme) && reachesSchemeSwitch(origin, f, this.stageScheme, BARE_STAGE)) {
        const panel = schemeSwitchFor(this.stageScheme,BARE_STAGE);
        if (c.stageScheme && schemeScreenRow(panel,origin,f)?.mode !== mode) return;
        const limit = (panel.z + panel.face - origin.z) / f.z;
        const boxes = [...this.walls, ...objectBoxes(this.objects, this.tick / HZ)];
        if (!boxes.some(b => b.fixture !== 'schemeSwitch' && rayBox(origin, f, b, limit) < limit)) {
          const changed = this.stageScheme !== mode;
          this.setStageScheme(mode);
          if (changed && mode !== 'practice' && this.stageScheme === mode)
            this.onAction?.('start', {seat:p.seat, detail:mode});
          return;
        }
      }
    }
    // A selection that arrived after the player or panel moved is spent here.
    if (c.stageScheme !== undefined) return;
    if (c.drop) {
      if (revolverId(it?.id)) {
        if (!it.reloadUntil && it.ammo<clipOf(it)) this.reloadSidearm(it);
        return;
      }
      if (isFlowerGun(it?.id)) return this.returnFlowerGun(it);
      // 🦋 (X drops the gun first, then the bag: 2026-12-03, @jeffrey: "if you have a gun and a bag you drop the gun first, then the bag"; 🎧 the headphones last)
      const bag = !it && (this.worn(p.seat, 'wings') || this.worn(p.seat, 'phones') || this.worn(p.seat, 'wrist'));
      if (bag?.kind === 'wrist' && (!c.use || p.paxPull)) {
        delete p.tabFit;
        p.paxPull ||= 1;
        return;
      }
      const thrown = it || bag;
      if (thrown && !this.jungle && (c.use || (this.waves && it?.kind === 'shoot'))) {
        if (bag) this.unwear(bag, p);
        return this.throwItem(thrown, p, c);
      }
      if (it) this.release(it, p, 1.5, 1);
      else if (bag) this.unwear(bag, p);
      if (it || bag) this.emit('drop', { seat: p.seat, item: (it || bag).id });
      return;
    }
    if (!it) {
      if ((this.balloons || this.waves) && c.use && !c.drop && !c.repeatUse) this.reachForItem(s, true);
      if (c.kick && !c.repeatUse && !s.grab && !p.bike && !p.monowheel && !p.balloon &&
          this.tick - (p.kickTick ?? -Infinity) >= Math.ceil(HZ * KICK.duration)) {
        p.sitting = false;
        p.kickTick = this.tick;
        p.kickSide = s.lastKickSide === -1 ? 1 : -1;
        s.lastKickSide = p.kickSide;
        const {x,y,z} = actionOrigin(p,.65);
        this.emit('kick', {seat:p.seat, side:p.kickSide, at:{x,y,z}});
      }
      if (c.punch && !s.grab && !p.bike && !p.monowheel && !p.balloon && !c.repeatUse) {
        for (const [bit, key] of [[1, 'punchL'], [2, 'punchR']]) {
          if (!(c.punch & bit) || this.tick - (p[key] ?? -Infinity) < Math.ceil(HZ * .36)) continue;
          p[key] = this.tick;
          const {x,y,z} = actionOrigin(p);
          this.emit('punch', { seat: p.seat, hand: bit === 1 ? 'left' : 'right', at: {x,y,z} });
        }
      }
      return;
    }
    if (!c.use || it.kind === 'torch' || it.kind === 'chalk' || it.kind === 'spraypaint') return;
    if (it.justGrabbed && c.repeatUse) return;
    it.justGrabbed = false;
    if (it.reloadUntil) return;
    if (p.pole && it.kind === 'shoot') return; // (both hands are on the maypole)
    if (it.kind === 'shoot' && it.ammo === 0) {
      if (this.jungle) return this.safetyClick(s);
      if (c.repeatUse) return;
      this.throwItem(it, p, c);
      return;
    }
    if (it.kind === 'shoot' && !it.rocket && this.gunSafeFor(p.seat) && !this.officeFighting(p)) return this.safetyClick(s); // (🚀 a rox has no safety: alone on a roof it is still a way up)
    if (it.kind === 'shoot' && it.auto && !it.rail && !it.scatter) {
      if (this.phase === 'playing' || this.phase === 'waiting') this.confirmAutoShot(s, it, c);
      return;
    }
    if (this.tick < it.ready) return;
    if (it.kind === 'shoot') {
      this.fireGun(p, it, c);
    } else if (it.kind === 'throw') {
      this.release(it, p, 17, 3.5);
      it.thrownBy = p.seat;
      it.owner = p.seat;
      if (tableNade(it)) {
        if (c.nadeThrow || s.drawNade?.id === it.id) {
          const elapsed = s.drawNade?.id === it.id ? (this.tick - s.drawNade.tick) * 1000 / HZ : 0;
          Object.assign(it, nadeLaunch(p, nadePower(elapsed)));
        }
        s.drawNade = null;
        it.fuseAt = this.tick + Math.round(HZ * NADE_FUSE_SECONDS);
      }
      else if (it.effect === 'explode') it.fuseAt = this.tick + Math.round(HZ * 1.6);
      this.emit('throw', { seat: p.seat, item: it.id });
    } else if (it.noodle) {
      // 🍝 A pool noodle (noodle.mjs): the arm swings, and the foam arrives a moment later (stepNoodles).
      it.ready = this.tick + Math.round(HZ * NOODLE.rest);
      it.swingAt = this.tick;
      const {x,y,z} = actionOrigin(p,.3);
      this.emit('poke', { seat: p.seat, noodle: true, at: {x,y,z} });
    } else {
      // Poke: whoever is in front, within reach, takes it.
      const f = direction(p.yaw,p.pitch), turn = eyeTurn(p);
      it.ready = this.tick + Math.round(HZ * 0.45);
      this.emit('poke', { seat: p.seat });
      for (const o of this.seats.filter(Boolean)) {
        const q = o.player;
        if (q.seat === p.seat || !q.alive) continue;
        const to = actionOrigin(q), local = turn?.inverse().position(to) ?? to;
        const dx = local.x - p.x, dz = local.z - p.z, d = Math.hypot(dx,dz);
        if (d > 2.2 || Math.abs(local.y - p.y) > 1.6) continue;
        if ((dx*f.x + dz*f.z) / Math.max(.01,d) < .55) continue;
        const [x,y,z] = turn?.vector(dx/d,.4,dz/d) ?? [dx/d,.4,dz/d];
        this.hit(q, p.seat, 34, {x,y,z}, 9, it.id);
      }
      for (const t of this.targets) {
        const c = this.targetCentre(t), local = turn?.inverse().position(c) ?? c;
        const dx = local.x - p.x, dz = local.z - p.z;
        const reach = Math.max(t.box.xMax - t.box.xMin, t.box.zMax - t.box.zMin) / 2 + 1.6, d = Math.hypot(dx, dz);
        if (d > reach || (dx * f.x + dz * f.z) / Math.max(0.01, d) < 0.4) continue;
        const y = actionOrigin(p,.3,turn).y;
        this.strike(t, p.seat, 34, { x:c.x, y:clamp(y,t.box.yMin,t.box.yMax), z:c.z });
      }
    }
  }

  // The way from the barrel's end `h` to the head the eye at `p`, looking along `f`, has in its crosshair; with no head there, `f` as it always was (level with the aim, from the hand: what the room's other shooting is tuned to).
  headTarget(id) {
    if (this.jungle) return this.jungle.cats.find(c => c?.id === id);
    if (this.practiceDrone?.id===id) return this.practiceDrone;
    return this.heads.find(h => String(h.id) === id);
  }

  lockAim(lock, eye, facing, muzzle, speed) {
    const [kind, id] = lock.split(':');
    let target;
    if (kind === 'balloon') target = this.balloons?.balls.find(b => String(b.id) === id);
    if (kind === 'head') target = this.headTarget(id);
    if (kind === 'flower') target = this.flowerTarget(lock);
    if (kind === 'soldier' && this.officeFighting(eye)) {
      const soldier = this.officePatrol.soldiers.find(s => s.id === id);
      if (soldier) target = {x:soldier.x, y:soldier.y-.35, z:soldier.z};
    }
    if (kind === 'eye') target = this.watchers.find(p => p.eye === id);
    if (kind === 'bot') {
      const bot = this.drones.find(p => p.alive && String(p.id) === id);
      if (bot) target = { x: bot.x, y: bot.y + DRONE.tall/2, z: 0 };
    }
    if (kind === 'zombie') {
      const zombie = (this.survival?.foes ?? this.zombies).find(p => String(p.id) === id);
      if (zombie) target = { ...zombie, y: (zombie.box.yMax + zombie.box.yMin)/2 };
    }
    return lockDirection(target, eye, facing, muzzle, speed, kind === 'balloon' || kind === 'head' || kind === 'soldier' || kind === 'flower');
  }
  confirmAutoShot(s, gun, c) {
    let burst = s.autoFire;
    if (burst?.gun !== gun || burst.life !== s.player.life) {
      if (this.tick < gun.ready) return;
      burst = s.autoFire = { gun, life: s.player.life, nextMove: 0, pending: [] };
    }
    // Count only steps the server actually ran. Duplicate packets and client
    // sequence jumps grant no trigger time. A fresh pull may follow an idle gun.
    const move = s.moves || 0;
    if (move < burst.nextMove && (c.repeatUse || burst.pending.length || this.tick < gun.ready)) return;
    burst.nextMove = move + AUTO_TICKS;
    if (!burst.pending.length && this.tick >= gun.ready) return this.fireGun(s.player, gun, c);
    if (burst.pending.length < Math.min(gun.ammo, AUTO_PENDING)) {
      burst.pending.push({ yaw: s.player.yaw, pitch: s.player.pitch, sight: c.sight, lock: c.lock });
    }
  }

  stepAutoFire(s) {
    const burst = s.autoFire;
    const p = s.player, gun = burst.gun;
    if (!p.alive || p.life !== burst.life || gun.holder !== p.seat || gun.justGrabbed ||
        this.items.get(gun.id) !== gun || !gun.auto || !gun.ammo ||
        (this.phase !== 'playing' && this.phase !== 'waiting') ||
        (this.gunSafeFor(p.seat) && !this.officeFighting(p))) {
      delete s.autoFire;
      return;
    }
    if (this.tick < gun.ready) return;
    // Keep the authorized aim. The round leaves the live body and collides in
    // the current world, exactly once, at the same cadence as a steady link.
    const aim = burst.pending.shift();
    this.fireGun({ ...p, yaw: aim.yaw, pitch: aim.pitch }, gun, aim);
  }

  reloadSidearm(it) {
    it.ready=it.reloadUntil=this.tick+Math.round(HZ*sidearmOf(it.id).reload);
    this.emit('reload',{seat:it.holder,at:{x:it.x,y:it.y,z:it.z},...(berettaId(it.id) && {beretta:true})});
  }

  fireGun(p, it, c) {
    const sidearm=sidearmOf(it.id), revolver=revolverId(it.id), beretta=berettaId(it.id), speed=beretta ? BERETTA.speed : ROUND_SPEED;
    if (sidearm) {
      if (it.reloadUntil || !it.ammo || this.tick<it.ready) return;
      it.shotAt=this.tick;
    }
    const {origin, dir:f} = actionRay(p);
    if (!it.rocket) it.ready = this.tick + Math.round(HZ * (sidearm ? sidearm.interval : it.rail ? RAIL_SECONDS : it.scatter ? SCATTER_SECONDS : it.auto ? AUTO_SECONDS : 0.3));
    // 🎹 An SMG's rounds are counted while the trigger stays down, so everyone hears the same step of its arpeggio; a breath, and it starts over.
    if (it.auto) { it.run = this.tick - (it.shotAt ?? -Infinity) > HZ * 0.4 ? 0 : (it.run || 0) + 1; it.shotAt = this.tick; }
    const h = muzzleAt(p, it.muzzle, c.sight, this.slab); // (out of the barrel's end, where the model shows its hole)
    // The muzzle can dip through the mat even between foot contacts.
    // Start above the same surface rocketContact uses before aiming down.
    const mat = it.rocket && (this.trampBowl && inTrampBowl(h.x,h.z) ? this.trampBowl : this.rocketMat());
    if (mat?.geometry?.flush) {
      const { x, z, height, half } = mat.geometry;
      const floor = mat===this.trampBowl ? this.trampY : 0;
      if (origin.y > floor+height && Math.hypot(h.x - x, h.z - z) < half) {
        const top = floor + Math.max(height, trampolineHeight(mat, h.x, h.z));
        h.y = Math.max(h.y, top + 0.01);
      }
    }
    // 🎯 At a head the round goes where the crosshair is, not beside it: from the barrel to the head the eye's own line meets. It used to fly level with the aim from the hand, half a metre low and to the right, and so passed under a head aimed at dead centre at any range (a body is tall enough not to notice).
    const locked = c.lock && this.lockAim(c.lock,origin,f,h,it.rail ? Infinity : speed);
    const g = locked || sightDirection(c.sight,h) || this.aimFrom(origin,f,h);
    const follow = locked && isFlowerGun(it.id) && this.flower?.number && c.lock.startsWith('flower:');
    // A Rox can bank a shot off the trampoline before it bursts (stepRocket).
    if (it.rocket) {
      this.rockets.push({ ...h, dir: g, owner: p.seat, born: this.tick, id: ++this.eventId, rox: true, weaponId: it.id,
        ...(this.survival && {coop:true}) });
      while (this.rockets.length > 12) this.rockets.shift();
      this.emit('launch', { seat: p.seat, at: h, rox: 1, ...((this.survival || isLauncher(it.id)) && {launcher:true}) });
      it.ammo--;
      if (!it.ammo && (this.survival || isLauncher(it.id))) it.ammo=ROCKET_CLIP;
      it.shotAt=this.tick;
      it.ready=this.tick+Math.round(HZ*rocketCooldown(it));
      return;
    }
    if (it.rail) {
      const end = this.railShot(h, g, p.seat, it.id);
      this.emit('shot', { seat: p.seat, at: h, beam: end });
      it.ammo--;
      if (!it.ammo && this.training?.seat===p.seat && this.training.weapon===trainingWeapon(it)) this.training.emptyAt=this.tick;
      return;
    }
    // Visible, dodgeable rounds; at most 24 in the air.
    // (A shotgun throws SCATTER of them at once: the first where the aim is, the rest round it, each a little off across and up or down.)
    const tally = { n: 0 }; // 🔥 (the kills this pull makes: streak)
    for (let n = 0; n < (it.scatter ? SCATTER : 1); n++) {
      let d = g;
      if (n) {
        const yaw = Math.atan2(g.x, g.z) + (this.random() * 2 - 1) * SCATTER_SPREAD, pitch = Math.asin(Math.max(-1, Math.min(1, g.y))) + (this.random() * 2 - 1) * SCATTER_SPREAD * 0.7;
        d = { x: Math.sin(yaw) * Math.cos(pitch), y: Math.sin(pitch), z: Math.cos(yaw) * Math.cos(pitch) };
      }
      this.bullets.push({ ...h, vx: d.x * speed, vy: d.y * speed, vz: d.z * speed, ...(beretta && {slug:true}), owner: p.seat, born: this.tick,
        safeUntil: this.tick + Math.round(HZ * 0.25), bounces: 0, id: ++this.eventId, tally, weaponId:it.id, ...(follow && {follow:c.lock}) });
    }
    while (this.bullets.length > 36) this.bullets.shift();
    this.emit('shot', { seat: p.seat, at: h, ...(this.balloons ? { rack: true } : {}), ...(it.auto ? { arp: it.run } : {}), ...(it.scatter ? { scatter: 1 } : {}), ...(revolver && {revolver:true}), ...(beretta && {beretta:true}) });
    it.ammo--;
    if (!it.ammo && sidearm) this.reloadSidearm(it);
    else if (!it.ammo && (this.survival || isFlowerGun(it.id))) it.ammo = clipOf(it);
    if (!it.ammo && this.training?.seat===p.seat && this.training.weapon===trainingWeapon(it)) this.training.emptyAt=this.tick;
  }

  // Resolve each shared lens once per tick, even when several rounds cross it.
  lensContact(from, dir, limit) {
    if (!this.guestSessions) return null;
    if (this.lensTick !== this.tick) {
      this.lenses = cameraLenses(this.guestSessions(), i=>this.seats[i]?.player,
        this.now()/1000, this.half, this.offlineEyes, this.liveLens?.());
      this.lensTick = this.tick;
    }
    let hit = null;
    for (const lens of this.lenses) {
      if (this.offlineEyes.has(lens.key)) continue;
      const distance = rayBalloon(from,dir,lens,limit);
      if (distance < limit) {
        limit = distance;
        hit = {lens,distance};
      }
    }
    return hit;
  }

  aimFrom(p, f, h) {
    if (this.survival) return gunAim(p,f,h,this.survival.foes);
    if (this.jungle) return catAim(p,f,h,this.jungle.cats) || f;
    if (this.duel.kind==='rocket' && this.duel.fighting(p.seat)) {
      const q = this.seats[rival(this.duel,p.seat)]?.player;
      const t = Math.min(q ? bodyRay(p,f,q,160,this.tick) : Infinity,this.firstSurface(p,f,160));
      return Number.isFinite(t) && t>.2 ? sightDirection(along(p,f,t),h) || f : f;
    }
    if (this.flower && isFlowerGun(this.held(p.seat)?.id)) return gunAim(p, f, h, this.flowerParts());
    const hit = this.lensContact(p,f,160);
    if (hit) return sightDirection(along(p,f,hit.distance),h) || f;
    if (this.balloons) {
      let nearest = Infinity;
      for (const b of this.balloons.balls) nearest = Math.min(nearest, rayBalloon(p, f, b, nearest));
      if (Number.isFinite(nearest)) return sightDirection(along(p, f, nearest), h) || f;
    }
    return gunAim(p, f, h, this.practiceDrone ? [{...this.practiceDrone,droneScale:1.4}] : this.heads);
  }

  // 🩸 Blood come down on the floor at (x, z), thrown on a little the way `dir` went: a main stain and a few small ones round it. Only where there is floor (the roof, in a roof room).
  stain(x, z, size = 1, dir = null, sourceY = 0) {
    if (this.focusedBowl) return;
    const lay = (sx, sz, s) => {
      const surface = this.platformPaint && paintPlatformAt(this.walls,sx,sz,sourceY,Infinity);
      if (surface) {
        const uv=platformPaintPoint(surface,sx,sz);
        this.platformPaint.blood(uv.x,uv.z,s,Math.floor(this.random()*3));
        return;
      }
      if (Math.abs(sx) > this.half - 0.2 || Math.abs(sz) > this.half - 0.2 || (this.slab?.round && Math.hypot(sx, sz) > this.slab.round - 0.2)) return;
      const row = [Math.round(sx * 100) / 100, Math.round(sz * 100) / 100, Math.round(s * 100) / 100, Math.floor(this.random() * 3)];
      this.bowlPaint?.blood(sx,sz,s,row[3]);
      this.stains.push(row);
      if (this.stains.length > STAINS) this.stains.shift();
      this.emit('stain', { stain: row });
      this.stainsNew = true;
    };
    const dx = dir?.x || 0, dz = dir?.z || 0;
    lay(x + dx * 0.6, z + dz * 0.6, size);
    for (let k = 0; k < 4; k++) lay(x + dx * (1 + this.random() * 2) + (this.random() - 0.5) * 1.6, z + dz * (1 + this.random() * 2) + (this.random() - 0.5) * 1.6, size * (0.25 + this.random() * 0.35));
  }

  // 🔥 One shot that ends more than one: a round goes on through what it ends, and a shotgun's shot are one pull, so every kill a pull makes is counted together (`tally`, shared by the rounds of the pull). From the second on it is said (a double kill, a multi kill, a mega kill and on: client.mjs STREAKS). Kills one after another by separate shots are not a run.
  streak(b) {
    if (!b?.tally || !this.seats[b.owner]) return;
    if (++b.tally.n >= 2) this.emit('streak', { seat: b.owner, n: b.tally.n });
  }

  creatureImpact(h, b, dir, hp) {
    const record = ENEMIES[h.kind];
    this.emit('bosshit', {
      ...(h.infected && revolverId(b.weaponId) && {blackout:h.kind}),
      at: {x:b.x, y:b.y, z:b.z}, dir: {x:dir.x, y:dir.y, z:dir.z},
      target:h.id, material:h.material || record?.stages?.[h.stage]?.material || record?.material || 'flesh',
      hp, max:h.max || 1, attacker:b.owner, dmg:Math.round(100 / Math.max(1,h.max || 1)),
    });
  }

  // 🦷 A round into a boss (enemies.mjs): one off the stage it is in. Spent, the stage breaks: it bursts, the next stands in its place (smaller, quicker, by another law) and immediately takes the next hit. The last stage ends it.
  hurtBoss(h, b, dir) {
    h.hp--;
    this.creatureImpact(h, b, dir, h.hp);
    if (h.hp > 0) return;
    const record = ENEMIES[h.kind], next = record.stages[h.stage + 1];
    this.emit('headpop', { at: { x: h.x, y: h.y, z: h.z }, attacker: b.owner, dir: { x: dir.x, y: dir.y, z: dir.z }, yaw: h.yaw || 0, off: { x: 0, y: 0, z: 0 } });
    if (next) {
      h.stage++;
      Object.assign(h, { hp: next.hp, max: next.hp, r: next.r, move: next.move, speed: next.speed, round: null });
      this.bindHead(h);
      this.emit('bossstage', { kind: h.kind, stage: h.stage, at: { x: h.x, y: h.y, z: h.z } });
      return;
    }
    this.heads = this.heads.filter((x) => x !== h);
    this.zombies = this.zombies.filter((z) => z !== h);
    this.emit('bossdown', { kind: h.kind, attacker: b.owner, at: { x: h.x, y: h.y, z: h.z } });
    this.streak(b);
    if (this.seats[b.owner]) this.seats[b.owner].kills = (this.seats[b.owner].kills || 0) + 1;
  }

  // 👣 A mark on the floor at (x, z), one square of it: where a round struck it (shade 3, dark) or where a foot came down (shade 4, pale). Kept with the stains and told as they are, but a mark gives way before blood does when the floor is full, and a new one is not a reason to tell the whole floor again.
  mark(x, z, shade = 3, yaw = 0, seat = 0, side = 1, board = null) {
    if (this.focusedBowl) return;
    if (board && this.platformPaint) {
      if (x<board.xMin || x>board.xMax || z<board.zMin || z>board.zMax) return;
      const uv=platformPaintPoint(board,x,z);
      if(shade===4) this.platformPaint.footprint(uv.x,uv.z,yaw,seat,side);
      else this.platformPaint.line(uv,uv,.045,0x231e1f,215);
      return;
    }
    if (Math.abs(x) > this.half - 0.1 || Math.abs(z) > this.half - 0.1 || !this.walls.some((b) => b.slab) || (this.slab?.round && Math.hypot(x, z) > this.slab.round - 0.1)) return;
    if (this.bowlPaint) {
      if (shade === 4) this.bowlPaint.footprint(x,z,yaw,seat,side);
      else if (shade === 3) this.bowlPaint.line({x,z},{x,z},.045,0x231e1f,215);
    }
    const row = [Math.round(x * 100) / 100, Math.round(z * 100) / 100, 0.1, shade, ...(shade === 4 ? [Math.round(yaw)] : [])];
    this.stains.push(row);
    if (this.stains.length > STAINS) { const old = this.stains.findIndex((r) => r[3] >= 3); this.stains.splice(old < 0 ? 0 : old, 1); }
    this.emit('stain', { stain: row });
  }

  // 🎯 A target takes a hit: nothing moves it and nothing ends it; it only
  // says how much, where it was struck (the page pops the number).
  strike(t, attacker, amount, at) {
    t.total += amount;
    const top = t.box.yMax;
    this.emit('damage', { target: t.id, attacker, amount, crit: amount >= 100,
      at: { x: at?.x ?? (t.box.xMin + t.box.xMax) / 2, y: Math.min(top, (at?.y ?? top) + 0.2), z: at?.z ?? (t.box.zMin + t.box.zMax) / 2 } });
  }
  targetCentre(t) {
    return { x: (t.box.xMin + t.box.xMax) / 2, y: (t.box.yMin + t.box.yMax) / 2, z: (t.box.zMin + t.box.zMax) / 2 };
  }

  hit(q, attacker, amount, dir, force, item) {
    if (this.survival && attacker >= 0 && attacker !== q.seat) return;
    // A bystander's fist cannot move or damage a duelist.
    if (this.duel.fighting(q.seat) &&
        (this.duel.kind!=='saber' || attacker !== rival(this.duel,q.seat) || saberFor(this.duel,attacker)?.id !== item)) return;
    q.vx += dir.x * force;
    q.vz += dir.z * force;
    q.vy += Math.max(0.3, dir.y) * force * 0.6;
    q.onGround = false;
    this.emit('hit', { seat: q.seat, attacker, item, dmg: amount, at: { x: q.x, y: q.y - 0.5, z: q.z } });
    this.damage(q.seat, amount, attacker);
  }

  // An explosive goes off where it is, then reappears at home a little later.
  detonate(it) {
    const slot = tableNade(it);
    if (slot) {
      const at = { x: it.x, y: it.y + .2, z: it.z };
      const effect = { effect: slot.effect, at, start: this.tick, end: this.tick + Math.round(HZ * slot.seconds) };
      if (slot.effect === 'smoke') effect.wind = airAt(this.weather, at.x, at.y, at.z, this.now() / 1000);
      this.nadeEffects.push(effect);
      this.emit('nade', { effect: slot.effect, at, seat: it.owner, item: it.id });
      if (slot.effect === 'bang') burstBang(this, at, it);
    } else this.explode({ x: it.x, y: it.y + 0.2, z: it.z, owner: it.owner ?? -1 }, -1);
    Object.assign(it, { fuseAt: 0, thrownBy: -1, holder: -1, vx: 0, vy: 0, vz: 0, spin: 0 });
    it.awayUntil = this.tick + 3 * HZ;
    Object.assign(it, { x: it.home.x, y: -50, z: it.home.z });
  }

  // What a round meets besides the block and the things in the room: the office's walls under the roof, the wave's decks, the glass by the mat.
  roundSolids(from) {
    if (this.officeSolids.length && from.y < 0) return this.officeSolids;
    if (!this.partitionCover?.length) return this.waveSolids;
    if (this.waveSolids !== this.roundSolidsFrom) {
      this.roundSolidsFrom = this.waveSolids;
      this.roundSolidsAll = [...this.partitionCover, ...(this.waveSolids || [])];
    }
    return this.roundSolidsAll;
  }
  // 🪞 A round at the glass by the mat: it breaks, if it is whole (glass.mjs), and is out of the walls until it is whole again (healGlass).
  // (`by`: the seat of a body that went through it, for the room to hear scream; `slack`, how near its faces counts.)
  breakGlass(at, dir, by = null, slack = undefined) {
    if (!this.glassBox || this.glassBrokenAt != null || !glassAt(at, slack)) return false;
    this.glassBrokenAt = this.tick;
    this.walls = this.wholeWalls.filter(b => !b.glass);
    this.emit('glass', { at: { x: at.x, y: at.y, z: at.z }, dir: { x: dir.x, y: dir.y, z: dir.z }, seed: this.tick, ...(by === null ? {} : { by }) });
    return true;
  }
  // Whole again GLASS_HEAL seconds after it broke; not on top of a body standing in the rim (it waits for that body to go).
  healGlass() {
    if (this.glassBrokenAt == null || this.tick - this.glassBrokenAt < GLASS_HEAL * HZ) return;
    if (this.seats.some(s => s?.player.alive && glassAt({ x: s.player.x, y: Math.max(0, s.player.y - CFG.eyeHeight), z: s.player.z }, 0.6, 0.5))) return;
    this.glassBrokenAt = null;
    this.walls = this.wholeWalls;
    this.emit('glassWhole', { at: { x: GLASS.x, y: GLASS.h / 2, z: GLASS.z } });
  }
  projectileContact(from, dir, travel, time, ignoreSeat, owner = ignoreSeat, bulletsOnly = false) {
    let body = null, target = null, at = travel;
    for (const s of this.seats.filter(Boolean)) {
      const q = s.player;
      if (this.survival || !q.alive || q.seat === ignoreSeat || this.duel.fighting(q.seat)) continue;
      const d = bodyRay(from, dir, q, travel, this.tick); // (🎧 a loud wearer's head is where its loudness has thrown it: hitboxes.mjs bodyBoxes)
      if (d < at) {
        at = d;
        body = q;
      }
    }
    for (const t of this.targets) {
      const d = rayBox(from, dir, t.box, travel);
      if (d < at) {
        at = d;
        body = null;
        target = t;
      }
    }
    let watcher = null, fan = -1;
    for (const w of this.watchers) {
      const part = bulletsOnly ? droneContact(from,dir,w,travel) : null;
      const d = part ? part.distance : rayBox(from, dir, watcherBox(w), travel);
      if (d < at) {
        at = d;
        body = null;
        target = null;
        watcher = w; fan=part?.fan ?? -1;
      }
    }
    let zombie = null;
    for (const z of this.creatureTargets(from, owner)) {
      const part = bulletsOnly && z===this.practiceDrone ? droneContact(from,dir,z,travel,1.4) : null;
      const d = part ? part.distance : actorRay(from, dir, z, travel);
      if (d < at) {
        at = d;
        body = null;
        target = null;
        watcher = null;
        zombie = z; fan=part?.fan ?? -1;
      }
    }
    // 🦋 Wings out behind a back (wings.mjs wingHit). A round that meets them and not the body they are on is spent on them; one through them into that body ends the body and tears them too (`tore`).
    let wing = null, tore = null;
    for (const s of this.seats) {
      const q = s?.player;
      if (!q?.alive || q.seat === ignoreSeat || !(q.wings > 0) || this.duel.fighting(q.seat)) continue;
      const local = localRay(q, from, dir);
      const d = wingHit(q, local.from, local.dir, at);
      if (q === body) { if (d < at) tore = q; }
      else if (d < at) { at = d; body = target = watcher = zombie = tore = null; wing = q; }
    }
    let balloon = null;
    if (this.balloons) for (const b of this.balloons.balls) {
      const d = rayBalloon(from, dir, b, at);
      if (d < at) {
        at = d; balloon = b;
        body = target = watcher = zombie = wing = tore = null;
      }
    }
    let device = null;
    if (bulletsOnly) for (const v of this.devices) {
      if (v.seat === owner) continue; // (nobody shoots their own camera down)
      const d = rayBox(from, dir, deviceBox(v), at);
      if (d < at) { at = d; device = v; body = target = watcher = zombie = wing = tore = balloon = null; }
    }
    const camera = bulletsOnly && this.lensContact(from,dir,at);
    if (camera) {
      at = camera.distance;
      body = target = watcher = zombie = wing = tore = balloon = device = null;
    }
    const surface = surfaceHit(from, dir, at, this.objects, time, this.half, this.open, this.slab, this.roundSolids(from), this.trampY);
    return { body, target, watcher, zombie, wing, tore, balloon, device, lens:camera?.lens, surface, at, fan };
  }
  // 🛸 How far along a ray the room's first solid is, as a round finds it, or Infinity (net.mjs deviceStop).
  firstSurface(from, dir, max, cover) {
    let t = surfaceHit(from, dir, max, this.objects, this.tick / HZ, this.half, this.open, this.slab, cover?.solids ?? this.roundSolids(from), this.trampY)?.t ?? Infinity;
    if (this.slab?.fieldKey && !cover?.walls) return t; // surfaceHit already checked every wall in this partition
    for (const wall of cover?.walls ?? this.walls) if (!wall.water && !wall.slab) { const d = rayBox(from, dir, wall, max); if (d > 0) t = Math.min(t, d); } // (a wall the head is in stops nothing)
    return t;
  }

  hitFlower(part, b, dir) {
    const index = part.flowerPart, at = {x:b.x, y:b.y, z:b.z};
    const next = strikeFlower(this.flower, index, this.tick/HZ);
    if (next === this.flower) {
      this.emit('ricochet', {at});
      return;
    }
    this.flower = next;
    const shooter = this.seats[b.owner];
    if (shooter && !shooter.flowerFought && this.items.get(FLOWER_GUN+b.owner)?.holder === b.owner)
      this.fightFlower(b.owner, this.flowerBook?.(b.owner));
    this.creatureImpact(part, b, dir, next.hp[index]);
    if (next.hp[index]) return;
    const down = flowerStage(next) === 'down';
    this.emit(down ? 'bossdown' : 'bossstage', {kind:FLOWER_KIND, part:index, attacker:b.owner, at});
    if (!down) return;
    const clearedBy = [];
    for (const p of this.flowerPlayers()) {
      if (next.number) p.health = Math.min(100,p.health+flowerStats(next).damage);
      const fighter = this.seats[p.seat].flowerFought;
      if (!fighter) continue;
      const book = this.flowerBook?.(p.seat);
      if (fighter !== (book?.id || true)) continue;
      book?.record(next.number, true);
      clearedBy.push(p.seat);
    }
    // Keep the result visible to the fighters as their original gear comes back.
    this.flower={...next,clearedBy};
    this.setFlowerGuns([]);
    this.streak(b);
    if (shooter) shooter.kills = (shooter.kills || 0) + 1;
  }

  hitCreature(zombie, b, dir, fan=-1) {
    if (zombie?.flowerPart != null && this.flower) {
      this.hitFlower(zombie, b, dir);
      return true;
    }
    if (zombie && zombie === this.practiceDrone) {
      const run = this.training;
      if (!run || run.phase !== 'attack' || b.owner !== run.seat) return true;
      const used = this.items.get(b.weaponId ?? (b.thrown ? b.id : null));
      if (!used || used.kind !== 'shoot' || trainingWeapon(used) !== run.weapon) return true;
      if (run.oneHit && used.id!==run.original && used.id!==trainingLoan(run.weapon)) return true;
      if (fan>=0) {
        if (zombie.lostFans & (1<<fan)) return true;
        zombie.lostFans |= 1<<fan;
        this.emit('fanLost',{fan,at:{x:b.x,y:b.y,z:b.z}});
        if (zombie.lostFans!==15) return true;
      }
      zombie.hp=0;
      this.emit('practiceHit',{attacker:b.owner,at:{x:zombie.x,y:zombie.y,z:zombie.z}});
      this.emit('practiceDown',{attacker:b.owner,at:{x:zombie.x,y:zombie.y,z:zombie.z}});
      run.kills++;
      if (run.kills >= run.goal) {
        this.endTraining('won');
        return true;
      }
      run.phase = 'rebuild';
      const angle = Math.atan2(zombie.x,zombie.z) + Math.PI*(.8 + .4*this.random());
      const radius = Math.min(this.slab.round*.6, 6 + 2*this.random());
      this.trainingSpawn = {x:radius*Math.sin(angle), y:2.5, z:radius*Math.cos(angle)};
      this.practiceDrone = null;
      this.nextPracticeDrone = this.tick + 3 * HZ;
      return true;
    }
    if (zombie?.soldier) {
      const s = this.seats[b.owner];
      if (this.officeFighting(s?.player) && this.officePatrol.hit(zombie, b, dir, (t,e) => this.emit(t,e))) {
        s.kills = (s.kills || 0) + 1;
        this.streak(b);
      }
      return true;
    }
    // 🦷 A boss is not ended by a round: it takes it (one off this stage's count), and the round stops there.
    if (zombie?.boss) { this.hurtBoss(zombie, b, dir); return true; }
    // 🪜 …and what takes more than one round (a tough one, an elite) takes this one, and the round stops in it; its last round ends it as any head's does.
    if (zombie?.infected) {
      if (zombie.shot) return true;
      const head=hitZone(zombie,b)==='head', revolver=revolverId(b.weaponId);
      if (revolver) {
        b.power=head ? 5 : 2;
        this.stain(zombie.x,zombie.z,head ? 1.3 : .78,dir,zombie.y);
      }
      if (!this.survival.hit(zombie,b,head)) {
        this.creatureImpact(zombie,b,dir,zombie.shots);
        return true;
      }
    } else if (zombie && (zombie.shots || 1) > 1) {
      zombie.shots--;
      this.creatureImpact(zombie, b, dir, zombie.shots);
      return true;
    }
    if (zombie) {
      // 🧟 Any round ends a zombie: it comes down or comes apart like a body (seat 3's green).
      this.zombies = this.zombies.filter((z) => z !== zombie);
      zombie.shot = true; // (🔫 marked, so a head ended between steps (a rail's pulse, on the command) is not stood back up by aimHeads before stepHeads takes it away: 2026-12-03, @jeffrey: "the railgun isnt doing damage")
      if (!zombie.infected) this.zombieKills.push(zombie.id);
      this.streak(b);
      if (this.seats[b.owner]) this.seats[b.owner].kills = (this.seats[b.owner].kills || 0) + 1;
      // (👹 A flying head has no body to come apart as: it bursts where it is.)
      // (`off`: where on the head the round struck, from its middle, each way -1 to 1: its bits are thrown from that side.)
      if (zombie.head) this.stain(zombie.x, zombie.z, 0.9, dir,zombie.y);
      if (zombie.head) this.emit('headpop', { at: { x: zombie.x, y: zombie.y, z: zombie.z }, attacker: b.owner, dir: { x: dir.x, y: dir.y, z: dir.z }, yaw: zombie.yaw || 0,
        off: { x: Math.max(-1, Math.min(1, (b.x - zombie.x) / HEAD.r)), y: Math.max(-1, Math.min(1, (b.y - zombie.y) / HEAD.r)), z: Math.max(-1, Math.min(1, (b.z - zombie.z) / HEAD.r)) } });
      else this.emit('gib', { seat: 3, zombie: true, attacker: b.owner, kind: 'shot', zone: hitZone(zombie, b),
        ...(zombie.infected && revolverId(b.weaponId) && {blackout:zombie.kind}),
        at: { x: zombie.x, y: zombie.y - 0.8, z: zombie.z }, hit: { x: b.x, y: b.y, z: b.z }, dir: { x: dir.x, y: dir.y, z: dir.z } });
      // (The round goes on through it, to whatever is behind: it was stopped here until 2026-11-28.)
    }
    return !!zombie?.infected;
  }

  breakGun(it, contact, dir) {
    const owner = it.thrownBy, at = { x: it.x, y: it.y, z: it.z };
    if (contact) {
      if (contact.zombie) this.hitCreature(contact.zombie, { ...at, owner, weaponId:it.id, thrown:true }, dir);
      if (contact.watcher) {
        this.emit('downed', { eye: contact.watcher.eye, attacker: owner, at });
        this.watchers = this.watchers.filter(w => w !== contact.watcher);
      }
      this.explode({ ...at, owner, item: it.id }, contact.body?.seat ?? -1);
    }
    Object.assign(it, { spent: false, ammo: clipOf(it), vx: 0, vy: 0, vz: 0, spin: 0, thrownBy: -1, lyingSince: 0, x: it.home.x, y: -50, z: it.home.z });
    if (it.house) it.awayUntil = this.tick + 3 * HZ;
    else { it.awayUntil = this.tick + 600 * HZ; this.broken.push(it.id); } // (out of sight until the server has taken it out)
    if (it.twin) this.deal(it, 3 * HZ);
  }

  // 🍝 The swings in the air: each lands once, on everyone in front of it. Nobody is hurt.
  // The bopped body is nudged away and up a little, and the bop is the bopper's (the same count a head landed on adds to).
  stepNoodles() {
    for (const it of this.items.values()) {
      if (it.swingAt == null) continue;
      const s = this.seats[it.holder], p = s?.player;
      if (!p?.alive) { delete it.swingAt; continue; }
      if (this.tick - it.swingAt < Math.round(HZ * NOODLE.contact)) continue;
      delete it.swingAt;
      const f = direction(p.yaw,p.pitch), inverse = eyeTurn(p)?.inverse();
      for (const o of this.seats) {
        const q = o?.player;
        if (!q?.alive || q.seat === p.seat || this.duel.fighting(q.seat)) continue;
        const head = actionOrigin(q);
        if (!noodleReaches(p, f, inverse?.position(head) ?? head)) continue;
        const dx = q.x - p.x, dz = q.z - p.z, d = Math.hypot(dx, dz) || 1;
        q.vx += (dx / d) * NOODLE.shove;
        q.vz += (dz / d) * NOODLE.shove;
        if (q.onGround) { q.vy = Math.max(q.vy || 0, NOODLE.hop); q.onGround = false; }
        // (A trial guest's bops are not kept, as with a head landed on; and a noodle is no part of a Raxball rally.)
        if (!this.trialGuest(p.seat) && !this.trialGuest(q.seat)) this.earnBops(s, 1);
        this.emit('noodleBop', { seat: q.seat, attacker: p.seat, item: it.id, count: s.bops || 0, at: { x: head.x, y: head.y + 0.1, z: head.z } });
      }
    }
  }

  stepMelee(s) {
    const p = s.player;
    for (const key of ['punchL', 'punchR', 'kickTick']) {
      if (p[key] == null) continue;
      const age = this.tick - p[key], kick = key === 'kickTick';
      if (!p.alive || s.grab || this.held(p.seat) || p.bike || p.monowheel || p.balloon || age >= Math.ceil(HZ * (kick ? KICK.duration : .36))) {
        delete p[key];
        if (kick) delete p.kickSide;
        continue;
      }
      if (age !== Math.round(HZ * (kick ? KICK.contact : .1))) continue;
      const damage = kick ? KICK.damage : 12;
      const {origin:from, dir:f} = actionRay(p, kick ? .65 : .16, kick ? clamp(p.pitch,-40,40) : p.pitch);
      const contact = this.projectileContact(from, f, kick ? KICK.reach : 1.12, this.tick / HZ, p.seat);
      if (contact.surface || this.walls.some(box => !box.slab && rayBox(from, f, box, contact.at) < contact.at)) continue;
      const at = { x:from.x + f.x * contact.at, y:from.y + f.y * contact.at, z:from.z + f.z * contact.at };
      if (contact.balloon) this.popBalloon(contact.balloon, p.seat);
      else if (contact.zombie) this.hitCreature(contact.zombie, {...at, owner:p.seat}, f);
      else if (contact.target) this.strike(contact.target, p.seat, damage, at);
      else if (contact.body) this.hit(contact.body, p.seat, damage, f, kick ? 4 : 2.4, kick ? 'kick' : 'punch');
      else continue;
      this.emit(kick ? 'kickHit' : 'punchHit', {seat:p.seat, at});
    }
  }

  // A press chooses by the eye ray; walking into a slot chooses by distance.
  // The gun stays on its support until the reaching hand has arrived.
  reachForItem(s, aimed) {
    if (this.trialGuest(s.player.seat)) return;
    const p = s.player;
    if (!p.alive || p.bike || p.highBar || s.grab || this.held(p.seat)) return;
    const {origin, dir:facing} = aimed ? actionRay(p) : {origin:p, dir:direction(p.yaw,p.pitch)};
    let best = null, bestCost = Infinity;
    for (const it of this.items.values()) {
      if (this.waves && !this.mission && !this.headsRound && it.kind !== 'chalk') continue;
      if (it.onHatch && it.rackAt != null) continue;
      if ((it.kind !== 'shoot' && it.kind !== 'chalk' && !tableNade(it)) || it.holder >= 0 || it.grab || it.issuing || it.spent || it.fuseAt || it.awayUntil || it.y < -0.1 ||
          this.tick < (it.cool[p.seat] || 0) || Math.hypot(it.vx, it.vy, it.vz) >= PICKUP.slow) continue;
      const dx = it.x - origin.x, dy = it.y + 0.16 - origin.y, dz = it.z - origin.z;
      const distance = Math.hypot(dx, dy, dz);
      if (distance > pickupReach(it)) continue;
      if (!aimed && (it.onHatch
          ? Math.hypot(dx,dz) > 1.38 || Math.abs(dy) > 1.5
          : Math.hypot(dx,dz) > .56 || Math.abs(dy+.72) > 1.05)) continue;
      const dot = (dx * facing.x + dy * facing.y + dz * facing.z) / (distance || 1);
      if (aimed && dot < 0.82) continue;
      const cost = aimed ? (1 - dot) * 5 + distance * 0.07 : distance;
      if (cost >= bestCost) continue;
      if (distance > 0.05) {
        const dir = { x: dx / distance, y: dy / distance, z: dz / distance };
        if (surfaceHit(origin, dir, distance - 0.05, this.objects, this.tick / HZ, this.half, this.open, this.slab, [], this.trampY)) continue;
      }
      best = it; bestCost = cost;
    }
    if (best) {
      best.grab = { seat: p.seat, life: p.life, start: this.tick, aimed, ticks: aimed ? 27 : 8 };
      s.grab = best.id;
    }
  }

  stepGrabs() {
    for (const it of this.items.values()) {
      const g = it.grab;
      if (!g) continue;
      const s = this.seats[g.seat], p = s?.player;
      const from = p && g.aimed ? actionOrigin(p) : p;
      const valid = !this.trialGuest(g.seat) && s?.grab === it.id && p.alive && !p.bike && p.life === g.life && !this.held(g.seat) &&
        it.holder < 0 && !it.spent && !it.fuseAt && !it.awayUntil && Math.hypot(from.x - it.x, from.y - it.y - 0.16, from.z - it.z) <= pickupReach(it)+.25;
      if (valid && this.tick - g.start < g.ticks) continue;
      if (valid) {
        Object.assign(it, { holder: g.seat, thrownBy: -1, justGrabbed: true });
        if (it.onHatch) {
          it.onHatch = false;
          this.deal(it, Math.round(HZ*.35));
        }
        this.emit('pickup', { seat: g.seat, item: it.id });
      }
      if (s?.grab === it.id) delete s.grab;
      delete it.grab;
    }
    for (const s of this.seats) if (s) {
      if (s.grab && !this.items.has(s.grab)) delete s.grab;
      this.reachForItem(s, false);
    }
  }

  // A fallen player's weapon goes straight back to the rack. A teammate
  // can still swap weapons deliberately by dropping one and grabbing another.
  returnSurvivalGun(it) {
    delete it.reloadUntil;
    delete it.shotAt;
    const s=this.seats[it.holder];
    if (s?.autoFire?.gun===it) delete s.autoFire;
    Object.assign(it,{holder:-1,x:it.home.x,z:it.home.z,y:it.shelf || 0,
      vx:0,vy:0,vz:0,spin:0,thrownBy:-1,spent:false,lyingSince:0,awayUntil:0,
      ready:0,ammo:clipOf(it),cool:{}});
  }

  stepItems() {
    if (this.nadeEffects.length) this.nadeEffects = this.nadeEffects.filter(fx => this.tick < fx.end);
    const G = ITEM_GRAVITY, time = this.tick / HZ;
    const waveDeck = this.waveDeckHeight();
    for (const s of this.seats) if (s?.player && s.player.wings !== undefined && !this.worn(s.player.seat, 'wings')) { delete s.player.wings; endWings(s.player); } // (🦋 wings only with a bag on: not brought in from another room)
    for (const s of this.seats) if (s?.player && (s.player.phones !== undefined || s.player.loud !== undefined) && !this.worn(s.player.seat, 'phones')) { delete s.player.phones; delete s.player.loud; } // (🎧 and loud only with a pair on)
    for (const it of this.items.values()) {
      if (it.issuing) continue;
      if (it.reloadUntil && this.tick>=it.reloadUntil) {
        it.ammo=clipOf(it);
        delete it.reloadUntil;
      }
      if (it.loot && this.stepLoot(it)) continue;
      if ((it.stageSlot != null && !this.headsRound) || (it.kind==='chalk' && this.waves)) {
        if (it.holder < 0 && !it.awayUntil && it.rackAt == null && it.x === it.home.x && it.z === it.home.z && Math.abs(it.y - it.shelf) < .09) it.y = waveDeck;
        it.shelf = waveDeck;
      }
      if (it.awayUntil) {
        if (this.tick < it.awayUntil) continue;
        if (it.carried && tableNade(it)) {
          if (!this.goingHome.includes(it.id)) this.goingHome.push(it.id);
          continue;
        }
        Object.assign(it, { awayUntil: 0, y: it.shelf || 0 });
        if (it.kind === 'chalk' && it.chalkLeft === 0) it.chalkLeft = 1;
      }
      if (it.onHatch) {
        if (it.rackAt != null) {
          const t = Math.min(1, (this.tick-it.rackAt)/(HZ*.8));
          Object.assign(it,hatchPoint(it.stageSlot,t));
          if (t >= 1) it.rackAt = null;
        }
        continue;
      }
      if (it.rackAt != null) {
        const progress = Math.min(1, (this.tick - it.rackAt) / (HZ * .8));
        const lift = Math.max(0, Math.min(1, (progress - .22) / .62));
        it.y = (it.shelf || 0) - 1 + lift * lift * (3 - 2 * lift);
        if (progress < 1) continue;
        it.rackAt = null;
      }
      if (it.fuseAt && this.tick >= it.fuseAt) {
        this.detonate(it);
        continue;
      }
      // 🔫 A house gun (armory.mjs) left lying away from its slot goes back to
      // it; 🎒 a thing carried in from another room, left lying, goes home there.
      if ((it.house || it.carried) && it.holder < 0 && !(it.wearer >= 0) && !waveArt(it)) {
        const away = it.carried || Math.hypot(it.x - it.home.x, it.z - it.home.z) > 0.05 || Math.abs(it.y - (it.shelf || 0)) > 0.01;
        if (!away) it.lyingSince = 0;
        else if (!it.lyingSince) it.lyingSince = this.tick;
        else if (it.carried && this.tick - it.lyingSince > RACK_RETURN_SECONDS * HZ) {
          this.emit('dust', { at: { x: it.x, y: it.y, z: it.z } });
          if (!this.goingHome.includes(it.id)) this.goingHome.push(it.id);
          it.awayUntil = this.tick + 10 * HZ; // (out of sight until the server lists it at home)
          Object.assign(it, { y: -50, vx: 0, vy: 0, vz: 0 });
          continue;
        } else if (!it.carried && this.tick - it.lyingSince > RACK_RETURN_SECONDS * HZ) {
          this.emit('dust', { at: { x: it.x, y: it.y, z: it.z } });
          Object.assign(it, { x: it.home.x, y: it.shelf || 0, z: it.home.z, vx: 0, vy: 0, vz: 0, spin: 0, thrownBy: -1, lyingSince: 0 });
          if (it.kind === 'wings') it.hp = WINGS.hp; // (🦋 back in its place, mended)
          this.emit('dust', { at: { x: it.x, y: 0.2, z: it.z } });
          if (it.twin) this.deal(it);
          continue;
        }
      }
      if (it.wearer >= 0) {
        const p = this.seats[it.wearer]?.player;
        if (!p?.alive) {
          // A wearer who leaves or falls lets the bag go.
          if (p) this.unwear(it, p);
          else it.wearer = -1;
          continue;
        }
        const turn = eyeTurn(p);
        const wornAt = (x,y,z) => turn?.position({x,y,z}) ?? {x,y,z};
        if (it.kind === 'wrist') {
          if (p.tabFit && ++p.tabFit >= PAX_PULL_TICKS) delete p.tabFit;
          if (p.paxPull && ++p.paxPull >= PAX_PULL_TICKS) {
            const f=direction(p.yaw), r=direction(p.yaw-90);
            this.unwear(it,p);
            const [dx,dy,dz] = turn?.vector(f.x,0,f.z) ?? [f.x,0,f.z];
            Object.assign(it,wornAt(p.x+.42*f.x+.22*r.x, p.y-.42, p.z+.42*f.z+.22*r.z),
              {vx:1.6*dx+.5*p.vx, vy:.25+1.6*dy, vz:1.6*dz+.5*p.vz});
            this.emit('drop',{seat:p.seat,item:it.id});
            continue;
          }
          Object.assign(it, wornAt(p.x,p.y-.4,p.z), {vx:0, vy:0, vz:0});
          continue;
        }
        if (it.kind === 'phones') { Object.assign(it, wornAt(p.x,p.y-.1,p.z), {vx:0, vy:0, vz:0}); p.phones = it.tint; continue; }
        Object.assign(it, wornAt(p.x,p.y-.6,p.z), {vx:0, vy:0, vz:0});
        p.wings = it.hp;
        continue;
      }
      if (it.holder >= 0) {
        const p = this.seats[it.holder]?.player;
        if (!p || !p.alive) {
          if (this.survival && it.house && it.kind==='shoot') this.returnSurvivalGun(it);
          else if (p) this.release(it, p, 0, 0);
          else it.holder = -1;
          continue;
        }
        Object.assign(it, this.hand(p), { vx: 0, vy: 0, vz: 0 });
        continue;
      }
      // Ballistics: gravity, walls and solid objects, a bouncy floor.
      const previousY = it.y;
      if (!it.drifting) it.vy -= G * DT;
      const speed = Math.hypot(it.vx, it.vy, it.vz);
      if (it.spent || (!tableNade(it) && it.thrownBy >= 0 && speed >= 5)) {
        const dir = speed ? { x: it.vx / speed, y: it.vy / speed, z: it.vz / speed } : { x: 0, y: -1, z: 0 };
        const contact = this.projectileContact(it, dir, speed * DT, time, it.thrownBy);
        const wall = contact.surface, wallFirst = wall && wall.t < contact.at - .01;
        const owner = it.thrownBy;
        const pilot = contact.watcher;
        if (this.stageScheme === 'practice' && this.slab?.round && it.kind === 'shoot' &&
            owner >= 0 && speed >= 5 && !it.schemeContact && pilot?.ownerSeat === owner && !wallFirst) {
          it.schemeContact = true;
          const name = pilot.name || this.seats[owner]?.trainerName || this.trainerNameOf?.(owner);
          const sameThrower = it.schemeThrower === this.trainerEyeOf?.(owner);
          if (sameThrower && !it.schemeEligible) this.trainingDenied?.(owner);
          if (sameThrower && it.schemeEligible && this.startTraining(owner, {weapon:trainingWeapon(it)}, name, it, pilot)) {
            this.emit('practiceDown',{attacker:owner,at:{x:pilot.x,y:pilot.y,z:pilot.z}});
            it.thrownBy=-1; it.vx*=.15; it.vy=0; it.vz*=.15;
            continue;
          }
        }
        if (it.spent) {
          Object.assign(it, along(it, dir, wall ? Math.min(wall.t, contact.at) : contact.at));
          if (contact.balloon && !wallFirst) this.popBalloon(contact.balloon, it.thrownBy);
          if (wall || contact.body || contact.target || contact.watcher || contact.zombie || contact.wing || contact.balloon)
            this.breakGun(it, wallFirst ? {} : contact, dir);
          else if (it.y < -100) this.breakGun(it, null, dir);
          continue;
        }
        if (contact.zombie && !wallFirst) {
          Object.assign(it, along(it, dir, contact.at));
          this.hitCreature(contact.zombie, {...it, owner:it.thrownBy, thrown:true}, dir);
          it.thrownBy = -1;
          it.vx *= -.3; it.vz *= -.3; it.vy *= .3;
          continue;
        }
      }
      if (speed > 0.01) {
        // Sub-stepped swept motion; each contact reflects about the face it
        // met, keeping part of the bounce and most of the slide.
        const steps = Math.max(1, Math.ceil((speed * DT) / 0.2));
        for (let k = 0; k < steps; k++) {
          const sp = Math.hypot(it.vx, it.vy, it.vz);
          if (sp < 0.01) break;
          const dir = { x: it.vx / sp, y: it.vy / sp, z: it.vz / sp },
            travel = (sp * DT) / steps;
          const cover = this.slab?.trail ? this.walls : tableNade(it) || it.stageSlot != null
            ? this.walls.filter(b => !b.slab && !b.water) : (it.kind === 'chalk' || it.kind === 'shoot') ? this.waveSolids : [];
          const hit = surfaceHit(it, dir, travel, this.objects, time, this.half, null, this.slab?.round || this.slab?.fieldKey ? this.slab : null, cover, this.trampY);
          if (hit) {
            Object.assign(it, along(it, dir, Math.max(0, hit.t - 0.02)));
            const v = reflect({ x: it.vx, y: it.vy, z: it.vz }, hit.normal, 0.42, 0.85);
            Object.assign(it, { vx: v.x, vy: v.y, vz: v.z });
            // As the pool empties, gravity alone mustn't spin up resting cans.
            if (sp > G * DT || !waveArt(it))
              it.spin = (it.spin || 0) * 0.7 + sp * 0.4;
            if (sp > 3) this.emit('bounce', { item: it.id, at: { x: it.x, y: it.y, z: it.z } });
          } else Object.assign(it, along(it, dir, travel));
        }
      }
      const support = (it.kind === 'chalk' || it.kind === 'shoot') && paintPlatformAt(this.waveSolids,it.x,it.z,previousY,Infinity);
      let ground = this.slab?.trail ? trailY(it.z) : this.slab?.round ? bowlHeight(it.x, it.z, this.slab.round) : 0;
      // A gun dropped in the watercourse stays below the bridge.
      if (this.slab?.fieldKey) for (const b of this.walls)
        if (b.yMax <= previousY + .01 && b.yMax > ground && overLedge(b,it)) ground = b.yMax;
      // 🛤️ (A thing let fall on the bowl's walkway lies on its deck, if it came from above it.)
      const deck = this.walkway ? walkTop(it.x, it.z) : null;
      const terrain = Math.max(ground,support?.yMax ?? ground,deck !== null && previousY >= deck - .1 ? deck : ground);
      const restY = it.x === it.home.x && it.z === it.home.z ? Math.max(terrain, it.shelf || 0) : terrain;
      if (it.y <= restY) {
        it.y = restY;
        if (it.vy < -2.5) {
          it.vy *= -0.38;
          this.emit('bounce', { item: it.id, at: { x: it.x, y: 0, z: it.z } });
        } else it.vy = 0;
        it.vx *= 0.82;
        it.vz *= 0.82;
        it.spin *= 0.8;
        if (Math.hypot(it.vx, it.vz) < 0.2) it.vx = it.vz = 0;
      }
      const edge = this.walkway ? WALK.railAt : this.half; // 🛤️ (the bowl's walkway is roof too: a thing is kept inside its rail)
      it.x = Math.max(-edge + 0.5, Math.min(edge - 0.5, it.x));
      it.z = Math.max(-edge + 0.5, Math.min(edge - 0.5, it.z));
      if (this.slab?.round) { const far = Math.hypot(it.x, it.z), most = (this.walkway ? edge : this.slab.round) - 0.5; if (far > most) { it.x *= most / far; it.z *= most / far; } } // ⭕ (a round roof: kept on the disc, not in a corner of its square)
      // A thrown item hits the first other player it reaches while fast.
      if (it.thrownBy >= 0 && !tableNade(it)) {
        const struck = Math.hypot(it.vx, it.vy, it.vz) >= 5 && this.targets.find((t) =>
          it.x > t.box.xMin - 0.2 && it.x < t.box.xMax + 0.2 && it.z > t.box.zMin - 0.2 && it.z < t.box.zMax + 0.2 && it.y < t.box.yMax + 0.2);
        if (struck) {
          if (it.effect === 'explode') this.detonate(it);
          else {
            this.strike(struck, it.thrownBy, 30, it);
            it.vx *= -0.3;
            it.vz *= -0.3;
            it.thrownBy = -1;
          }
        } else if (Math.hypot(it.vx, it.vy, it.vz) < 5) it.thrownBy = -1;
        else
          for (const o of this.seats.filter(Boolean)) {
            const q = o.player;
            if (q.seat === it.thrownBy || !q.alive) continue;
            const b = bodyBox(q), at = bodyLocal(q,it);
            if (at.x > b.xMin - 0.2 && at.x < b.xMax + 0.2 && at.z > b.zMin - 0.2 && at.z < b.zMax + 0.2 && at.y > b.yMin && at.y < b.yMax + 0.2) {
              const d = Math.hypot(it.vx, it.vz) || 1;
              if (it.effect === 'explode') {
                this.detonate(it);
                break;
              }
              this.hit(q, it.thrownBy, 30, { x: it.vx / d, y: 0.3, z: it.vz / d }, 7, it.id);
              it.vx *= -0.3;
              it.vz *= -0.3;
              it.thrownBy = -1;
              break;
            }
          }
      }
      // Run over it to pick it up, one item per hand (not while its fuse burns). 🦋 Wings go on the back, one bag a back, whatever is in the hand.
      if ((this.balloons || this.waves) && it.kind === 'chalk') continue;
      if (this.balloons && (it.kind === 'shoot' || tableNade(it))) continue;
      // 🛤️ (Up on the bowl's walkway and its bank a thing is as high as the lip: it is taken by a body standing level with it, as on a wave's deck.)
      if (it.loot) continue; // Quest drops require a deliberate pickup.
      const raised = berettaId(it.id) || !!this.slab?.trail || !!this.slab?.fieldKey || it.stageSlot != null || (this.walkway && it.y >= PICKUP.under) || (it.kind === 'wrist' && this.slab?.ship);
      if (!it.fuseAt && !it.spent && (raised || it.y < PICKUP.under) && Math.hypot(it.vx, it.vy, it.vz) < PICKUP.slow)
        for (const o of this.seats.filter(Boolean)) {
          const q = o.player, bag = it.wearer === -1;
          if (this.jungle && it.id !== jungleGun(q.seat)) continue;
          if (this.trialGuest(q.seat) || q.remote!=null) continue;
          // A dropped wrist can land inside its owner's reach. Step away before reclaiming it.
          if (it.kind === 'wrist' && it.droppedBy === q.seat) {
            if (Math.hypot(q.x-it.x, q.z-it.z) < 1.5) continue;
            delete it.droppedBy;
          }
          if (!q.alive || (bag ? this.worn(q.seat, it.kind) : this.held(q.seat)) || this.tick < (it.cool[q.seat] || 0)) continue;
          // Reach floating paint and chalk from the waterline as well as from below.
          const paintTool = it.kind === 'spraypaint' || waveArt(it);
          const diving = this.slab?.ship && q.swimming && !q.seaTicks;
          if ((it.kind === 'wrist' || paintTool) && ((!q.onGround && !diving) || (q.bike && !(paintTool && canRideAndPaint(q))))) continue;
          const swimming = diving && (paintTool || it.kind === 'wrist');
          if (swimming) {
            if (it.y < q.y - CFG.eyeHeight - PICKUP.under || it.y > q.y + PICKUP.under) continue;
          } else if ((raised || it.kind === 'wrist' || paintTool) && Math.abs(it.y - (q.y - CFG.eyeHeight)) >= PICKUP.under) continue;
          if (Math.hypot(q.x - it.x, q.z - it.z) < (swimming || it.kind === 'wrist' ? 1.5 : PICKUP.reach)) {
            if (it.kind === 'wrist') { it.wearer = q.seat; q.tabFit = 1; delete it.droppedBy; }
            else if (it.kind === 'phones') { it.wearer = q.seat; q.phones = it.tint; }
            else if (bag) { it.wearer = q.seat; q.wings = it.hp; }
            else it.holder = q.seat;
            it.thrownBy = -1;
            this.emit('pickup', { seat: q.seat, item: it.id });
            break;
          }
        }
    }
    if (this.balloons || this.waves) this.stepGrabs();
  }

  // One pulse to the first surface or actor. The endpoint travels with the
  // shot event so every viewport draws the same segment.
  railShot(from, dir, owner, weaponId) {
    // 👹 A pulse lands on the command, before aimHeads; and the server sets this.zombies to the horde's walkers alone each tick (server.mjs), so the heads are stood among them here first, or a pulse dead on a head passes through it (2026-12-03, @jeffrey: "why doesnt $867 destroy enemies yet?").
    this.aimHeads();
    let travel = RAIL_RANGE;
    for (const wall of this.walls) {
      if (!wall.water && !wall.slab && wall !== flowerFoot) travel = Math.min(travel, rayBox(from, dir, wall, travel));
    }
    const contact = this.projectileContact(from, dir, travel, this.tick / HZ, owner, owner, true);
    const { surface, at, target, watcher, zombie, wing } = contact;
    const blocked = surface && (target || watcher || zombie || wing || contact.balloon ? surface.t < at - 0.01 : surface.t <= at);
    const end = along(from, dir, blocked ? surface.t : at);
    if (!blocked) this.roundImpact({ ...end, owner, weaponId }, dir, contact);
    return end;
  }

  roundImpact(b, dir, { body, target, watcher, zombie, wing, tore, balloon, device, lens, fan=-1 }) {
    if (lens) {
      const {key,x,y,z} = lens;
      this.offlineEyes.set(key,this.tick + Math.ceil(DRONE_RESPAWN_MS*HZ/1000));
      this.emit('downed',{eye:'lens:'+key,attacker:b.owner,at:{x,y,z}});
      b.dead = true;
      return;
    }
    // 🛸 A body's device a round meets comes apart as a drone does, in one (it is a hand across: no fan of it is picked out), and its body is told (server.mjs deviceDown). `device`: whose it was; no score is kept of it.
    if (device) {
      const at = { x: device.x, y: device.y, z: device.z };
      this.devices = this.devices.filter((v) => v !== device);
      this.deviceDown?.(device.seat);
      this.emit('downed', { eye: `device:${device.seat}`, device: device.seat, attacker: b.owner, at });
      b.dead = true;
    }
    if (balloon) { this.popBalloon(balloon, b.owner); b.dead = true; }
    if (wing) { this.tearWings(wing, b.owner, b); b.dead = true; }
    if (tore) this.tearWings(tore, b.owner, b);
    if (target) {
      // The top of it is its head: a round there counts for everything.
      const head = b.y > target.box.yMax - 0.35;
      this.strike(target, b.owner, head ? 100 : 34, b);
      b.dead = true;
    }
    if (zombie && this.hitCreature(zombie, b, dir, fan)) b.dead = true;
    if (watcher) {
      if (fan>=0) {
        watcher.lostFans=(watcher.lostFans || 0) | (1<<fan);
        this.droneFanLost?.(watcher.eye,watcher.lostFans);
        this.emit('fanLost',{eye:watcher.eye,fan,at:{x:b.x,y:b.y,z:b.z}});
        b.dead=true;
        if (watcher.lostFans!==15) return;
      }
      // 🚁 A drone a round meets goes up in a burst; its watcher is set down again (client.mjs 'downed').
      this.emit('blast', { at: { x: watcher.x, y: watcher.y, z: watcher.z }, seat: b.owner });
      this.emit('downed', { eye: watcher.eye, attacker: b.owner, at: { x: watcher.x, y: watcher.y, z: watcher.z } });
      this.watchers = this.watchers.filter((w) => w !== watcher);
      b.dead = true;
    }
    // 🧊 On the ice the Beretta takes three rounds to the body, or one to the head (2026-12-26, @jeffrey). It shoves as it hurts. A body still arriving is only shoved.
    const wound = body && b.slug && this.focusedBowl && (body.skyEntry ? 0
      : bodyLocal(body,b).y > body.y - NECK ? BERETTA.head : BERETTA.body);
    if (Number.isFinite(wound) && wound < body.health) {
      const flat = Math.hypot(dir.x, dir.z) || 1;
      body.vx += dir.x / flat * BERETTA.push;
      body.vz += dir.z / flat * BERETTA.push;
      body.vy = Math.max(body.vy, BERETTA.lift);
      body.onGround = false;
      if (body.pole?.top) { delete body.pole; body.poleCooldown = HZ / 2; }
      if (wound) {
        this.emit('hit', { seat: body.seat, attacker: b.owner, item: null, dmg: wound, at: { x: body.x, y: body.y - 0.5, z: body.z } });
        this.damage(body.seat, wound, b.owner);
      }
      this.emit('slugbump', { seat: body.seat, attacker: b.owner, at: { x: b.x, y: b.y, z: b.z } });
      b.dead = true;
      return;
    }
    if (body) {
      // 🏙️ Instagib: any round that meets a body ends it, and the body comes apart.
      const local = bodyLocal(body,b), head = local.y > body.y - NECK, zone = localHitZone(body,local);
      this.hit(body, b.owner, 100, dir, 6, null);
      if (head) this.emit('headshot', { seat: body.seat, attacker: b.owner });
      if (!body.alive && body.seat !== b.owner) this.streak(b);
      // 🎯 A round from the room beside: the kill is its shooter's, there (server.mjs credits it).
      if (!body.alive && b.owner < 0 && b.from) this.credits.push({ from: b.from, by: b.by });
      if (!body.alive) {
        body.gibbed = true;
        this.stain(body.x, body.z, 1.2, dir,body.y);
        this.emit('gib', { seat: body.seat, attacker: b.owner, kind: 'shot', zone,
          at: { x: body.x, y: body.y - 0.8, z: body.z }, hit: { x: b.x, y: b.y, z: b.z }, dir: { x: dir.x, y: dir.y, z: dir.z } });
      }
      b.dead = true;
    }
  }

  // The stone's loan only touches flower ink. Misses die on the bank or
  // after a second, without breaking glass, ricocheting or leaving the room.
  stepFlowerRound(b) {
    if (!this.flower || flowerStage(this.flower) === 'down' || this.tick-b.born >= HZ) {
      b.dead = true;
      return;
    }
    // A locked loan round follows its moving triangle until it breaks.
    // The shot still has to reach paint, and cannot turn back after a miss.
    let dir={x:b.vx/ROUND_SPEED, y:b.vy/ROUND_SPEED, z:b.vz/ROUND_SPEED};
    if (b.follow) {
      const aim=sightDirection(this.flowerTarget(b.follow),b);
      if (aim && aim.x*dir.x+aim.y*dir.y+aim.z*dir.z>.85) {
        dir=aim;
        b.vx=aim.x*ROUND_SPEED; b.vy=aim.y*ROUND_SPEED; b.vz=aim.z*ROUND_SPEED;
      } else delete b.follow;
    }
    let at = ROUND_SPEED*DT, part = null;
    for (const p of this.flowerParts()) {
      const d = actorRay(b,dir,p,at);
      if (d < at) { part=p; at=d; }
    }
    const surface = surfaceHit(b,dir,at,this.objects,this.tick/HZ,this.half,this.open,this.slab,this.roundSolids(b),this.trampY);
    if (surface) { b.dead = true; return; }
    Object.assign(b,along(b,dir,at));
    if (part) {
      b.dead = true;
      this.hitFlower(part,b,dir);
    }
  }

  // Bullets after oskiewar: no clock on a round, it ricochets off every
  // surface until it meets a body (or another round, which cancels both),
  // sub-stepped so it never tunnels; the shooter is safe from it only for a
  // moment. Headshots kill.
  stepBullets() {
    const time = this.tick / HZ;
    this.healGlass(); // 🪞
    for (const b of this.bullets) {
      b.px = b.x;
      b.py = b.y;
      b.pz = b.z;
      if (this.jungle) { this.jungle.pellet(this,b); continue; }
      if (isFlowerGun(b.weaponId)) { this.stepFlowerRound(b); continue; }
      let speed = Math.hypot(b.vx, b.vy, b.vz);
      const steps = Math.max(1, Math.ceil((speed * DT) / 0.25));
      for (let k = 0; k < steps && !b.dead; k++) {
        const dir = { x: b.vx / speed, y: b.vy / speed, z: b.vz / speed },
          travel = (speed * DT) / steps;
        const contact = this.projectileContact(b, dir, travel, time, this.tick < b.safeUntil ? b.owner : null, b.owner, true);
        const { target, watcher, surface, at, zombie, wing } = contact;
        // 🐻 Until 2026-12-27 a round went through Raxbear as if she were not there.
        const cat = this.catHere && this.cat ? this.cat.ray(b, dir, travel) : Infinity;
        if (cat < at && cat < (surface?.t ?? Infinity)) {
          Object.assign(b, along(b, dir, cat));
          this.shootCat(b, dir);
          b.dead = true;
          break;
        }
        // (A target is solid too: met at the same spot, the target takes the round.)
        if (surface && (target || watcher || zombie || wing || contact.balloon ? surface.t < at - 0.01 : surface.t <= at)) {
          Object.assign(b, along(b, dir, Math.max(0, surface.t - 0.02)));
          // 🪞 A round that breaks the glass by the mat is spent on it (glass.mjs); where the glass is already gone the round flies on through the rim.
          if (this.glassBox && glassAt(b)) {
            if (this.breakGlass(b, dir)) { b.dead = true; break; }
            if (this.glassBrokenAt != null) { Object.assign(b, along(b, dir, (GLASS.thick + 0.3) / Math.max(0.2, Math.abs(dir.x * glassNormal.x + dir.z * glassNormal.z)))); continue; }
          }
          const v = reflect({ x: b.vx, y: b.vy, z: b.vz }, surface.normal);
          if (b.slug) {
            const kept = glances(b, dir, surface.normal);
            if (!kept) {
              const { x, y, z } = surface.normal;
              this.emit('slughit', { at: { x: b.x, y: b.y, z: b.z }, n: { x, y, z } });
              if (y > .7 && Math.abs(b.y) < .2) this.mark(b.x,b.z,3,0,0,1,null);
              b.dead = true;
              break;
            }
            v.x *= kept; v.y *= kept; v.z *= kept;
            speed *= kept;
          }
          Object.assign(b, { vx: v.x, vy: v.y, vz: v.z });
          b.bounces++;
          this.emit('ricochet', { at: { x: b.x, y: b.y, z: b.z } });
          if (surface.normal.y > .7) {
            const board=paintPlatformAt(this.walls,b.x,b.z,b.y);
            if(board || Math.abs(b.y)<.2) this.mark(b.x,b.z,3,0,0,1,board);
          } // (off the floor: it leaves a pock there)
          continue;
        }
        Object.assign(b, along(b, dir, at));
        this.roundImpact(b, dir, contact);
      }
      // 🌐 Over an open side, into the room beside (server.mjs takes it on, there or on another host).
      const side = b.dead ? null : b.x > this.half ? 'east' : b.x < -this.half ? 'west' : b.z > this.half ? 'north' : b.z < -this.half ? 'south' : null;
      const place = !b.dead && this.routeRound?.(b);
      if (place || (side && this.open?.includes(side))) {
        // (Who fired it, and from where: its first room, however many seams it has crossed.)
        this.outbound.push({ side, place, x: b.x, y: b.y, z: b.z, vx: b.vx, vy: b.vy, vz: b.vz, bounces: b.bounces,
          by: b.by ?? this.nameOf?.(b.owner) ?? null, from: b.from ?? (b.owner >= 0 ? { seat: b.owner } : null) });
        b.dead = true;
      }
      // (Off a platform a round flies on into the open a good way before it is gone.)
      const out = this.half + (this.slab ? 60 : 5);
      if (b.bounces > 16 || Math.abs(b.x) > out || Math.abs(b.z) > out || b.y > 80 || b.y < FALL_Y) b.dead = true;
    }
    // Rounds from different players that meet in the air cancel each other.
    for (let a = 0; !this.jungle && a < this.bullets.length; a++)
      for (let c = a + 1; c < this.bullets.length; c++) {
        const p = this.bullets[a], q = this.bullets[c];
        if (p.dead || q.dead || p.owner === q.owner || isFlowerGun(p.weaponId) || isFlowerGun(q.weaponId)) continue;
        // Closest approach during this tick, so fast rounds can't pass through each other.
        const r0 = [p.px - q.px, p.py - q.py, p.pz - q.pz],
          dr = [p.x - q.x - r0[0], p.y - q.y - r0[1], p.z - q.z - r0[2]];
        const dd = dr[0] * dr[0] + dr[1] * dr[1] + dr[2] * dr[2];
        const u = dd ? Math.max(0, Math.min(1, -(r0[0] * dr[0] + r0[1] * dr[1] + r0[2] * dr[2]) / dd)) : 0;
        if (Math.hypot(r0[0] + dr[0] * u, r0[1] + dr[1] * u, r0[2] + dr[2] * u) < 0.6) {
          p.dead = q.dead = true;
          this.emit('cancel', { at: { x: (p.x + q.x) / 2, y: (p.y + q.y) / 2, z: (p.z + q.z) / 2 } });
        }
      }
    this.bullets = this.bullets.filter((b) => !b.dead);
  }

  get count() {
    return this.seats.filter(Boolean).length;
  }

  // Freeze a field's result while its players read the score. The host
  // returns the room to Raxbowl together, even if one player leaves first.
  get fieldReturnAt() {
    if (!this.slab?.fieldKey) return 0;
    if (this.survival) return this.survival.returnAt(this.tick);
    return this.phase==='finished' ? this.until : 0;
  }

  // Many players share one room. The second arrival starts a match; anyone
  // after that drops into the match already running instead of resetting it.
  join(dropIn = false) {
    const seat = this.seats.indexOf(null);
    if (seat < 0) return -1;
    const fresh = this.fresh(seat);
    const player = dropIn && !this.arena ? { ...skyEntry(fresh), respawnTick: this.tick } : fresh;
    this.seats[seat] = { player, ack: 0, queue: [], last: {}, joinedAt: this.tick };
    this.jungle?.equip(this);
    this.bowlBall?.assign(this.seats[seat]);
    if (player.skyEntry) this.seats[seat].entryUntil = this.tick + 5*HZ;
    // Someone arriving never moves or stops whoever is already here: the
    // match is simply on (a round that ends still resets, with its countdown).
    if (this.count === 2 && this.phase === 'waiting') {
      if (!this.waves) this.clearDecals();
      this.phase = 'playing';
    }
    this.parkBowlBoard(seat);
    this.parkBikes();
    return seat;
  }

  // One shared deck per body. Park just to the right of the walk into
  // the bowl, clear of the landing.
  parkBowlBoard(seat) {
    if (this.focusedBowl || (this.soccer && this.stageScheme === 'practice')) return;
    if (!BARE_STAGE || !PLAIN_ROOF || (this.stageScheme !== 'practice' && this.stageScheme !== TRAINING)) return;
    if (this.bikes.some(b => b.bowlSeat === seat)) return;
    this.bikes = this.bikes.filter(b => !b.washed || b.rider >= 0 || isRollerSkates(b));
    const {x, z, yaw} = spawnPoint(seat, this.half);
    const f = direction(yaw);
    const home = {x:x + 2.55*f.x + .85*f.z, z:z + 2.55*f.z - .85*f.x, y:CFG.eyeHeight, yaw};
    this.bikes.push({id:`skateboard-bowl-${++this.bikeId}`, bowlSeat:seat, ...home, home, rider:-1, vy:0, lidAt:-999});
  }

  removeBowlBoard(seat) {
    const assigned = this.bikes.find(b => b.bowlSeat === seat);
    if (!assigned) return;
    // Anyone can step on any deck. Keep another player's ride intact,
    // even if the two players traded boards.
    const remove = this.bikes.find(b => b.bowlSeat != null && b.rider === seat) ||
      (assigned.rider < 0 ? assigned : this.bikes.find(b => b.bowlSeat != null && b.rider < 0));
    if (!remove) return;
    assigned.bowlSeat = remove.bowlSeat;
    assigned.home = remove.home;
    this.bikes.splice(this.bikes.indexOf(remove), 1);
  }

  // Only the furnished stage has fixed board bays.
  parkBikes() {
    if (this.shop || this.focusedBowl) return;
    if (!BARE_STAGE && (this.stageScheme === 'practice' || this.stageScheme === TRAINING)) {
      for (const {id, ...at} of WHEEL_BAYS) {
        if (this.bikes.some(b => b.id === id)) continue;
        const home = {...at, y:CFG.eyeHeight};
        this.bikes.push({id, ...home, home, rider:-1, vy:0, lidAt:-999});
      }
    }
  }

  // Old saves can contain cabin bikes. If a ride disappears, put its
  // rider back on foot. Never infer a new vehicle from a player flag.
  reconcileBoardRiders() {
    if (!this.bikes.every(isRideBoard)) this.bikes = this.bikes.filter(isRideBoard);
    for (const s of this.seats) {
      const p = s?.player;
      if (!p?.bike) continue;
      if (p.monowheel && this.bikes.some(b => b.rider === p.seat &&
          boardType(b) === p.monowheel.type && isRollerSkates(b) === !!p.monowheel.skates)) continue;
      p.bike = false;
      delete p.monowheel;
      clearBikeTricks(p);
    }
  }

  releaseBike(b, p) {
    Object.assign(b, { x: p.x, y: p.y, z: p.z, yaw: bikeYaw(p), rider: -1, vy: 0, lidAt: this.tick });
    if (p.monowheel?.type === 'skateboard' && !p.monowheel.skates) b.coast = coastingBoard(b, p);
  }

  // Each tick, follow the rider, coast or fall. Lost vehicles return home.
  stepBikes(seaSeconds) {
    this.parkBikes();
    this.reconcileBoardRiders();
    const slab = this.walls.find((b) => b.slab);
    for (const b of this.bikes) {
      const p = b.rider >= 0 ? this.seats[b.rider]?.player : null;
      if (p?.bike && p.alive) { if (b.drifting) b.drifting = false; b.x = p.x; b.y = p.y; b.z = p.z; b.yaw = bikeYaw(p); b.vy = 0; continue; }
      if (b.drifting) continue;
      if (b.rider >= 0) { b.rider = -1; b.lidAt = this.tick; }
      if (b.backAt) { if (this.tick >= b.backAt) { Object.assign(b, b.home || {}, { vy: 0, backAt: 0 }); } continue; }
      if (!b.coast && !b.vy && boardType(b) === 'skateboard' && onSkateBank(b, slab?.round)) {
        b.coast = coastingBoard(b);
      }
      if (b.coast) {
        // Use the same bank, air and collision step as a ridden skateboard.
        const next = move(b.coast, { yaw: b.yaw, pitch: 0, buttons: 0 },
          this.objects, this.tick / HZ, this.walls, false, this.open, this.half, null, null, seaSeconds);
        Object.assign(b, { x: next.x, y: next.y, z: next.z, yaw: next.yaw, vy: next.vy });
        const stopped = next.onGround && !next.monowheel?.speed && !onSkateBank(next, slab?.round);
        if (stopped || next.swimming || next.y < FALL_Y + 6 || !next.monowheel) delete b.coast;
        else b.coast = next;
        continue;
      }
      const feet = b.y - CFG.eyeHeight;
      let floor = slab && !(onSlab(slab, b.x, b.z) && feet > -0.5) ? FALL_Y - CFG.eyeHeight : 0;
      if (slab?.round && onSlab(slab, b.x, b.z) && feet >= -.5) floor = bowlHeight(b.x,b.z,slab.round);
      if (this.trampBowl && inTrampBowl(b.x,b.z) && feet >= -.5) {
        floor = this.trampY + trampBank(b.x,b.z);
        if (b.y < floor+CFG.eyeHeight) b.y = floor+CFG.eyeHeight;
      }
      for (const w of [...this.walls, ...objectBoxes(this.objects, this.tick / HZ)]) if (!w.ceiling && !w.slab && b.x >= w.xMin && b.x <= w.xMax && b.z >= w.zMin && b.z <= w.zMax && w.yMax <= feet + 0.3) floor = Math.max(floor, w.yMax);
      const rest = floor + CFG.eyeHeight;
      if (b.y > rest + 0.001) { b.vy -= CFG.gravity * DT; b.y = Math.max(rest, b.y + b.vy * DT); if (b.y === rest) b.vy = 0; }
      else b.vy = 0;
      if (b.y < FALL_Y + 6 && b.home) b.backAt = this.tick + HZ * 4; // (at the street: back where it was parked, in a while)
    }
  }

  // A seat passes to a new connection of the same person, body and all. The
  // newcomer counts its commands from one, so the count kept for the old
  // connection goes: left standing, every command up to it was dropped and
  // the body would not move until the new count had passed the old.
  handover(seat) {
    const s = this.seats[seat];
    this.rc?.release(s);
    if (!s) return;
    // (lingerUntil: a death being watched from heaven is let go with the screen that watched it, else a body handed to nobody, a drone taken mid-fall, stayed down the whole LINGER_MOST: 2026-12-05, @jeffrey: "i just swapped to drone while dying / falling and now my body got stuck … please make sure that can't happen")
    Object.assign(s, { ack: 0, queue: [], last: {}, lingerUntil: 0 });
    if (this.competitive) {
      s.budget = s.quiet = 0;
      delete s.autoFire;
      delete s.link;
    }
    // A new driver has no access to the previous driver's private print.
    if (!s.player.alive && s.player.midlife) {
      delete s.player.midlife;
      s.player.respawnAt = this.tick + 1;
    }
    clearFootwork(s.player);
    clearBikeTricks(s.player);
    s.player.inputEpoch = (s.player.inputEpoch || 0) + 1;
  }

  // A departure only stops the match when it leaves one player alone.
  leave(seat) {
    this.rc?.release(this.seats[seat],true);
    this.duel.leave(seat);
    if (this.training?.seat === seat) this.setStageScheme('practice');
    this.chalking[seat] = false;
    const watch = this.worn(seat,'wrist');
    if (watch && this.seats[seat]) this.unwear(watch,this.seats[seat].player);
    this.removeBowlBoard(seat);
    if (this.flower) {
      this.flowerWaiting.delete(this.seats[seat]);
      const gun = this.held(seat);
      if (isFlowerGun(gun?.id)) this.returnFlowerGun(gun);
      this.bullets = this.bullets.filter(b => b.owner !== seat || !isFlowerGun(b.weaponId));
    }
    if (this.survival) {
      const gun=this.held(seat);
      if (gun?.house && gun.kind==='shoot') this.returnSurvivalGun(gun);
      this.bullets=this.bullets.filter(b=>b.owner!==seat);
      if (this.count===1) this.survival.reset(this);
    }
    this.seats[seat] = null;
    if (this.jungle) {
      this.bullets = this.bullets.filter(b => b.owner !== seat);
      this.jungle.equip(this);
    }
    if (this.officePatrol.phase) this.updateOffice();
    this.rockets = this.rockets.filter((r) => r.owner !== seat);
    for (const it of this.items.values()) if (it.holder === seat) it.holder = -1;
    if (!this.count) {
      this.clearFlower();
      if (this.stageScheme === 'flying-heads') this.resetWaves();
      this.clearDecals();
    }
    if (this.count >= 2 || this.arena || (this.count && this.fieldReturnAt)) return;
    this.phase = 'waiting';
    if (this.survival) return;
    this.winner = null;
    this.rockets = [];
    // Whoever is left keeps walking where they stand; only the score goes.
    for (const s of this.seats.filter(Boolean)) Object.assign(s.player, {score:0, ...(this.inOffice(s.player) ? {} : {health:100})});
  }

  clearDecals() {
    this.clearOnNextRun = false;
    this.stains = [];
    this.stainsNew = true;
    this.decalEpoch++;
    this.decalStartId = this.eventId;
  }

  reset() {
    this.duel.reset();
    this.obby = null;
    if (this.loot.length) this.setLoot([]);
    this.clearFlower();
    this.officePatrol.reset();
    this.clearDecals();
    this.phase = 'countdown';
    this.until = this.tick + 3 * HZ;
    this.winner = null;
    this.rockets = [];
    for (const s of this.seats.filter(Boolean)) {
      const spot = this.returnPose(s.player);
      s.player = this.fresh(s.player.seat, s.player.life + 1);
      if (spot) this.restorePose(s, spot);
      // Consume already received input so it cannot fire in the new round.
      s.ack = Math.max(s.ack, ...s.queue.map((c) => c.seq));
      s.queue = [];
      s.last = {};
      delete s.autoFire;
    }
  }

  input(seat, commands) {
    const s = this.seats[seat];
    if (!s || !Array.isArray(commands) || commands.length > INPUT_BATCH) return;
    let active = false;
    for (const raw of commands) {
      const c = command(raw);
      if (
        !c ||
        c.seq <= s.ack ||
        c.seq > s.ack + HORIZON ||
        s.queue.length >= INPUT_QUEUE ||
        s.queue.some((q) => q.seq === c.seq)
      )
        continue;
      // Older controllers send fire for the built-in rocket launcher.
      // On the trail both triggers operate the same loaned shotgun.
      if (this.jungle && c.fire) { c.fire = false; c.use = true; }
      if (commandActive(c)) active = true;
      if (c.rcDrive) {
        // Bind a packet to the car and turn that received it. Even a
        // rejected packet consumes its sequence without moving the body.
        const {seq,fwd,right,buttons,jumpPressed}=c;
        const driving = this.rc && s.player.rcDrive && raw.bowlTurn===this.bowlTurn;
        s.queue.push({seq,rcDrive:true,...(driving && {fwd,right,buttons,jumpPressed,
          remote:s.player.remote,bowlTurn:this.bowlTurn})});
        continue;
      }
      // Check both on arrival and when consumed. A queued command must
      // never become valid by guessing the next turn before a rematch.
      if (this.competitive) {
        c.bowlTurn = raw.bowlTurn === this.bowlTurn ? this.bowlTurn : -1;
        // Touch translates a tap into angles before submission. Only the
        // shared NPC assists can request a target, resolved by the server.
        delete c.sight;
        if (!this.flower && !this.headsRound) delete c.lock;
      }
      if (s.trial || this.shop) {
        // Both movement transports enter here. Keep only locomotion,
        // camera and jumping (including the obby's ledge grip).
        const {seq,fwd,right,yaw,pitch,buttons,jumpPressed,posturePress,freeWalk,outside,focusZoom,dashPressed,snow,to}=c;
        s.queue.push({seq,fwd,right,yaw,pitch,buttons,jumpPressed,posturePress,freeWalk,outside,focusZoom,dashPressed,...(snow && {snow:true}),...(to && {to}),
          ...(c.barDrop && {barDrop:true})});
        if (s.trial && !(c.snow && this.snowFight) && (c.use || c.bike || c.stageScheme || c.chalk || c.drop)) this.handleNeeded?.(seat);
      } else if (this.focusedBowl || (!this.competitive && this.stageScheme &&
          raw.bowlTurn !== undefined && raw.bowlTurn !== this.bowlTurn)) {
        // A delayed input can cross both edges of a short pause.
        s.queue.push(bowlMovement(c, this.focusedBowl === ICE_BOWL));
      } else s.queue.push(c);
    }
    s.queue.sort((a, b) => a.seq - b.seq);
    return active;
  }

  // 🚶 A body set down from another room lived `ticks` on the way, steered
  // by commands that are still to come: they are run when they arrive.
  owe(seat, ticks) {
    const s = this.seats[seat];
    if (!s) return;
    s.owed = true;
    s.quiet = 0;
    s.budget = Math.max(s.budget || 0, Math.min(INPUT_GRACE + 1, Math.max(0, ticks)));
  }

  // 🙀 Something at `at` that could frighten the cat: she decides (raxbear.mjs scare), and if she bolts everyone hears her.
  // 🐻 A hand on her, if one can reach: what she made of it, or nothing.
  strokeCat(p) {
    const took = this.cat && this.catHere && this.cat.pet(p);
    if (took) this.emit('pet', { seat: p.seat, took, at: catAt(this.cat) });
    return took || null;
  }
  // 🔫 A round has met her: she comes apart where she is, and some seconds later she is found somewhere else, whole.
  shootCat(b, dir) {
    const { x, y, z } = catAt(this.cat), mm = n => Math.round(n * 1000) / 1000;
    this.cat = null;
    this.catBack = this.tick + BERETTA.back * HZ;
    this.emit('catgib', { at: { x: mm(x), y: mm(y), z: mm(z) }, hit: { x: mm(b.x), y: mm(b.y), z: mm(b.z) }, dir: { x: mm(dir.x), y: mm(dir.y), z: mm(dir.z) }, attacker: b.owner });
  }
  scareCat(at, kind) {
    const said = this.cat && this.catHere && this.cat.scare(at, kind);
    if (said) this.emit('cat', { say: said, at: catAt(this.cat) });
  }
  emit(type, fields) {
    if (type === 'downed') this.droneDown?.(fields);
    if (FRIGHT[type] && fields?.at && this.cat) this.scareCat(fields.at, type);
    this.onAction?.(type, fields);
    this.events.push({ id: ++this.eventId, tick: this.tick, type, ...fields });
    this.events = this.events.slice(-32);
  }

  step() {
    // ✂️🧱 (A warned cut's or addition's tick has come: cuts.mjs.)
    if (this.cuts.length && cutsDone(this.cuts, this.tick).length !== this.cutsNow.length) this.cutsNow = cutsDone(this.cuts, this.tick);
    if (this.adds.length && cutsDone(this.adds, this.tick).length !== this.addsNow.length) this.addsNow = cutsDone(this.adds, this.tick);
    this.tick++;
    if (this.fieldReturnAt) return;
    if (this.paintFlights.length) {
      let keep=0;
      for (const drop of this.paintFlights) {
        if (drop.tick>this.tick) this.paintFlights[keep++]=drop;
        else this.bowlPaint?.spray(null,drop.point,drop.ink,drop.seed,drop.distance);
      }
      this.paintFlights.length=keep;
    }
    if (this.obby && this.tick >= this.obby.until) {
      const won=this.obby.summitAt!=null && this.obby.song!=='fire';
      this.obby=null;
      if (won && !this.competitive) this.popWings();
    }
    if (this.flower) {
      if (this.flowerWaiting.size) this.lendFlowerGuns();
      if (this.tick >= Math.round(resetAt(this.flower)*HZ)) {
        this.clearFlower();
      } else if (!this.flower.rooted && flowerSize(this.flower,this.tick/HZ) === 1 &&
          !this.seats.some(s => s?.player.alive && inFlowerFoot(bodyBox(s.player))))
        this.flower = {...this.flower,rooted:true};
    }
    for (const [key,until] of this.offlineEyes) if (this.tick >= until) this.offlineEyes.delete(key);
    const seaSeconds = this.slab?.ship ? this.now()/1000 : null;
    const course = seaSeconds == null ? null : voyage(seaSeconds,this.focusedBowl,!!this.trampBowl);
    this.trampY = this.trampBowl && course ? trampFloor(course) : undefined;
    const front = course?.wash;
    this.obby?.followPool(this.tick,front);
    if (!course) this.looseSkims.length = 0;
    else if (this.looseSkims.length) this.stepLooseSkims(course);
    if (seaSeconds != null && this.bowlPaint) {
      // Weather the marble once under the foam, never on reconnect.
      const {cycle: wash, age} = tide(seaSeconds-WASH_AT);
      if (this.lastWash != null && wash > this.lastWash) {
        if (!this.focusedBowl) this.cleanBowl({ wave: true });
        if (this.waveDeliveries && !this.focusedBowl && !this.competitive && this.stageScheme === 'practice') {
          if (this.soccer || this.onWaveItems) this.washAshore(wash, seaSeconds-age);
          this.washWrist(seaSeconds-age);
        }
      }
      this.driftAshore(age);
      this.lastWash = Math.max(this.lastWash ?? wash, wash);
    }
    if (!BARE_STAGE && this.stageScheme === 'flying-heads' && this.tick - this.waveChangedAt <= WAVE_PLATFORM_TICKS) this.refreshWaveWalls?.();
    for (const b of this.walls) if (b.lift) { stepLifts(this.now()); break; } // 🛗 the annex's lift, where the clock has it
    if (this.phase === 'finished' && this.tick >= this.until) this.reset();
    if (this.phase === 'countdown' && this.tick >= this.until) this.phase = 'playing';
    const shots = [];
    for (const s of this.seats.filter(Boolean)) {
      // Wait for the first simulation frame from the new screen. A slow
      // renderer can spend the entire drop preparing its first picture.
      // No input budget accrues while waiting, and a silent client falls too.
      if (s.entryUntil) {
        if (s.player.skyEntry && s.player.alive && !s.queue.length && this.tick < s.entryUntil) continue;
        if (s.player.skyEntry) s.player.respawnTick = this.tick;
        delete s.entryUntil;
      }
      // ⏱️ A player moves by their own commands, one per tick of their own
      // time, as in Quake: a command that arrives late is still run, in the
      // order sent, so the server ends where the client predicted and a
      // jittery link never drags anyone back. The budget is real time: every
      // tick adds one command's worth, a tick with nothing to run keeps it
      // (up to INPUT_GRACE, the HORIZON), and a late burst spends it all at
      // once. Nobody gains time by it, and nothing waits in the queue after:
      // a backlog would be latency on every input for the rest of the visit.
      // Keep at most 200 ms of late movement on the competitive court.
      // Spread a burst over several ticks so collision and ball physics
      // see intermediate poses. A sustained backlog cannot buy extra time.
      const grace = this.competitive ? Math.ceil(HZ * .2) : INPUT_GRACE;
      s.budget = Math.min(grace + 1, (s.budget || 0) + 1);
      const take = Math.min(s.queue.length, Math.floor(s.budget), this.competitive ? 3 : INPUT_QUEUE);
      let commands = s.queue.splice(0, take);
      if (take) {
        s.budget -= take;
        s.quiet = 0;
      } else if ((s.ack || s.owed) && (s.quiet || 0) < grace) {
        s.quiet = (s.quiet || 0) + 1; // Late, not gone: hold still, keep the time.
      } else {
        // Nothing for a while (or never): the body runs on with no input,
        // and that tick is spent.
        s.budget = Math.max(0, s.budget - 1);
        commands = [null];
      }
      // A few left over (clocks differ a little): run them off slowly, a
      // twentieth faster than real time. INPUT_QUEUE bounds the backlog.
      // Only acknowledge an input after running it, including a clumped first packet.
      if (s.queue.length && !this.competitive) s.budget = Math.min(INPUT_GRACE + 1, s.budget + 0.05);
      let p = s.player;
      if (!p.alive && (this.phase === 'playing' || this.phase === 'waiting') &&
          this.tick >= p.respawnAt && !(s.lingerUntil > this.tick) &&
          !(this.tick-p.respawnAt < entryGrace*HZ && approachingEntry(p.midlife))) {
        s.lingerUntil = 0;
        // ✖️ The tower run of a body that was out on a wrong pad (times.mjs): on it still, or brought back from the shop.
        const run = this.times ? (p.times?.said?.kind === 'miss' ? p.times : p.timesRun) || null : null;
        if (run && run === p.times && p.gibbed && !p.midlife && !p.shopAsked) {
          // 🛍️ Watched, it goes on to the Gib Shop (the server moves the seat after this tick, as it does a body that
          // walked in: server.mjs crossShop); if the shop is full, it comes back here all the same.
          p.shopAsked = true;
          p.midlife = { ...falling(this.tick), phase: 'hall', y: 0, z: shopGate.z, vy: 0, grounded: true };
          p.respawnAt = this.tick + 2;
        } else if (!run && p.gibbed && this.roofBound && !p.roofAsked && !p.cloudFall && !s.combatRespawn) {
          // Up to the roof (the server moves the seat after this tick); if it
          // cannot, the body comes back here a second later all the same.
          p.roofAsked = true;
          p.respawnAt = this.tick + HZ;
          this.toRoof.push(p.seat);
        } else {
          s.combatRespawn = false;
          const fresh = this.fresh(p.seat, p.life + 1, run);
          // 🪂 A death that was watched is played where the body fell, and only then is the body dropped from the sky at its spawn (2026-12-06, @jeffrey: "it needs to play ur death THEN drop u to spawn"; before, the eye fell from heaven on to the death's own place first).
          // A partition spawn may be under a bridge. Enter on its own floor.
          const dropIn = !run && (p.fell || s.deathWatched) && !this.arena && !this.bowlBall?.active && !this.slab?.fieldKey;
          s.deathWatched = false;
          p = { ...(dropIn ? skyEntry(fresh, s.player.drowned) : fresh), score: p.score, respawnTick: this.tick };
          if (!dropIn && !run && !this.arena && !this.slab?.fieldKey) p.sitting = true;
          s.player = p; // Wrist checks during this tick need the new life.
          this.bowlBall?.assign(s);
          s.last = {};
        }
      }
      // Breath follows the room clock. A slow screen may send several strokes
      // at once, or none. Once sinking, only acknowledge the latest input.
      if (s.skimCooldown && (!course || this.tick >= s.skimCooldown.until)) delete s.skimCooldown;
      if (!course || !p.alive || !p.boat) delete s.skimId;
      const breath = this.slab?.ship && p.alive ? p.seaTicks || 0 : 0;
      if (p.midlife || breath >= SWIM_TICKS) commands = [commands.at(-1) || null];
      p.cooldown = Math.max(0, p.cooldown - 1);
      let fire = false;
      // The football runs once per world tick. Keep the actual foot positions
      // when the movement budget replays several commands before it can look.
      s.ballSteps = commands.length > 1 ? [] : null;
      for (let c of commands) {
        const beforeStep = p;
        if (c?.rcDrive) {
          if (p.rcDrive && c.remote===p.remote && c.bowlTurn===this.bowlTurn) this.rc?.apply(s,c,this.tick);
          // A delayed jump or boost belongs to the car, even after the
          // controller has been put down or another game has started.
          c={seq:c.seq,yaw:p.yaw,pitch:p.pitch,fwd:0,right:0,buttons:0};
        }
        if (c && this.competitive && !this.focusedBowl && c.bowlTurn !== this.bowlTurn) {
          const {seq, yaw, pitch, fwd, right} = c;
          c = {seq, yaw, pitch, fwd, right, buttons:0};
        }
        if (c) {
          s.ack = c.seq;
          s.last = c;
          if (c.focusZoom) s.zoomTick = this.tick;
          if (c.aimRaise && this.held(p.seat)?.kind === 'shoot') p.aimRaise = c.aimRaise;
          else if (p.aimRaise) delete p.aimRaise;
          if (c.raxRadio !== undefined) p.raxRadio = this.hasWrist(p.seat) ? c.raxRadio : 0;
          if (c.loud !== undefined && p.phones) p.loud = c.loud; // 🎧 (how loud the wearer's radio is in their ears: phones.mjs)
        }
        let input = c || { yaw: s.last.yaw, pitch: s.last.pitch, freeWalk: s.last.freeWalk, buttons: 0, noInput: true };
        if (input.freeWalk && (this.held(p.seat) || p.bike || p.balloon)) input = { ...input, freeWalk: false };
        // 🛵 On foot, get on a free ride. Riding, leave it to move on its own.
        let takeSkim;
        const dueling = this.duel.holders.includes(p.seat);
        if ((dueling || p.remote!=null || p.highBar) && input.bike) input = {...input,bike:false};
        if (!s.trial && course && p.swimming && !p.skylight && !p.boat && p.alive && !dueling && p.remote==null) {
          const nearby = it => (input.bike || s.skimCooldown?.id !== it.id) &&
            Math.abs(p.y-it.y)<.9 && Math.hypot(p.x-it.x,p.z-it.z)<.85;
          takeSkim = this.looseSkims.find(nearby) || (this.skim && nearby(this.skim) ? this.skim : null);
          if (takeSkim) input = { ...input, bike:true };
        }
        let board = null;
        if (input.bike && !p.bike && !(this.slab?.ship && (p.swimming || p.boat)) && !this.walls.some((b) => b.water)) {
          board = mountTarget(this.bikes, p, null, this.tick);
          if (!board) input = { ...input, bike: false };
        }
        else if (input.bike && p.bike) {
          const b = this.bikes.find(k => k.rider === p.seat);
          if (b) this.releaseBike(b, p);
        }
        s.moves = (s.moves || 0) + 1; // ⏱️ the body's own time: one for each step it has lived (snapshot `moves`)
        // Waiting is a movement warmup; the match countdown locks both spawns.
        if (this.phase === 'playing' || this.phase === 'waiting') {
          const stood = board ? [p.x, p.y, p.z] : null;
          const stepAside = input.bike && p.bike && !jumpsOffBoard(p, input);
          if (!this.balloons?.control(s, p, input, !!c)) {
            if (this.slab?.ship) p.wrist = this.hasWrist(p.seat);
            const before = p;
            // Each stroke in a batch starts with the same remaining breath.
            const start = p.alive && p.seaTicks && p.seaTicks !== breath ? { ...p, seaTicks:breath } : p;
            const walls = course && this.stageScheme==='practice' && !this.bowlScheme && !this.competitive && this.focusedBowl !== ICE_BOWL
              ? highBarWalls(this.walls,!s.grab && !this.held(p.seat)) : this.walls;
            // ✖️ (In the tower a starved step steers as the last command did: the flight goes on the way it was going.)
            p = this.times && start.alive && start.times ? fly(start, input.noInput ? s.last : input)
              : move(start, input, this.objects, this.tick / HZ, walls, !!this.arena, this.open, this.half, board, this.trampoline, course, this.snowFight ? null : this.trampBowl);
            // ✖️ A body that comes to the start tramp is in the tower from there.
            if (this.times && p.alive && !p.times && !p.midlife && !p.skyEntry && !p.bike && !p.monowheel && !p.balloon && onStart(p)) p = enter(p, this.timesSeed());
            if (this.times && p.alive && p.times?.said?.kind === 'miss' && p.times.calls !== start.times?.calls) { s.player = p; this.wrongPad(s); }
            // (Ended some other way, it is no longer in the tower.)
            if (!p.alive && p.times && p.times.said?.kind !== 'miss') { p = { ...p }; delete p.times; }
            if (this.obby && before.obbyRide?.[0]!==p.obbyRide?.[0])
              this.obby.contact(s,p,this.tick,before);
            const spike = this.obby && spikeHit(before,p,this.obby,this.tick,s);
            if (spike) {
              s.player = p;
              this.emit('hit',{seat:p.seat,attacker:-1,item:'spike',dmg:p.health,at:spike});
              this.damage(p.seat,p.health,-1,true);
              if (!p.alive) {
                this.obby.steps.delete(s);
                p.gibbed = true;
                s.combatRespawn = true; // Respawn here, even on a host with a roof transfer.
                this.emit('gib',{seat:p.seat,attacker:-1,kind:'blast',item:'spike',zone:'legs',
                  at:{x:p.x,y:p.y-eyeHeightOf(p)+.9,z:p.z},hit:spike,dir:{x:0,y:1,z:0}});
                delete p.landingHit;
                p.vx = p.vy = p.vz = 0;
                s.last = {};
              }
            }
            if (course && !before.boat && p.boat) {
              this.onAction?.('ride', {seat:p.seat, detail:'skimboard'});
              // B can launch a fresh board. Only a nearby pickup consumes a loose one.
              s.skimId = takeSkim?.id ?? `skimboard-ride-${++this.nextSkim}`;
              if (takeSkim) {
                if (takeSkim === this.skim) this.skim = null;
                else this.looseSkims.splice(this.looseSkims.indexOf(takeSkim),1);
              }
            } else if (course && before.boat && !p.boat) {
              if (p.alive && (p.leapt || p.swimming)) {
                const id = s.skimId ?? `skimboard-ride-${++this.nextSkim}`;
                const y = p.y - (p.swimming ? .48 : CFG.eyeHeight + .085);
                const offshore = y < 0 || Math.hypot(p.x,p.z) > this.half;
                // Keep the pickup delay on this connection, never on a reusable seat number.
                s.skimCooldown = {id, until:this.tick + HZ};
                if (this.looseSkims.length >= 2*MAX_PLAYERS) this.looseSkims.shift();
                this.looseSkims.push({id, kind:'skimboard', holder:-1, spin:0,
                  x:p.x, y, z:p.z, vx:p.vx, vz:p.vz, offshore,
                  expires:this.tick + 30*HZ});
              }
              delete s.skimId;
            }
            if (!this.focusedBowl && (this.stageScheme === 'practice' || this.stageScheme === TRAINING) && this.bowlPaint && p.alive && p.onGround && !before.onGround &&
                !before.skyEntry && !p.bike && !p.balloon && before.vy < 0 &&
                Math.abs(p.y - eyeHeightOf(p) - CLEAN_PAD.height) < .025 &&
                Math.abs(p.x - CLEAN_PAD.x) <= (CLEAN_PAD.width - .12) / 2 &&
                Math.abs(p.z - CLEAN_PAD.z) <= (CLEAN_PAD.depth - .12) / 2) {
              this.cleanBowl();
            }
            if (p.landingHit) this.landBody(s, p, before);
          }
          // Only leave marks when the shoes actually touch the marble. A
          // stair, board, mat or a trip through the air breaks the contact.
          const roofHeight = this.bowlPaint ? bowlHeight(p.x,p.z,this.half) : 0;
          const onMarble = p.alive && p.onGround && !p.balloon && !p.trampoline &&
            Math.abs(p.y-eyeHeightOf(p)-roofHeight)<.07;
          const onBoard = this.platformPaint && this.waves && p.alive && p.onGround && !p.balloon && !p.trampoline
            ? paintPlatformAt(this.walls,p.x,p.z,p.y-eyeHeightOf(p)) : null;
          const surfacePaint = this.focusedBowl ? null : onBoard ? this.platformPaint : onMarble ? this.bowlPaint : null;
          const wheel = p.monowheel, speed = Math.abs(wheel?.speed || 0);
          const wheelSkid = speed > 4 && (Math.abs(wheel.lean)>.58 || wheel.braking);
          const track = surfacePaint && (wheel?.type === 'skateboard' ? wheel.type
            : wheelSkid ? wheel.type : p.footTrick==='slide' ? 'shoe' : null);
          if (track === 'skateboard' && !wheel.pipe?.air) {
            const slope = wheel.slope || 0, tip = skateTip(wheel);
            const across = onBoard ? 0 : wheelGrade(p.x, p.z, p.yaw + 90, this.half);
            const along = Math.tan(slope), bank = surfaceBank(along, across);
            const heading = bikeYaw(p) * Math.PI/180;
            const points = skateWheelSpots([{}, {}, {}, {}], p.x, p.y-eyeHeightOf(p), p.z,
              heading, slope, wheel, bank, tip);
            // The contact patch is one wheel radius below the hub along the surface normal.
            const radius = SKATE.wheel / Math.hypot(1, along, across);
            const dx = radius * (Math.sin(heading)*along + Math.cos(heading)*across);
            const dz = radius * (Math.cos(heading)*along - Math.sin(heading)*across);
            const prev = s.skid;
            const sameSurface = prev?.track === track && prev.platform === onBoard?.wavePlatform;
            const project = pt => onBoard ? platformPaintPoint(onBoard,pt.x,pt.z) : pt;
            for (let i = 0; i < points.length; i++) {
              // A tail drag or kickturn lifts one truck clear of the ground.
              const pt = points[i];
              pt.x += dx; pt.z += dz;
              const offPlatform = onBoard && (pt.x < onBoard.xMin || pt.x > onBoard.xMax || pt.z < onBoard.zMin || pt.z > onBoard.zMax);
              if (offPlatform || (i < 2 ? -tip : tip) > .04) { points[i] = null; continue; }
              const from = sameSurface && prev.points?.[i], to = points[i];
              if (!from) continue;
              const distance = Math.hypot(to.x-from.x, to.z-from.z);
              if (distance < .003 || distance > .9) continue;
              const opacity = wheelSkid ? 104 : wheel.tailLoad ? 48 : 22;
              surfacePaint.line(project(from),project(to),.030,0x211f23,opacity,p.seat+8,'multiply');
            }
            s.skid = { track, platform:onBoard?.wavePlatform, points }; s.trod = null;
          } else if (track && track !== 'skateboard') {
            if (s.skid?.track === track && s.skid.platform === onBoard?.wavePlatform) {
              const dx=p.x-s.skid.x, dz=p.z-s.skid.z, distance=Math.hypot(dx,dz);
              if (distance>.008 && distance<.9) {
                const offsets=track==='monowheel' ? [0] : [-.12,.12];
                for (const offset of offsets) {
                  const x=offset*dz/distance, z=-offset*dx/distance;
                  const from={x:s.skid.x+x,z:s.skid.z+z}, to={x:p.x+x,z:p.z+z};
                  surfacePaint.line(onBoard?platformPaintPoint(onBoard,from.x,from.z):from,onBoard?platformPaintPoint(onBoard,to.x,to.z):to,
                    track==='monowheel' ? .069 : offset>0 ? .046 : .035,
                    track==='shoe' ? 0x29272d : 0x211f23, track==='shoe' ? 92 : 118,p.seat+8,'multiply');
                }
              }
            }
            s.skid={x:p.x,z:p.z,track,platform:onBoard?.wavePlatform}; s.trod=null;
          } else if ((!onMarble && !onBoard) || p.bike) {
            s.trod=null; s.skid=null;
          } else {
            s.skid=null;
            if (!s.trod || s.trod.platform !== onBoard?.wavePlatform || Math.hypot(p.x-s.trod.x,p.z-s.trod.z)>2) s.trod={x:p.x,z:p.z,platform:onBoard?.wavePlatform};
            else if (Math.hypot(p.x-s.trod.x,p.z-s.trod.z)>.9) {
              const yaw=Math.atan2(p.x-s.trod.x,p.z-s.trod.z), side=s.trod.side===1?-1:1;
              s.trod={x:p.x,z:p.z,side,platform:onBoard?.wavePlatform};
              this.mark(p.x+side*Math.cos(yaw)*.095,p.z-side*Math.sin(yaw)*.095,4,yaw*180/Math.PI,p.seat,side,onBoard);
            }
          }
          if (board && p.bike) {
            this.onAction?.('ride', {seat:p.seat, detail:isRollerSkates(board) ? 'skates' : boardType(board)});
            delete board.coast;
            board.rider = p.seat;
            board.lidAt = this.tick;
            board.from = stood; // where the hop starts (bike.mjs hopAt)
          }
          // 🤸 Getting out is a hop too: up and out over the left side.
          if (stepAside && !p.bike) { const out = direction((input.yaw ?? p.yaw) + 90); p = { ...p, vy: Math.max(p.vy || 0, 5.5), vx: (p.vx || 0) + out.x * 3.2, vz: (p.vz || 0) + out.z * 3.2, onGround: false }; }
          // 🧱 Fallen off a platform: stood back where bodies arrive, the score kept.
          // 🏙️ Fallen off the roof, all the way to the street: the body comes apart there, is seen a moment, and stands on the roof again (☠️ a death, counted as a fall).
          const cloudFall = !this.slab?.ship && !!this.stageScheme && p.y < STAGE_CLOUD_BOTTOM;
          if (p.alive && this.slab?.ship && sinkPhase(p) >= 1) {
            // Count the fall without a street impact, replay or roof transfer.
            p = { ...p, fell:true, drowned:true, health:0, alive:false, vx:0, vy:0, vz:0,
              respawnAt:this.tick + Math.round(sinkSeconds * HZ) };
            this.deaths.push({ seat:p.seat, attacker:-1, fell:true });
            this.onAction?.('frag', {seat:p.seat, drowned:true});
            s.deaths = (s.deaths || 0) + 1;
            s.last = {};
          } else if (p.alive && (p.y < FALL_Y || cloudFall)) {
            const impactSpeed = Math.max(0, -p.vy); // Speed into the street before the body stops.
            p = { ...p, fell: true, y: cloudFall ? p.y : FALL_Y, ...(cloudFall ? {cloudFall:true} : {}), health: 0, alive: false, gibbed: true, vx: 0, vy: 0, vz: 0, respawnAt: this.tick + Math.round(HZ * (cloudFall ? 1.25 : 2.5)) };
            p.midlife = falling(this.tick);
            this.deaths.push({ seat: p.seat, attacker: -1, fell: true });
            s.deaths = (s.deaths || 0) + 1;
            this.emit('frag', { seat: p.seat, attacker: -1, ...(cloudFall ? {cloudFall:true, at:{x:p.x,y:p.y,z:p.z}} : {}) });
            if (!cloudFall) this.emit('gib', { seat: p.seat, attacker: -1, kind: 'blast', zone: 'legs', fell: 1, impactSpeed, at: { x: p.x, y: p.y - 0.8, z: p.z }, hit: { x: p.x, y: p.y - 1.6, z: p.z }, dir: { x: 0, y: -1, z: 0 } }); // (`fell`: on the street, from the roof: the page makes it a big one and marks the street)
            s.last = {};
          }
        } else if (c) {
          p.yaw = c.yaw;
          p.pitch = c.pitch;
        }
        s.player = p;
        // Checked after every command, so a late burst cannot fall through a head.
        this.jungle?.collect(this, s);
        if (this.phase === 'playing' || this.phase === 'waiting') this.bop(s, input, beforeStep);
        if (c && c.nadePull) {
          const held = this.held(p.seat);
          if (p.alive && tableNade(held) && s.drawNade?.id !== held.id) s.drawNade = {id:held.id, tick:this.tick};
        } else if (c && !c.use) s.drawNade = null;
        if (c) this.snowFight?.hand(this, s, !!c.snow);
        if (c && (c.use || c.drop || c.punch || c.kick)) this.useItem(s, c);
        if (c) {
          const point = c.chalk && (this.stageScheme ? this.bowlChalk(p,c.chalk) :
            this.held(p.seat)?.kind !== 'shoot' && c.chalk);
          const stick = this.stageScheme && this.held(p.seat);
          if (stick?.kind === 'chalk') {
            if (point) { stick.chalkTip = point; stick.tipAt = this.tick; }
            else delete stick.chalkTip;
          }
          if (stick?.kind === 'spraypaint') this.spray(stick,p,point,c.seq,!!(c.use && c.repeatUse && !c.drop));
          else if (point) this.addChalk(p.seat, point, stick?.kind === 'chalk' ? stick : null);
          this.chalking[p.seat] = !!point && stick?.kind !== 'spraypaint';
        }
        if (s.ballSteps && p.alive)
          s.ballSteps.push({ x: p.x, y: p.y, z: p.z, vx: p.vx, vz: p.vz, life: p.life });
        fire ||= !!c?.fire && !dueling;
      }
      if (breath && !commands.length) p = { ...p, seaTicks:breath + 1 };
      // Crossing the ring on the last available tick still beats the deadline.
      if (!p.alive && p.midlife && p.midlife.phase !== 'sink' && p.midlife.phase !== 'fall') {
        if (p.midlife.kind === 'air') s.deathWatched = true;
        p = { ...p, respawnAt:this.tick + (p.midlife.phase === 'return' ? 1 : 2) };
      }
      s.player = p;
      // The crest moves on the room clock even while input is stalled.
      if (front && !this.focusedBowl && p.alive && p.onGround && !p.swimming && !p.boat && oilContact(front, p.x, p.z))
        this.damage(p.seat, p.health, -1);
      if (s.autoFire?.pending.length) this.stepAutoFire(s);
      if (
        fire &&
        p.alive &&
        !p.cooldown &&
        (this.phase === 'playing' || this.phase === 'waiting')
      )
        shots.push(s);
    }
    if (course && this.rc) {
      if (this.bowlScheme || this.competitive) this.#clearRace();
      else this.rc.step(this.seats,this.tick,course,this.onLap);
    }
    // 🐻 Raxbear is on the walkway for as long as the walkway is there (raxbear.mjs). She is kept while it is away, and is found where she was.
    if (this.catHere && !(this.tick < this.catBack)) {
      const back = !this.cat && this.catBack;
      (this.cat ??= new Raxbear(this.random)).step(this.seats,course,!!this.snowFight,this.focusedBowl === ICE_BOWL);
      if (back) { this.catBack = 0; this.cat.landed(this.random); this.emit('catback', { at: catAt(this.cat) }); }
      const said = this.cat.voice();
      if (said) this.emit('cat', { say: said, at: catAt(this.cat) });
    }
    this.duel.step(this);
    this.obby?.step(this);
    if (this.obby?.summitAt === this.tick) {
      const seat=this.obby.winner.player.seat;
      if (this.obby.song==='fire' && !this.competitive) this.lightTorch(seat);
      this.onAction?.('summit', {seat});
    }
    for (const d of this.drones) stepDrone(d, this.tick);
    if (this.waves) this.aimHeads();
    const running = this.phase === 'playing' || this.phase === 'waiting';
    const officePlayers = this.slab?.towerOffice && running ? this.updateOffice() : [];
    for (const s of shots) this.shoot(s);
    if (this.phase === 'playing' || this.phase === 'waiting') {
      for (const s of this.seats) if (s && (s.player.punchL != null || s.player.punchR != null || s.player.kickTick != null)) this.stepMelee(s);
      this.stepNoodles();
      if (this.trampoline || this.trampBowl) {
        const riders = this.seats.map(s => s?.player);
        this.trampoline?.step(riders, DT);
        this.trampBowl?.step(riders, DT);
      }
      this.balloons?.step(this.tick, this.seats, this.weather, (type, fields) => this.emit(type, fields), this.now() / 1000);
      this.stepRockets(front);
      this.stepItems();
      if (this.ribbons) holdRibbons(this.seats, this.ribbons, DT);
      this.snowFight?.step(this);
      this.fireworks.step(this);
      if (this.waves) this.aimHeads();
      this.stepPracticeDrone();
      if (this.flower) this.stepFlower(front ? bowlLevel(front.age) : 0);
      this.stepBullets();
      this.stepBikes(seaSeconds);
      // Balloons, vehicles and restored poses can move a body outside move().
      if (this.bowlBall?.active) for (const s of this.seats) if (s) {
        if (s.player.raxball !== this.bowlBall.playing(s)) this.bowlBall.assign(s);
        else domeContact(s.player);
      }
      if (seaSeconds != null && !this.focusedBowl && this.stageScheme === 'practice')
        this.drainDrops(front);
      if (this.waves) this.stepHeads();
      this.jungle?.step(this);
      this.survival?.step(this);
      if (officePlayers.length) {
        this.officePatrol.step(officePlayers, this.tick, this.officeCover, (soldier, p, dir) => {
          this.emit('soldierStrike', {soldier:soldier.id, seat:p.seat, at:{x:soldier.x,y:soldier.y,z:soldier.z}});
          this.hit(p, -1, 18, dir, 1.4, 'office-patrol');
        });
        if (officePlayers.some(p => !p.alive)) this.updateOffice();
      }
    }
  }

  // 👹 Before the rounds fly: the heads stand among what a round can meet (as the horde's walkers do).
  bindHead(h) {
    if (h.boss) {
      if (!Object.hasOwn(h,'collider')) Object.defineProperty(h,'collider',{writable:true});
      const old=h.collider;
      if (!old || old.tick!==this.tick || old.stage!==h.stage || old.x!==h.x || old.y!==h.y || old.z!==h.z || old.yaw!==h.yaw) {
        const hull=bossCollider(h,this.tick/HZ,h.born==null?1:(this.tick-h.born)/HZ);
        h.collider=hull && Object.assign(hull,{tick:this.tick,stage:h.stage,x:h.x,y:h.y,z:h.z,yaw:h.yaw});
      }
    }
    h.box=h.collider?.box || cube(h,h.r || HEAD.r);
  }
  aimHeads() {
    for (const h of this.heads) this.bindHead(h);
    this.zombies = [...this.zombies.filter((z) => !z.head), ...this.heads.filter((h) => !h.shot)];
  }
  // …and after: the ones a round met are gone; the rest fly on, each at the nearest living body.
  skyArrival() {
    if (this.mission?.ahead) { // 🎯 (a mission's come from up the trail, out of the trees, and not from all round)
      const lead = Math.max(...this.seats.filter(Boolean).map((s) => s.player).filter((p) => p.alive).map((p) => p.z), -this.half);
      const x = (this.random() - 0.5) * 2 * this.mission.wide, z = Math.min(this.half - 3, lead + this.mission.ahead + this.random() * 6);
      return { id: `head-${++this.headId}`, head: true, born: this.tick, x, y: 5 + this.random() * 4, z, vx: 0, vy: -1.5, vz: 0, yaw: 180 };
    }
    const angle = this.random() * 2 * Math.PI, radius = this.half + 6 + this.random() * 4;
    return { id: `head-${++this.headId}`, head: true, born: this.tick,
      x: Math.sin(angle) * radius, y: 9 + this.random() * 5, z: Math.cos(angle) * radius,
      vx: 0, vy: -1.5, vz: 0, yaw: angle * 180 / Math.PI + 180 };
  }

  trainerSpot(p, distance, offset=0) {
    const f = direction(p.yaw+offset,0);
    let x=p.x+f.x*distance, z=p.z+f.z*distance;
    const scale=Math.max(1,Math.hypot(x,z)/(this.slab.round-.8));
    x/=scale; z/=scale;
    return {x,z,y:Math.max((this.slab.round ? bowlHeight(x,z,this.slab.round) : 0)+1.2,p.y-.1)};
  }
  startTraining(seat, options, name, tossed=null, origin=null, pilotEye=null) {
    if (!this.canPlay(TRAINING) || !this.mayTrain?.(seat, pilotEye)) return false;
    const settings=trainingOptions(options), s=this.seats[seat];
    if (!settings || !s?.player.alive || !this.slab?.round ||
        !['practice',TRAINING].includes(this.stageScheme) || (this.training && this.training.seat!==seat)) return false;
    if (this.training) this.setStageScheme('practice');
    const p=s.player, spot=this.trainerSpot(p,2.3);
    this.training={...settings,seat,startedAt:this.tick,eye:pilotEye || origin?.eye || this.trainerEyeOf?.(seat),name:name || s.trainerName || 'Drone',kills:tossed ? 1 : 0,
      oneHit:!!tossed, original:tossed?.id, phase:'approach', since:this.tick,life:p.life};
    s.trainerName=this.training.name;
    s.sideDroneStowed=false;
    delete s.trainingResult;
    this.setStageScheme(TRAINING);
    this.onAction?.('start', {seat, detail:TRAINING});
    const from=origin || this.trainerSpot(p,4,55);
    this.trainingSpawn={x:from.x,y:from.y,z:from.z,lostFans:from.lostFans || 0};
    this.training.to=spot;
    this.stepPracticeDrone();
    return true;
  }
  endTraining(result) {
    const run=this.training;
    if (!run) return;
    const s=this.seats[run.seat];
    if (run.phase==='victory') { this.setStageScheme('practice'); return; }
    if (run.eye) this.droneFanLost?.(run.eye,0);
    if (s && result==='won') s.sideDroneStowed=!this.pilotingSideDrone?.(run.seat);
    if (s) s.trainingResult={startedAt:run.startedAt,endedAt:this.tick,eye:run.eye,name:run.name,weapon:run.weapon,goal:run.goal,kills:run.kills,result};
    if (result==='won' && s?.player.alive && this.practiceDrone) {
      this.practiceDrone.lostFans=0;
      run.phase='victory'; run.since=this.tick;
      this.trainingSpawn=null;
    } else this.setStageScheme('practice');
  }
  stepPracticeDrone() {
    if (!this.slab?.round) return;
    const run=this.training;
    if (this.stageScheme!==TRAINING || !run) return;
    const target=this.seats[run.seat]?.player;
    if (!target?.alive || !this.hasWrist(run.seat) || target.life!==run.life) { this.endTraining('failed'); return; }
    let d=this.practiceDrone;
    if (!d) {
      if (this.tick<this.nextPracticeDrone) return;
      const at=this.trainingSpawn || this.trainerSpot(target,4);
      d=this.practiceDrone={...at,id:'friendly-'+run.seat,yaw:target.yaw+180,vx:0,vy:0,vz:0,lostFans:at.lostFans || 0,hp:1,
        born:this.tick,dodgeAt:this.tick-HZ-1,side:1,r:.48};
      this.trainingSpawn=null;
      if (run.phase==='rebuild') run.phase='attack';
    }
    const gun=this.items.get(trainingLoan(run.weapon)), held=this.held(run.seat);
    if (run.phase==='attack') {
      const empty = held?.kind==='shoot' && trainingWeapon(held)===run.weapon && held.ammo===0;
      if (empty && run.emptyAt==null) run.emptyAt=this.tick;
      if (run.emptyAt!=null && this.tick-run.emptyAt>HZ && !this.bullets.some(b=>b.owner===run.seat) &&
          ![...this.items.values()].some(it=>it.spent && it.thrownBy===run.seat)) {
        delete run.emptyAt;
        run.phase='resupply';
        run.since=this.tick;
      }
    }
    if (run.phase!=='attack') {
      const age=(this.tick-run.since)/HZ;
      if (run.phase==='resupply') run.to=this.trainerSpot(target,2.3);
      if ((run.phase==='approach' || run.phase==='resupply') && age>=.65) {
        Object.assign(d,run.to);
        run.phase='giving';run.since=this.tick;
        this.trainingSupplyAt=this.tick+Math.ceil(HZ*.3);
      }
      if (run.phase==='giving' && gun && this.trainingSupplyAt!=null && this.tick>=this.trainingSupplyAt) {
        gun.issuing=true;
        Object.assign(gun,{holder:-1,x:d.x,y:d.y-.22,z:d.z,vx:0,vy:-1,vz:0,ammo:clipOf(gun),spent:false,
          spin:3,thrownBy:-1,awayUntil:0,rackAt:null,lyingSince:0});
        this.trainingSupplyAt=null;
        this.emit('trainingSupply',{at:{x:gun.x,y:gun.y,z:gun.z}});
      }
      if (run.phase==='giving' && gun?.issuing) {
        const hand=this.hand(target), t=clamp(((this.tick-run.since)/HZ-.3)/.42,0,1);
        gun.x=d.x+(hand.x-d.x)*t;
        gun.y=d.y-.22+(hand.y-d.y+.22)*t;
        gun.z=d.z+(hand.z-d.z)*t;
        if (t===1) {
          if (held && held!==gun) this.release(held,target,1.5,1);
          Object.assign(gun,{holder:run.seat,issuing:false,justGrabbed:true,spin:0,vx:0,vy:0,vz:0});
          delete run.emptyAt;
          this.emit('pickup',{seat:run.seat,item:gun.id});
        }
      }
      if (run.phase==='giving' && this.tick-run.since>=HZ) {run.phase='positioning';run.since=this.tick;run.to=this.trainerSpot(target,6,25);}
      const victory=run.phase==='victory', to=victory?this.trainerSpot(target,2.2):run.to;
      if (to) {
        d.x+=(to.x-d.x)*.11; d.z+=(to.z-d.z)*.11;
        const lift=victory ? .35*Math.sin(age*7) : run.phase==='positioning' ? .8 : 0;
        d.y+=(to.y+lift-d.y)*.13;
      }
      d.yaw=victory?target.yaw+180+Math.min(1,age/1.4)*360:Math.atan2(target.x-d.x,target.z-d.z)*180/Math.PI;
      d.box=cube(d,d.r);
      if (victory && age>2) this.setStageScheme('practice');
      else if (run.phase==='positioning' && this.tick-run.since>=HZ && this.tick>=run.startedAt+SCHEME_LEAD) {run.phase='attack';d.born=this.tick;}
      return;
    }
    const damage=d.lostFans ? damagedFlight(d.lostFans,this.tick/HZ) : null;
    const armed=!!held && held.kind==='shoot';
    const dx = armed ? target.x-d.x : 0, dz = armed ? target.z-d.z : 0;
    const distance = Math.hypot(dx,dz), nx = dx/(distance || 1), nz = dz/(distance || 1);
    if (armed) d.yaw = Math.atan2(nx,nz)*180/Math.PI;
    // One sideways burst per volley, followed by an opening. A shot across
    // the room should not send the target jumping.
    if (armed && this.tick-d.dodgeAt > HZ && this.bullets.some(b =>
      b.owner === target.seat && !b.dead && Math.hypot(b.x-d.x,b.y-d.y,b.z-d.z) < 5 &&
      (d.x-b.x)*b.vx + (d.y-b.y)*b.vy + (d.z-b.z)*b.vz > 0)) {
      d.side *= -1;
      d.dodgeAt = this.tick;
    }
    const dodge = Math.max(0, 1-(this.tick-d.dodgeAt)/(HZ*.35));
    const cycle = (this.tick-d.born) % (4*HZ);
    const charge = cycle > 3*HZ && armed;
    run.action = dodge > 0 ? 'Dodging' : charge ? 'Charging' : armed ? 'Tracking you' : 'Hovering';
    const seek = armed ? (charge ? 8 : clamp(distance-4,-3,3)) : 0;
    d.vx = seek*nx + 8*dodge*d.side*nz;
    d.vz = seek*nz - 8*dodge*d.side*nx;
    if (damage) {
      d.vx=d.vx*damage.control+damage.drift*nz; d.vz=d.vz*damage.control-damage.drift*nx;
      run.action='Limping';
    }
    d.x += d.vx*DT; d.z += d.vz*DT;
    const reach = Math.max(1,Math.hypot(d.x,d.z)/(this.slab.round-.8));
    d.x /= reach; d.z /= reach;
    const floor = this.slab.round ? bowlHeight(d.x,d.z,this.slab.round) : 0;
    const y = Math.max(floor+(damage?.control ?? .9), (target?.y ?? 1.7) - (damage?.sink || 0) + (charge ? -.35 : .45+.35*Math.sin(cycle/HZ*3)));
    d.vy = clamp((y-d.y)*5,-5,5); d.y += d.vy*DT;
    d.box = cube(d,d.r);
    if (charge && Math.hypot(d.x-target.x,d.y-target.y,d.z-target.z)<1 && this.tick >= (d.bumpAt || 0)) {
      this.hit(target,-1,8,{x:nx,y:.1,z:nz},1,'practice-drone');
      d.bumpAt = this.tick+4*HZ;
    }
  }

  hasHeldGun() {
    return [...this.items.values()].some(it => it.kind === 'shoot' && it.holder >= 0);
  }

  waveRespawnTicks() {
    // Each additional teammate gets two more seconds to survive alone.
    return HZ * (HEAD.down + 2 * Math.min(2, Math.max(0, this.count - 1)));
  }

  clearWaveState() {
    if (this.seats.some(Boolean)) this.clearOnNextRun = true;
    this.heads = []; this.headsOwed = 0; this.wave = 0;
    this.headQueue = []; this.bossOwed = null; this.headAt = 0; this.openingWaveAt = null;
  }

  resetWaves(result = 'lost') {
    const round = this.headsRound;
    if (this.stageScheme === 'flying-heads') this.setStageScheme('practice');
    else this.clearWaveState();
    if (round && this.count) this.headsResult = {...round, result, ended:this.tick};
  }

  stepHeads() {
    const shot = this.heads.filter((h) => !this.zombies.includes(h));
    if (shot.length) {
      this.heads = this.heads.filter((h) => this.zombies.includes(h));
      this.zombieKills = this.zombieKills.filter((id) => !shot.some((h) => h.id === id));
    }
    const bodies = this.seats.filter(Boolean).map((s) => s.player).filter((p) => p.alive && !this.inOffice(p));
    // Nobody to come for: the sky empties and the count starts over.
    if (!bodies.length) {
      if (this.mission) this.missionDone = null; // 🎯 (and an empty trail is there to be walked again)
      if (!this.seats.some(s => s?.player.cloudFall || s?.player.alive && this.inOffice(s.player))) this.resetWaves();
      return;
    }
    if (this.clearOnNextRun) this.clearDecals();
    if (this.headsRound && this.wave && !this.heads.length && !this.headsOwed) {
      this.resetWaves('won');
      return;
    }
    // One pickup starts the room's count. Dropping or passing the gun cannot restart it.
    if (!this.wave && this.openingWaveAt === null && this.hasHeldGun()) this.openingWaveAt = this.tick + SCHEME_LEAD;
    const ready = this.wave ? this.tick >= this.headAt : this.openingWaveAt !== null && this.tick >= this.openingWaveAt;
    // The boss materializes after the last ordinary head of its wave.
    if (this.bossOwed && !this.heads.length && !this.headsOwed && this.tick >= this.headAt) {
      const record = ENEMIES[this.bossOwed], st = record.stages[0];
      this.heads.push({ ...this.skyArrival(), boss: true, kind: record.id, stage: 0, hp: st.hp, max: st.hp, r: st.r, move: st.move, speed: st.speed });
      const { x, y, z } = this.heads.at(-1);
      this.emit('boss', { kind: record.id, wave: this.wave, at: { x, y, z } });
      this.bossOwed = null;
    }
    // 🎯 A mission's last wave, and the boss that closed it, are gone: it is done, and no more come.
    if (this.mission && this.missionDone === null && this.wave >= this.mission.waves && !this.heads.length && !this.headsOwed && !this.bossOwed) {
      this.missionDone = this.tick;
      this.emit('mission', { name: this.mission.name, waves: this.wave });
    }
    // 🎯 A mission's waves wait at gates along its trail: the next comes when a body has passed the next gate.
    const gate = this.mission?.gates?.[this.wave], reached = gate == null || bodies.some((p) => p.z >= gate);
    if (ready && reached && !this.heads.length && !this.headsOwed && !this.bossOwed && this.missionDone === null) {
      this.openingWaveAt = null;
      this.wave++;
      this.waveChangedAt = this.tick;
      this.refreshWaveWalls?.();
      this.headsOwed = HEAD.first + this.wave;
      this.headQueue = this.headsRound ? this.headsRound.lineup.slice() : this.mission ? missionWave(this.mission, this.wave, this.headsOwed, this.random) : waveOf(this.wave, this.headsOwed, this.random);
      this.headsOwed = this.headQueue.length || this.headsOwed;
      this.bossOwed = this.headsRound ? null : this.mission ? missionBoss(this.mission, this.wave) : bossFor(this.wave);
      this.headAt = this.tick;
      this.emit('wave', { wave: this.wave, heads: this.headsOwed, lineup: this.headQueue.slice(), gapTicks: Math.round(HZ * HEAD.gap), ...(this.bossOwed ? { boss: this.bossOwed } : {}) });
    }
    if (this.headsOwed && this.tick >= this.headAt) {
      // 🪜 What this one is (enemies.mjs): a record's size, pace, law and how many rounds end it. A plain red head carries none of it, and is told as it always was.
      const kind = this.headQueue?.shift() || 'head', rec = kind !== 'head' ? ENEMIES[kind] : null;
      const own = rec ? { kind: rec.id, tier: rec.tier, r: rec.r, pace: rec.pace || 1, move: rec.move, shots: rec.hp, max: rec.hp } : {};
      this.heads.push({ ...this.skyArrival(), ...own });
      this.headsOwed--;
      this.headAt = this.tick + Math.round(HZ * (this.headsOwed ? HEAD.gap : HEAD.rest));
    }
    const cruise = Math.min(HEAD.fastest, HEAD.speed + this.wave * 0.25);
    // 🧱 A head is solid to the place (2026-11-28, @jeffrey: "the red heads can fly through buildings… that makes no sense"): the room's own walls, floors and rails, and round a roof the city's buildings (world.mjs cityBoxes).
    if (this.headWalls !== this.walls || this.headHalf !== this.half) {
      this.headWalls = this.walls; this.headHalf = this.half;
      this.headSolids = [...this.walls.filter((b) => !b.water), ...(this.walls.some((b) => b.slab) ? cityBoxes(this.half) : [])];
    }
    const solids = this.headSolids;
    let R = HEAD.r; // (each head's own size as it is stepped: a boss is bigger)
    // Whether the way from a to b is clear for a head (a ray against every solid, grown by most of a head).
    const clear = (a, b) => {
      const d = { x: b.x - a.x, y: b.y - a.y, z: b.z - a.z }, g = R * 0.9;
      for (const s of solids) {
        let t0 = 0, t1 = 1, out = false;
        for (const k of ['x', 'y', 'z']) {
          const lo = s[k + 'Min'] - g, hi = s[k + 'Max'] + g;
          if (Math.abs(d[k]) < 1e-9) { if (a[k] <= lo || a[k] >= hi) { out = true; break; } continue; }
          let u = (lo - a[k]) / d[k], v = (hi - a[k]) / d[k];
          if (u > v) [u, v] = [v, u];
          t0 = Math.max(t0, u); t1 = Math.min(t1, v);
          if (t0 >= t1) { out = true; break; }
        }
        if (!out) return s;
      }
      return null;
    };
    // (A knock: one off what the head can take, not twice within a third of a second; the last one bursts it, as a round would.)
    const knock = (h, at, dir) => {
      if (h.boss || h.tier === 'elite' || this.tick < (h.sore || 0)) return; // (a boss comes back off a wall as a head does, and is none the worse)
      h.sore = this.tick + Math.round(HZ / 3);
      h.hp = (h.hp ?? HEAD.hp) - 1;
      this.emit('headbump', { at, hard: 1 });
      if (h.hp <= 0 && !h.burst) { h.burst = true; this.emit('headpop', { at: { x: h.x, y: h.y, z: h.z }, attacker: -1, dir, yaw: h.yaw || 0, off: { x: -dir.x, y: -dir.y, z: -dir.z } }); }
    };
    for (const h of this.heads) {
      // Heads close the distance faster outside the arena.
      R = h.r || HEAD.r;
      let speed = (h.boss ? h.speed : cruise * (h.pace || 1)) * (Math.max(Math.abs(h.x), Math.abs(h.z)) > this.half + 6 ? 3 : 1);
      if (h.bite) continue; // hold the position shown during the windup
      let to = null, near = Infinity;
      for (const p of bodies) { if (!p.alive) continue; const d = Math.hypot(p.x - h.x, p.y - h.y, p.z - h.z); if (d < near) { near = d; to = p; } }
      if (!to) break;
      const dx = to.x - h.x, dy = to.y - h.y, dz = to.z - h.z, d = near || 1;
      // 🧭 Where it makes for, by its law (enemies.mjs): the body itself (seek); a place over the body's head until it is over it, then down (drift); a ring round the body, and every six seconds in at it for a second and a half (orbit).
      let ax = dx, ay = dy, az = dz;
      if (h.move === 'drift' && Math.hypot(dx, dz) > 2.2) ay = dy + 3.4;
      else if (h.move === 'swoop') ay += kiteStroke(this.tick / HZ) * Math.min(5, Math.hypot(dx, dz) * 0.7);
      else if (h.move === 'pulse') speed *= 0.7 + bellStrike(this.tick / HZ);
      else if (h.move === 'weave') { const w = Math.sin(this.tick / HZ * 5 + (h.x + h.z)) * 0.9, n = Math.hypot(dx, dz) || 1; ax = dx + (-dz / n) * w * Math.min(4, d); az = dz + (dx / n) * w * Math.min(4, d); } // (across its own way and back, less as it closes)
      else if (h.move === 'orbit' && (this.tick % (HZ * 6)) > HZ * 1.5) { const a = (this.tick / HZ) * 0.9; ax = dx + Math.sin(a) * 8; az = dz + Math.cos(a) * 8; ay = dy + 3.5; }
      // (Going round something: it makes for the edge it chose until it is there, or for a few seconds.)
      if (h.round && (this.tick > h.round.until || Math.hypot(h.round.x - h.x, h.round.y - h.y, h.round.z - h.z) < 0.5)) h.round = h.round.then && this.tick <= h.round.until ? { ...h.round.then, until: h.round.until } : null;
      const gx = h.round ? h.round.x - h.x : ax, gy = h.round ? h.round.y - h.y : ay, gz = h.round ? h.round.z - h.z : az, gd = Math.hypot(gx, gy, gz) || 1;
      // (It leans into its turn: a head that is dodged swings wide and comes round again.)
      h.vx += ((gx / gd) * speed - h.vx) * 0.045; h.vy += ((gy / gd) * speed - h.vy) * 0.045; h.vz += ((gz / gd) * speed - h.vz) * 0.045;
      h.x += h.vx * DT; h.y += h.vy * DT; h.z += h.vz * DT;
      // What it has flown into puts it back out, along the shortest way, and takes the part of its speed that went in: it slides along a wall and over a roof.
      let block = null, facing = -0.5;
      for (const s of solids) {
        const cx = Math.max(s.xMin, Math.min(s.xMax, h.x)), cy = Math.max(s.yMin, Math.min(s.yMax, h.y)), cz = Math.max(s.zMin, Math.min(s.zMax, h.z));
        const ox = h.x - cx, oy = h.y - cy, oz = h.z - cz, o2 = ox * ox + oy * oy + oz * oz;
        if (o2 >= R * R) continue;
        let nx, ny, nz, pen;
        if (o2 > 1e-9) { const o = Math.sqrt(o2); nx = ox / o; ny = oy / o; nz = oz / o; pen = R - o; }
        else { // (its middle is inside: out through the nearest face)
          const [far, fx, fy, fz] = [[h.x - s.xMin, -1, 0, 0], [s.xMax - h.x, 1, 0, 0], [h.y - s.yMin, 0, -1, 0], [s.yMax - h.y, 0, 1, 0], [h.z - s.zMin, 0, 0, -1], [s.zMax - h.z, 0, 0, 1]].sort((p, q) => p[0] - q[0])[0];
          nx = fx; ny = fy; nz = fz; pen = far + R;
        }
        h.x += nx * pen; h.y += ny * pen; h.z += nz * pen;
        const into = h.vx * nx + h.vy * ny + h.vz * nz;
        // 💢 Met hard, it comes back off the thing and is the worse for it (HEAD.knock, HEAD.spring: a knock, and HEAD.hp of them end it); met softly it only loses the part of its speed that went in, and slides.
        if (into < -HEAD.knock) { h.vx -= (1 + HEAD.spring) * into * nx; h.vy -= (1 + HEAD.spring) * into * ny; h.vz -= (1 + HEAD.spring) * into * nz; knock(h, { x: h.x - nx * R, y: h.y - ny * R, z: h.z - nz * R }, { x: nx, y: ny, z: nz }); }
        else if (into < 0) { h.vx -= into * nx; h.vy -= into * ny; h.vz -= into * nz; }
        const against = (nx * gx + ny * gy + nz * gz) / gd;
        if (against < facing) { facing = against; block = { s, nx, ny, nz }; }
      }
      // Stopped by something that stands between it and where it is going: it goes round by the edge that makes the shortest way, one it can fly to, and for choice one the body can be seen from.
      if (block && !h.round) {
        const { s, nx, ny, nz } = block, axis = Math.abs(nx) >= Math.abs(ny) && Math.abs(nx) >= Math.abs(nz) ? 'x' : Math.abs(ny) >= Math.abs(nz) ? 'y' : 'z'; // (met at an edge or a corner: the face it leans on most)
        h.rounded = (h.rounded || []).filter((e) => e.until > this.tick);
        let best = null;
        if (axis) for (const k of ['x', 'y', 'z']) if (k !== axis) for (const side of [-1, 1]) {
          const wp = { x: h.x + nx * 0.25, y: h.y + ny * 0.25, z: h.z + nz * 0.25 };
          wp[k] = side < 0 ? s[k + 'Min'] - R - 0.4 : s[k + 'Max'] + R + 0.4;
          if (clear(h, wp)) continue;
          // (…and past the edge, on to the far side of the thing: over a roof's edge and down beside it, round a corner and along the next face.)
          let then = { ...wp }; then[axis] = block['n' + axis] > 0 ? s[axis + 'Min'] - R - 0.4 : s[axis + 'Max'] + R + 0.4;
          if (clear(wp, then)) then = null;
          const last = then || wp, beyond = clear(last, to);
          const cost = Math.hypot(wp.x - h.x, wp.y - h.y, wp.z - h.z) + Math.hypot(last.x - wp.x, last.y - wp.y, last.z - wp.z) + Math.hypot(to.x - last.x, to.y - last.y, to.z - last.z) + (beyond ? 6 : 0) + (beyond && h.rounded.some((e) => e.s === beyond) ? 60 : 0);
          if (!best || cost < best.cost) best = { ...wp, then, cost };
        }
        if (best) { h.round = { x: best.x, y: best.y, z: best.z, then: best.then, until: this.tick + Math.round(HZ * 6) }; h.rounded.push({ s, until: this.tick + HZ * 12 }); }
      }
      h.yaw = (Math.atan2(h.vx, h.vz) * 180) / Math.PI;
    }
    // 🎱 Heads do not pass through one another: two that meet are put apart and each takes the other's push along the line between them, so a pack jostles and spreads instead of flying as one.
    for (let a = 0; a < this.heads.length; a++)
      for (let b = a + 1; b < this.heads.length; b++) {
        const p = this.heads[a], q = this.heads[b];
        let dx = q.x - p.x, dy = q.y - p.y, dz = q.z - p.z, d = Math.hypot(dx, dy, dz);
        const need = (p.r || HEAD.r) + (q.r || HEAD.r);
        if (d >= need) continue;
        if (d < 1e-6) { dx = 1; dy = 0; dz = 0; d = 1; } // (one on top of the other: apart along x)
        const nx = dx / d, ny = dy / d, nz = dz / d, over = (need - d) / 2;
        p.x -= nx * over; p.y -= ny * over; p.z -= nz * over;
        q.x += nx * over; q.y += ny * over; q.z += nz * over;
        const closing = (p.vx - q.vx) * nx + (p.vy - q.vy) * ny + (p.vz - q.vz) * nz;
        if (closing > 0) {
          p.vx -= closing * nx; p.vy -= closing * ny; p.vz -= closing * nz;
          q.vx += closing * nx; q.vy += closing * ny; q.vz += closing * nz;
          if (closing > 0.6) this.emit('headbump', { at: { x: (p.x + q.x) / 2, y: (p.y + q.y) / 2, z: (p.z + q.z) / 2 } });
          if (closing > HEAD.knock) { const at = { x: (p.x + q.x) / 2, y: (p.y + q.y) / 2, z: (p.z + q.z) / 2 }; knock(p, at, { x: -nx, y: -ny, z: -nz }); knock(q, at, { x: nx, y: ny, z: nz }); }
        }
      }
    // Damage is decided after walls and other heads have displaced the enemy.
    // A dodged bite cannot transfer to a teammate without a fresh warning.
    let scenery;
    const skulls = bodies.map(p => ({p, head:bitePoint(p)}));
    for (const h of this.heads) {
      if (h.burst) continue;
      const reach = biteReach(h);
      let to = null, near = reach, point;
      for (const {p,head} of skulls) {
        if (!p.alive || (h.bite && (h.bite.seat !== p.seat || h.bite.life !== p.life))) continue;
        const d = Math.hypot(head.x - h.x, head.y - h.y, head.z - h.z);
        if (d <= near) { near = d; to = p; point = head; }
      }
      if (!to) { h.bite = null; continue; }
      const d = near || 1, dir = { x: (point.x - h.x) / d, y: (point.y - h.y) / d, z: (point.z - h.z) / d };
      scenery ||= [...solids, ...objectBoxes(this.objects, this.tick / HZ)];
      const blocked = scenery.some(box => {
        const t = rayBox(h, dir, box, near);
        return t < near && (!box.round || onSlab(box, h.x + dir.x * t, h.z + dir.z * t));
      });
      if (blocked) { h.bite = null; continue; }
      if (!h.bite) {
        const link = this.seats[to.seat]?.link;
        const ticks = Math.ceil(biteWindupMs(link?.rtt, link?.jitter) * HZ / 1000);
        h.bite = { seat: to.seat, life: to.life, until: this.tick + ticks };
        h.vx = h.vy = h.vz = 0;
        this.emit('bitewarn', { seat: to.seat, at: { x: h.x, y: h.y, z: h.z } });
        continue;
      }
      if (this.tick < h.bite.until) continue;
      h.bite = null;
      this.hit(to, -1, 100, dir, 6, null);
      if (!to.alive) {
        to.gibbed = true;
        this.stain(to.x, to.z, 1.4, dir,to.y);
        this.emit('gib', { seat: to.seat, attacker: -1, kind: 'head', zone: 'head', at: { x: to.x, y: to.y - 0.8, z: to.z }, hit: { x: h.x, y: h.y, z: h.z }, dir });
      }
      if (!h.boss) h.done = true;
    }
    if (!this.seats.some(s => s?.player.alive)) this.resetWaves();
    else if (this.heads.some(h => h.burst || h.done)) this.heads = this.heads.filter(h => !h.burst && !h.done);
  }

  shoot(s) {
    if (!this.officeFighting(s.player)) {
      if (this.stageScheme === 'tower-trampoline') return;
      if (this.gunSafeFor(s.player.seat)) return this.safetyClick(s);
    }
    const p = s.player, {origin, dir} = actionRay(p);
    p.cooldown = FIRE_COOLDOWN;
    this.rockets.push({
      ...along(origin, dir, 0.05),
      dir,
      owner: p.seat,
      born: this.tick,
      id: ++this.eventId,
    });
    this.emit('launch', { seat: p.seat });
  }

  // 🌐 A round in from the room beside: it flies on from where it crossed,
  // nobody's here (its shooter is in another room), dangerous at once.
  takeRound(r) {
    if (!['x', 'y', 'z', 'vx', 'vy', 'vz'].every((k) => Number.isFinite(r[k]))) return;
    // (Someone alone in a room can be shot from the next one: a round from outside starts the match.)
    if (this.phase === 'waiting' && this.count >= 1) this.phase = 'playing';
    this.bullets.push({ x: r.x, y: r.y, z: r.z, vx: r.vx, vy: r.vy, vz: r.vz, owner: -1, born: this.tick, safeUntil: 0,
      bounces: r.bounces || 0, id: ++this.eventId, by: typeof r.by === 'string' ? r.by.slice(0, 40) : null,
      from: r.from && typeof r.from.room === 'string' && Number.isInteger(r.from.seat) ? { room: r.from.room, seat: r.from.seat } : null });
    while (this.bullets.length > 24) this.bullets.shift();
  }

  // 🎯 A kill this seat made in another room with a round that flew over: it counts here.
  credit(seat) {
    const killer = this.seats[seat]?.player;
    if (!killer) return false;
    killer.score += 1;
    this.emit('frag', { seat: -1, attacker: seat, far: true });
    return true;
  }

  landBody(s, p, before) {
    const contact = p.landingHit;
    delete p.landingHit;
    const amount = landingDamage(contact);
    // 💥 A slam into the glass by the mat, on a board or off one, goes through it (glass.mjs GLASS_SMASH).
    const speed = Math.hypot(before.vx || 0, before.vz || 0), feet = p.y - eyeHeightOf(p);
    const way = speed > .1 ? { x: before.vx / speed, y: 0, z: before.vz / speed } : direction(p.yaw);
    const smashed = contact && !(contact.up > .5) && contact.mph >= GLASS_SMASH && glassAt({ x: p.x, y: Math.max(0, feet), z: p.z }, 1, .5) &&
      this.breakGlass(glassPoint({ x: p.x, y: feet + 1, z: p.z }), way, p.seat, 1);
    if (!p.alive || !amount) return;
    if (!p.flipBop) {
      if (before.footAward) p.footAward = before.footAward;
      else delete p.footAward;
    }
    const at = {x:p.x, y:p.y - eyeHeightOf(p), z:p.z};
    s.player = p; // Movement returned a new state. Damage must affect that state.
    this.emit('hit', {seat:p.seat, attacker:-1, item:'landing', dmg:amount, at});
    this.damage(p.seat, amount, -1, true);
    if (p.alive) return;
    // 🧊 From far up, on to the ice: the body bursts, as it did on the street under the roof.
    if (contact.ice && contact.mph >= ICE_FALL.gib) {
      p.gibbed = true;
      p.vx = p.vy = p.vz = 0;
      p.respawnAt = Math.max(p.respawnAt, this.tick + Math.round(HZ * 2.5));
      this.emit('gib', {seat:p.seat, attacker:-1, kind:'blast', zone:'legs', fell:1, ice:true, impactSpeed:contact.mph / 2.236936292,
        at:{x:at.x, y:at.y + .9, z:at.z}, hit:{x:at.x, y:at.y + .1, z:at.z}, dir:{x:0,y:-1,z:0}});
      return;
    }
    const heading = contact.heading ?? before.flipHeading ?? p.yaw * Math.PI / 180;
    p.landingDeath = {tick:this.tick, at, up:contact.up, heading, yaw:p.yaw,
      mph:Math.round(contact.mph), vx:before.vx, vz:before.vz};
    const support = [...this.walls, ...objectBoxes(this.objects, this.tick / HZ)].find(b =>
      !b.slab && !b.water && Math.abs(b.yMax-at.y)<.12 && p.x>=b.xMin && p.x<=b.xMax && p.z>=b.zMin && p.z<=b.zMax);
    if (support) p.landingDeath.support = [support.xMin,support.xMax,support.zMin,support.zMax,support.yMax];
    p.vx = p.vy = p.vz = 0;
    p.respawnAt = Math.max(p.respawnAt, this.tick + HZ * 4);
    // 🩸 Ended on the glass: blood thrown over the court on both sides of the rim, most of it the way the body was going.
    if (smashed) for (let k = 0; k < 16; k++) {
      const far = (k < 11 ? 1 : -1) * (.4 + this.random() * 4.2), across = (this.random() - .5) * (1.2 + Math.abs(far));
      this.stain(at.x + way.x * far - way.z * across, at.z + way.z * far + way.x * across, .5 + this.random() * 1.1, way, at.y);
    }
    this.emit('gib', {seat:p.seat, attacker:-1, kind:'landing', ...p.landingDeath, ...(smashed ? {mirror:true} : {})});
  }

  // 🙋 An emote on a body (emotes.mjs), sent with it to everyone: which one, and from which tick to which. Only a body that is up; a new one takes the place of the last.
  emote(seat, name, seconds) {
    const p = this.seats[seat]?.player;
    if (!p?.alive || !Object.hasOwn(EMOTES, name)) return false;
    const held = Math.max(0.5, Math.min(EMOTE_MOST, Number(seconds) || EMOTES[name].seconds));
    p.emote = { name, at: this.tick, until: this.tick + Math.round(held * HZ) };
    return true;
  }

  // 🪽 A body that is down stays down while its page shows the death from heaven (death-show.mjs), until it asks to stand (`on` false) or LINGER_MOST has gone by.
  linger(seat, on) {
    const s = this.seats[seat];
    if (!s?.player || (on && s.player.alive)) return;
    s.lingerUntil = on ? this.tick + LINGER_MOST : 0;
    if (on) s.deathWatched = true; // (🪂 its death is being played to it: it comes back down from the sky at its spawn, below)
  }

  damage(seat, amount, attacker, landing = false) {
    if (this.survival && attacker >= 0 && attacker !== seat) return;
    const p = this.seats[seat]?.player;
    // (Alone in a room, waiting, a body is hurt all the same: its own round come back off a wall ends it.)
    if (!p?.alive || (this.phase !== 'playing' && this.phase !== 'waiting')) return;
    p.health = Math.max(0, p.health - amount);
    if (p.health) return;
    p.alive = false;
    // A field death stays in the match for its respawn or final score.
    if (!this.slab?.fieldKey) p.midlife = falling(this.tick);
    const duel = this.duel.fighting(seat);
    this.duel.death(this,seat);
    this.seats[seat].combatRespawn = this.stageScheme === 'flying-heads' || !!this.slab?.fieldKey;
    p.respawnAt = this.tick + (this.waves ? this.waveRespawnTicks() : HZ); // (at the stage every death is seen again before the body stands: client.mjs replay)
    const killer = this.seats[attacker]?.player;
    if (killer && !duel) killer.score += attacker === seat ? -1 : 1;
    this.deaths.push({ seat, attacker, ...(landing ? {fell:true} : {}) });
    this.emit('frag', { seat, attacker, ...(landing ? {landing:true} : {}) });
    // 📋 The board on the clock tower: each seat's kills and deaths while it sits (snapshot players).
    if (this.seats[seat]) this.seats[seat].deaths = (this.seats[seat].deaths || 0) + 1;
    if (killer && attacker !== seat) this.seats[attacker].kills = (this.seats[attacker].kills || 0) + 1;
    if (!duel && !this.focusedBowl && this.phase === 'playing' && killer?.score >= FRAG_LIMIT) {
      this.phase = 'finished';
      this.winner = attacker;
      this.until = this.tick + 5 * HZ;
      this.rockets = [];
    }
  }

  // Zombies count hits in shells, players in health points. Keep creature
  // ids separate from seats and report only the damage actually applied.
  rocketCreature(z, shot, dir, direct) {
    const before=z.shots;
    this.hitCreature(z,shot,dir);
    if (z.infected && z.shots<before) return {zombie:z.id, dmg:before-Math.max(0,z.shots),
      ...(direct && {direct:true}), ...(z.shot && {ko:true})};
  }

  explode(r, direct, creatureHit) {
    const duel = isLauncher(r.weaponId);
    if (duel && !this.liveLauncher(r)) return;
    // Keep the impact, the flight and the confirmed damage together. A
    // knockout returns both guns before clients see this tick's snapshot.
    const rocket = (duel || r.coop) && {id:r.id, born:r.born, dir:r.dir,
      ...(r.coop && {coop:true}), hits:creatureHit ? [creatureHit] : []};
    this.emit('blast', { at: { x: r.x, y: r.y, z: r.z }, seat: r.owner,
      ...(r.item && {item:r.item}), ...(rocket && {rocket}) });
    // Resolve the rival first, even if their seat number is higher. A
    // knockout ends this blast before recoil can kill the winner too.
    const victims = duel ? [this.seats[rival(this.duel,r.owner)],this.seats[r.owner]] : this.seats;
    for (const s of victims) {
      const p = s?.player;
      if (!p?.alive || (this.survival && p.seat!==r.owner) || this.duel.fighting(p.seat)!==duel) continue;
      const dx = p.x - r.x,
        dy = p.y - 0.7 - r.y,
        dz = p.z - r.z;
      const distance = Math.hypot(dx, dy, dz);
      if (distance >= 4 && p.seat !== direct) continue;
      const dir =
        distance > 0.001
          ? { x: dx / distance, y: dy / distance, z: dz / distance }
          : { x: 0, y: 1, z: 0 };
      if (
        p.seat !== direct &&
        (duel || this.slab?.fieldKey ? this.firstSurface(r,dir,distance) :
          wallDistance(r, dir, distance, this.objects, this.tick / HZ, this.half)) < distance - 0.05
      )
        continue;
      const force = Math.max(0, 1 - distance / 4);
      if (p.wings > 0) this.tearWings(p, r.owner, r, distance < 2 ? 2 : 1); // 🦋
      const knock = r.rox ? ROCKET_KNOCK : 15;
      const airborne = !p.onGround && !p.swimming && Math.abs(p.vy) > 1;
      p.vx += dir.x * force * knock;
      p.vz += dir.z * force * knock;
      p.vy += Math.max(0.3, dir.y) * force * knock;
      p.onGround = false;
      // Only splash gets the self-damage discount. A direct rebound is lethal.
      const dmg = p.seat === direct ? 100 : Math.ceil(80 * force * (r.rox && p.seat === r.owner ? ROCKET_SELF : 1));
      const before = p.health;
      this.damage(p.seat, dmg, r.owner);
      // Give rocket victims time to see the shop and move through the ring.
      // Thrown explosives have no flight direction and keep their usual timer.
      if (!p.alive && !this.waves && (r.rox || r.dir)) {
        const shopTicks = Math.round(HZ * (r.rox ? 3 : 1.5));
        p.respawnAt = Math.max(p.respawnAt, this.tick + shopTicks);
      }
      if (rocket && before > p.health) rocket.hits.push({
        seat:p.seat, dmg:before-p.health, ...(p.seat===direct && {direct:true}),
        ...(airborne && {air:true}), ...(!p.alive && {ko:true}),
      });
      if (dmg > 0 && r.owner >= 0 && r.owner !== p.seat) this.emit('dealt', { attacker: r.owner, dmg }); // (🔔 a blast's hurt has no 'hit': this says it to the shooter's page, for its ding)
      // 🩸 Close to a blast, a body comes all apart (gore.mjs); further off, it is thrown.
      if (!p.alive && !p.gibbed) {
        p.gibbed = true;
        this.emit('gib', { seat: p.seat, attacker: r.owner, kind: distance < 2.2 || p.seat === direct ? 'blast' : 'shot', zone: 'torso',
          at: { x: p.x, y: p.y - 0.8, z: p.z }, hit: { x: r.x, y: r.y, z: r.z }, dir: { x: dir.x, y: dir.y, z: dir.z } });
      }
    }
    if (duel) return;
    // A rocket can clear a cluster. Test each sight line separately, from
    // the impact on this side of cover to the middle of the body.
    if (this.survival) for (const z of [...this.survival.foes]) {
      const x=z.x-r.x, y=z.y-.7-r.y, dz=z.z-r.z, d=Math.hypot(x,y,dz);
      if (d>=4) continue;
      const dir=d>.001 ? {x:x/d,y:y/d,z:dz/d} : {x:0,y:1,z:0};
      if (this.firstSurface(r,dir,d)<d-.05) continue;
      const hit=this.rocketCreature(z,{x:z.x,y:z.y-.7,z:z.z,owner:r.owner,power:d<2 ? 3 : 1},dir,false);
      if (rocket && hit) rocket.hits.push(hit);
    }
    for (const t of this.targets) {
      const c = this.targetCentre(t), distance = Math.hypot(c.x - r.x, c.y - r.y, c.z - r.z);
      if (distance < 4) this.strike(t, r.owner, Math.ceil(80 * Math.max(0.25, 1 - distance / 4)), { x: c.x, y: t.box.yMax, z: c.z });
    }
  }

  rocketMat(front) {
    const mat = this.trampoline;
    if (this.slab?.ship && mat?.geometry === BOWL_TRAMPOLINE) {
      const wash = front ?? voyage(this.now() / 1000, this.focusedBowl).wash;
      if (wash.pool || matOpening(wash.age) < 1 || skylightRadius(wash)) return null;
    }
    return mat;
  }

  stepRockets(front) {
    if (!this.rockets.length) return;
    if (this.trampBowl && !front) this.trampY = trampFloor(voyage(this.now()/1000,this.focusedBowl,true));
    const mat = this.rocketMat(front);
    const remaining = [];
    for (const r of this.rockets) {
      if (this.phase !== 'playing' && this.phase !== 'waiting') break;
      const duel = isLauncher(r.weaponId);
      if (duel && !this.liveLauncher(r)) continue;
      const bed = this.trampBowl && inTrampBowl(r.x,r.z) ? this.trampBowl : mat;
      if (this.stepRocket(r, duel, ROCKET_SPEED * DT, bed)) remaining.push(r);
    }
    this.rockets = this.phase === 'playing' || this.phase === 'waiting'
      ? remaining.filter(r=>!isLauncher(r.weaponId) || this.liveLauncher(r)) : [];
  }

  stepRocket(r, duel, travel, mat) {
      let distance = duel || this.slab?.fieldKey || this.trampBowl ? Math.min(travel,this.firstSurface(r,r.dir,travel)) : (this.officeSolids.length && r.y < 0 ?
        surfaceHit(r,r.dir,travel,this.objects,this.tick/HZ,this.half,this.open,this.slab,this.officeSolids)?.t ?? travel :
        wallDistance(r, r.dir, travel, this.objects, this.tick / HZ, this.half)),
        direct = -1;
      for (const s of this.seats.filter(Boolean)) {
        const p = s.player;
        if (!p.alive || (this.survival && p.seat!==r.owner) || (p.seat === r.owner && !r.bounces) || this.duel.fighting(p.seat)!==duel) continue;
        const d = bodyRay(r, r.dir, p, travel, this.tick);
        if (d < distance) {
          distance = d;
          direct = p.seat;
        }
      }
      let creature=null, balloon=null;
      if (!duel) for (const z of this.creatureTargets(r, r.owner)) {
        const hit=actorRay(r,r.dir,z,distance);
        if (hit<distance) { distance=hit; direct=-1; creature=z; }
      }
      if (!duel && this.balloons) for (const b of this.balloons.balls) {
        const hit = rayBalloon(r, r.dir, b, distance);
        if (hit < distance) { distance = hit; direct = -1; balloon = b; creature=null; }
      }
      if (r.rox && mat && r.dir.y < 0 && this.tick - r.born <= 3 * HZ) {
        const hit = mat.rocketContact(r, r.dir, distance, mat===this.trampBowl ? this.trampY : 0);
        if (hit !== null && (hit < distance || (direct === -1 && !creature && !balloon))) {
          Object.assign(r, along(r, r.dir, hit));
          mat.press(r.x, r.z, 120 * r.dir.y);
          r.dir = { ...r.dir, y: -r.dir.y };
          // The return can hit the shooter even in the rest of this tick.
          r.bounces = (r.bounces || 0) + 1;
          return hit >= travel || this.stepRocket(r, duel, travel - hit, null);
        }
      }
      const creatureHit=creature && this.rocketCreature(creature,{...along(r,r.dir,distance),owner:r.owner,power:5},r.dir,true);
      if (balloon) this.popBalloon(balloon, r.owner);
      // Keep explosions just outside the wall so cover occlusion works from the impact.
      const next = along(r, r.dir, Math.max(0, distance - (distance < travel ? 0.01 : 0)));
      Object.assign(r, next);
      if (distance < travel || this.tick - r.born > 3 * HZ) {
        this.explode(r, direct, creatureHit);
        return false;
      }
      return true;
  }

  // ✈️ What is in the air, or lies where it was thrown: put by when a room
  // empties or the server stops, taken up again when the room is next made.
  // Time stands still in between. Nobody's seat is remembered: a round
  // that flies again is nobody's.
  flight() {
    if (this.competitive || this.survival) return null;
    const loose = [...this.items.values()].filter((it) => !it.loot && it.holder < 0 && !(it.wearer >= 0) && !it.awayUntil &&
      (Math.abs(it.y - (it.shelf || 0)) > 0.01 || it.fuseAt || Math.hypot(it.x - it.home.x, it.z - it.home.z) > 0.01));
    const chalk = this.stageScheme && this.chalk.some(strokes => strokes.length) ? this.chalk : null;
    const chalkStock = [];
    for (const it of this.items.values()) {
      if (it.kind === 'chalk') {
        const wait = it.awayUntil === Infinity ? 0 : Math.max(0,it.awayUntil-this.tick);
        if (it.chalkLeft < 1 || wait) chalkStock.push({id:it.id, left:it.chalkLeft ?? 1, wait});
      }
    }
    const towerMat = this.stageScheme === 'tower-trampoline';
    const bowlMat = this.trampoline?.geometry === BOWL_TRAMPOLINE && this.trampoline.active; // 🤸 (the bowl's mat is kept only while it moves: at rest it is made again as it was)
    const bowlBall = this.bowlBall?.flight();
    // A duel projectile must never become an unowned public blast.
    const rockets = this.rockets.filter(r=>!isLauncher(r.weaponId));
    if (!bowlBall && !towerMat && !bowlMat && !this.trampBowl?.active && !rockets.length && !this.bullets.length && !loose.length && !chalk && !chalkStock.length) return null;
    return {
      ...(bowlBall && {bowlBall}),
      ...(towerMat ? {stageScheme:this.stageScheme,trampoline:this.trampoline.snapshot()} : {}),
      ...(bowlMat ? {trampoline:this.trampoline.snapshot()} : {}),
      ...(this.trampBowl?.active && {trampBowl:this.trampBowl.snapshot()}),
      ...(chalk ? { chalk } : {}),
      ...(chalkStock.length ? {chalkStock} : {}),
      rockets: rockets.map((r) => ({ x: r.x, y: r.y, z: r.z, dir: { ...r.dir }, age: this.tick - r.born })),
      bullets: this.bullets.map((b) => ({ x: b.x, y: b.y, z: b.z, vx: b.vx, vy: b.vy, vz: b.vz, bounces: b.bounces })),
      items: loose.map((it) => ({ id: it.id, x: it.x, y: it.y, z: it.z, vx: it.vx, vy: it.vy, vz: it.vz, spin: it.spin,
        ...(it.spent ? { spent: true } : {}), ...(it.kind === 'shoot' && it.ammo === 0 ? { ammo: 0 } : {}), ...(it.kind === 'wings' && it.hp < WINGS.hp ? { hp: it.hp } : {}), fuse: it.fuseAt ? Math.max(1, it.fuseAt - this.tick) : 0 })),
    };
  }
  resume(kept) {
    this.bowlBall?.resume(kept?.bowlBall);
    if (this.trampBowl && Array.isArray(kept?.trampBowl)) this.trampBowl = new Trampoline(kept.trampBowl, TRAMP_BED);
    if (this.stageScheme && kept?.stageScheme === 'tower-trampoline') {
      this.setStageScheme(kept.stageScheme);
      if (Array.isArray(kept.trampoline) && !BARE_STAGE) this.trampoline = new Trampoline(kept.trampoline,TOWER_TRAMPOLINE);
    } else if (Array.isArray(kept?.trampoline) && this.trampoline?.geometry === BOWL_TRAMPOLINE) this.trampoline = new Trampoline(kept.trampoline,BOWL_TRAMPOLINE);
    const real = (o, keys) => !!o && keys.every((k) => Number.isFinite(o[k]));
    // A legacy stick could change pigment. Keep its remaining length and loose
    // pose with the stick of that pigment, leaving the other six at full stock.
    const oldSupply = kept?.chalkSupply;
    const legacy = !Array.isArray(kept?.chalkStock) && oldSupply
      ? [...this.items.values()].find(it => it.kind === 'chalk' && it.chalkColor === oldSupply.color)
        ?? this.items.get('house-chalk-stage') : null;
    const stock = Array.isArray(kept?.chalkStock) ? kept.chalkStock : legacy ? [{...oldSupply,id:legacy.id}] : [];
    for (const entry of stock) {
      const stick = this.items.get(entry?.id);
      if (stick?.kind !== 'chalk' || !Number.isFinite(entry.left) || entry.left < 0 || entry.left > 1) continue;
      stick.chalkLeft = entry.left;
      if (!entry.left || entry.wait > 0) {
        stick.awayUntil = this.tick + Math.max(1, Math.min(3*HZ, Number(entry.wait) || 1));
        stick.y = -50;
      }
    }
    if (this.stageScheme && Array.isArray(kept?.chalk)) {
      for (const [seat, strokes] of kept.chalk.slice(0, MAX_PLAYERS).entries()) {
        if (!Array.isArray(strokes)) continue;
        const keptStrokes = [];
        let left = 800;
        for (let i=strokes.length-1; i>=0 && left; i--) {
          if (!Array.isArray(strokes[i])) continue;
          const points = strokes[i].slice(-left).filter(p => real(p,['x','y','z']) && Math.hypot(p.x,p.z) <= this.half);
          if (points.length) { keptStrokes.push(points); left -= points.length; }
        }
        this.chalk[seat] = keptStrokes.reverse();
      }
    }
    // Migrate the previous capped stroke ledger once, before the first raster checkpoint.
    if (this.bowlPaint && !this.bowlPaint.epoch && !this.bowlPaint.tiles.size && Array.isArray(kept?.chalk)) {
      for (const [seat,strokes] of this.chalk.entries()) for (const stroke of strokes) {
        for (let i=0;i<stroke.length;i++) if (!stroke[i].platform && Math.abs(stroke[i].y-bowlHeight(stroke[i].x,stroke[i].z,this.half))<.16) this.bowlPaint.chalk(stroke[i-1],stroke[i],stroke[i].color ?? seatColor(seat),seat,2,stroke[i].pressure,stroke[i-1]?.pressure);
      }
    }
    if (this.stageScheme === 'tower-trampoline') return;
    for (const r of kept?.rockets || [])
      if (real(r, ['x', 'y', 'z', 'age']) && real(r.dir, ['x', 'y', 'z']))
        this.rockets.push({ x: r.x, y: r.y, z: r.z, dir: { ...r.dir }, owner: -1, born: this.tick - r.age, id: ++this.eventId });
    for (const b of kept?.bullets || [])
      if (real(b, ['x', 'y', 'z', 'vx', 'vy', 'vz']))
        this.bullets.push({ x: b.x, y: b.y, z: b.z, vx: b.vx, vy: b.vy, vz: b.vz, owner: -1, born: this.tick, safeUntil: 0,
          bounces: b.bounces || 0, id: ++this.eventId });
    for (const k of kept?.items || []) {
      const it = this.items.get(legacy && k.id === 'house-chalk-stage' ? legacy.id : k.id);
      if (it && real(k, ['x', 'y', 'z', 'vx', 'vy', 'vz'])) {
        if (it.twin) for (const id of [].concat(it.twin)) {
          const other = this.items.get(id);
          if (other) Object.assign(other, { awayUntil: Infinity, rackAt: null, y: -50 });
        }
        Object.assign(it, { x: k.x, y: k.y, z: k.z, vx: k.vx, vy: k.vy, vz: k.vz, spin: k.spin || 0, holder: -1, thrownBy: -1,
          awayUntil: 0, rackAt: null, spent: k.spent === true, ...(k.spent || k.ammo === 0 ? { ammo: 0 } : {}), fuseAt: k.fuse ? this.tick + k.fuse : 0,
          ...(it.kind === 'wings' ? { wearer: -1, hp: Number.isInteger(k.hp) ? Math.max(0, Math.min(WINGS.hp, k.hp)) : WINGS.hp } : {}), ...(it.kind === 'phones' ? { wearer: -1 } : {}) });
      }
    }
  }

  popBalloon(b, attacker) {
    this.balloons.pop(b, this.seats, this.tick, (type, fields) => this.emit(type, fields), attacker);
  }

  snapshot() {
    const duel = this.duel.snapshot();
    const bowlScheme = this.stageScheme && this.syncBowl();
    // Keep the shared hatch's spares on the server. Send a gun only once it
    // is selected, including while the door is presenting it.
    const items = this.jungle ? [...this.items.values()].filter(it=>it.awayUntil!==Infinity) :
      this.headsRound ? [...this.items.values()].filter(it=>it.stageSlot==null || it.awayUntil!==Infinity) : this.items.values();
    return {
      type: 'snapshot',
      ...(this.focusedBowl && {bowlMode:this.times ? TIMES_BOWL : this.focusedBowl === true ? FOCUSED_BOWL : this.focusedBowl}),
      ...(this.snowFight && {snow:this.snowFight.snapshot(this.seats)}),
      ...(this.fireworksHere && {fireworks:this.fireworks.snapshot()}),
      ...(this.rc && {rc:this.rc.snapshot()}),
      ...(this.cat && this.catHere && {cat:this.cat.snapshot()}),
      ...(bowlScheme && {bowlScheme}),
      ...(this.headsRound ? {headsRound:this.headsRound} :
        !bowlScheme && this.headsResult && this.tick-this.headsResult.ended < HZ*3 ? {headsRound:this.headsResult} : {}),
      ...(this.bowlTurn && {bowlTurn: this.bowlTurn}),
      ...(duel && {duel}),
      tick: this.tick,
      epoch: this.now(), // (the room's clock: Date.now, save for a film's, which runs the sea on the room's own ticks: film/films/breaker.mjs)
      phase: this.phase,
      ...(this.nadeEffects.length ? { nadeEffects: this.nadeEffects.slice() } : {}),
      ...(this.stageScheme ? { stageScheme: this.stageScheme, ...(this.waves ? { waveChangedAt: this.waveChangedAt } : {}), ...(this.openingWaveAt !== null ? { schemeStartTick: this.openingWaveAt } : {}) } : {}),
      ...(this.officePatrol.phase ? {officePatrol:this.officePatrol.snapshot()} : {}),
      ...(this.obby ? {obby:this.obby.snapshot(this.seats)} : {}),
      ...(this.balloons ? { balloons: this.balloons.snapshot() } : {}),
      ...(this.trampoline ? { trampoline: this.trampoline.snapshot() } : {}),
      ...(this.trampBowl && !this.snowFight && {trampBowl:this.trampBowl.snapshot()}),
      ...(this.cuts.length ? { cuts: this.cuts } : {}), // ✂️ (cuts.mjs: each a box and the tick it is gone from)
      ...(this.adds.length ? { adds: this.adds } : {}), // 🧱 (and each box put in, with the tick it stands from)
      ...(this.flower && {flower:flowerFrame(this.flower,this.tick/HZ)}),
      ...(this.away && { away: this.away }), // 🎥 (living bodies in the room the cameras share with this one: trail-cam.mjs)
      ...(this.jungle && {jungle:this.jungle.snapshot(this.seats)}),
      ...(this.mission && { mission: { name: this.mission.name, waves: this.mission.waves, done: this.missionDone !== null } }),
      ...(this.survival && {survival:this.survival.snapshot()}),
      ...(this.glassBrokenAt != null ? { glassBroken: this.glassBrokenAt } : {}), // 🪞 (the glass by the mat, broken: the tick it broke at)
      decalEpoch: this.decalEpoch,
      decalStartId: this.decalStartId || 0,
      ...(this.offlineEyes.size && {offlineEyes:[...this.offlineEyes.keys()]}),
      gunSafe: this.gunSafe,
      ...(this.glassBox && this.glassBrokenAt == null ? { glassSafeOff: this.seats.flatMap((s, i) => this.aimsAtGlass(s?.player) ? [i] : []) } : {}), // 🪞 (the seats with the glass in their sights: their safety is off)
      ...(this.seats.some(s=>s?.sideDroneStowed) && {stowedDrones:this.seats.flatMap(s=>s?.sideDroneStowed?[s.player.seat]:[])}),
      ...(this.seats.some(s=>s?.trainingResult) && {trainingResults:this.seats.map(s=>s?.trainingResult || null)}),
      ...(this.training && {training:{...this.training,
        ...(this.trainingSpawn && this.training.phase==='rebuild' && {rebuild:{...this.trainingSpawn, progress:clamp(1-(this.nextPracticeDrone-this.tick)/(3*HZ),0,1)}})}}),
      ...(this.practiceDrone && {practiceDrone:[this.practiceDrone.id,this.practiceDrone.x,this.practiceDrone.y,this.practiceDrone.z,
        this.practiceDrone.yaw,'practice-drone',0,1,null,this.practiceDrone.hp,1,this.training?.name,this.practiceDrone.lostFans]}),
      until: this.until,
      winner: this.winner,
      players: this.seats.map((s,i) => s && { ...s.player, ...(s.pop && {pop:true}), ...(s.medallion && {medallion:true}),
        ...(s.sunglasses && {sunglasses:s.sunglasses}), ...(s.tee && {tee:s.tee}),
        ...(s.tees?.length && (this.shop || s.player.midlife?.phase === 'hall') && {tees:s.tees}), wrist:this.hasWrist(i), kills: s.kills || 0, deaths: s.deaths || 0 }),
      // [id, x, y, z, yaw, rider seat or -1, ticks since mount or release or -1]
      ...(this.bikes.length ? { bikes: this.bikes.map(b => bikeRow(b, this.tick)) } : {}),
      // 👹 [id, x, y, z, yaw] of each head in the air, and the wave they are. (🩹 One that takes more than one hit carries [kind, stage, age, bite seat or null, hits left, hits it took whole] after: view.mjs bars it.)
      ...(this.waves ? { heads: this.heads.map((h) => [h.id, Math.round(h.x * 100) / 100, Math.round(h.y * 100) / 100, Math.round(h.z * 100) / 100, Math.round(h.yaw), ...((h.max || 0) > 1 ? [h.kind || 'head', h.stage || 0, h.bite ? 1 : Math.min(1, (this.tick - h.born) / HZ), h.bite ? h.bite.seat : null, h.boss ? h.hp : h.shots, h.max] : h.bite ? [h.kind || 'head', h.stage || 0, 1, h.bite.seat] : this.tick - h.born < HZ * 0.4 ? [h.kind || 'head', h.stage || 0, (this.tick - h.born) / HZ] : h.kind ? [h.kind, h.stage || 0] : [])]), wave: this.wave, left: this.heads.length + this.headsOwed + (this.bossOwed ? 1 : 0), ...(this.heads.some((h) => h.boss) ? { boss: (({ kind, stage, hp, max }) => ({ kind, stage, hp, max }))(this.heads.find((h) => h.boss)) } : this.bossOwed ? { bossNext: this.bossOwed } : {}), ...(this.heads.some((h) => h.tier === 'elite') ? { elite: (({ kind, shots, max }) => ({ kind, stage: 0, hp: shots, max }))(this.heads.find((h) => h.tier === 'elite')) } : {}), armed: this.wave > 0 || this.openingWaveAt !== null || this.hasHeldGun(), waveCount: this.openingWaveAt === null ? 0 : Math.max(0, Math.ceil((this.openingWaveAt - this.tick) / HZ)) } : {}),
      // 🩸 (All the stains, every two seconds and whenever one was just made: the events carry them as they happen, this is for whoever was not here.)
      ...((this.stains.length && this.tick % 120 === 0 || this.stainsNew) ? { stains: (this.stainsNew = false, this.stains) } : {}),
      acks: this.seats.map((s) => s?.ack || 0),
      // ⏱️ How many steps each body has lived. A body moves by its own commands, none on a tick when they are late and several on the next, so in the server's ticks it stops and leaps; in its own steps it walks evenly. Whoever watches plays it back by these (net.mjs interpolate, `own`).
      moves: this.seats.map((s) => s?.moves || 0),
      bops: this.seats.map((s) => s?.bops || 0),
      // 🔗 [how many in the chain, what it is worth so far], by seat, while in the air.
      combos: this.seats.map((s) => (s?.combo ? [s.combo, s.pending] : 0)),
      drones: this.drones.filter((d) => d.alive).map((d) => ({ id: d.id, x: Math.round(d.x * 1000) / 1000, y: d.y, dir: d.dir })),
      rockets: this.rockets.map((r) => ({ ...r })),
      items: [...items, ...(this.skim ? [this.skim] : []), ...this.looseSkims].map((it) => ({
        id: it.id, kind: it.kind, x: it.x, y: it.y, z: it.z, holder: it.holder, spin: it.spin, ...(it.kind === 'shoot' && (it.spent || it.thrownBy >= 0) ? {inFlight:true} : {}), ...(it.awayUntil ? { away: true } : {}),
        ...(it.kind === 'spraypaint' ? {sprayColor:it.sprayColor} : {}),
        ...(it.kind === 'spraypaint' && it.holder>=0 && it.sprayTip && this.tick-it.tipAt<10 ? {sprayTip:it.sprayTip} : {}),
        ...(it.kind === 'chalk' ? { chalkLeft:it.chalkLeft ?? 1, chalkColor:it.chalkColor ?? CHALK_COLORS[0],
          ...(it.holder >= 0 && it.chalkTip && this.tick-it.tipAt <= 12 ? {chalkTip:{...it.chalkTip}} : {}) } : {}),
        ...(tableNade(it) ? { effect: it.effect, ...(this.seats[it.holder]?.drawNade?.id === it.id
          ? {pull: nadePower((this.tick - this.seats[it.holder].drawNade.tick) * 1000 / HZ)} : {}) } : {}),
        ...(it.grab ? { grabber: it.grab.seat, reach: Math.min(1, (this.tick - it.grab.start) / it.grab.ticks) } : {}),
        ...(it.onHatch && {onHatch:true}),
        ...(it.issuedAt!=null && it.holder>=0 && {issuedAt:it.issuedAt}),
        ...((it.rocket || sidearmOf(it.id)) && it.shotAt!=null && this.tick<it.ready && {shotAt:it.shotAt}),
        ...(it.reloadUntil && {reloadUntil:it.reloadUntil}),
        ...(it.stageSlot != null ? { stageSlot: it.stageSlot } : {}), ...(it.rackAt != null && this.tick >= it.rackAt ? { rack: Math.min(1, (this.tick - it.rackAt) / (HZ * .8)) } : {}), ...(it.kind === 'shoot' ? { ammo: it.ammo } : {}), ...(it.rail ? { rail: 1 } : {}), ...(it.rocket ? { rocket: 1 } : {}), ...(it.auto ? { auto: 1 } : {}), ...(it.scatter ? { scatter: 1 } : {}),
        ...(it.kind === 'wings' ? { wearer: it.wearer, hp: it.hp } : {}),
        ...(it.loot && {loot:it.loot}),
        ...(it.popAt!=null && {popAt:it.popAt}),
        ...(it.kind === 'wrist' ? { wearer:it.wearer } : {}),
        ...(it.kind === 'phones' ? { wearer: it.wearer, tint: it.tint } : {}),
      })),
      bullets: this.bullets.map((b) => ({ id: b.id, owner: b.owner, x: b.x, y: b.y, z: b.z, vx: b.vx, vy: b.vy, vz: b.vz, ...(b.slug && {slug:1}) })),
      events: this.events.filter((e) => this.tick - e.tick <= EVENT_TICKS).map((e) => ({ ...e })),
    };
  }
}
