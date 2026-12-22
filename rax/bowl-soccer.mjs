// The server owns the hatch and the one ball. Each ball sample includes
// its position so a late arrival, a second camera and a tape see the same play.
import { BALL, createBowlBall } from './ball.mjs';
import { boardReach } from './stone-board.mjs';
import { flagstones } from './flagstones.mjs';
import { CFG, DT, STAGE_HALF, SCHEME_LEAD, SCHEME_CELEBRATION, SCHEME_IDLE,
  insideRaxball, seatRaxball } from './world.mjs';

import { bowlHeight, BOWL_COURT } from './skate-bowl.mjs';

// West wall. Project the actual grout onto a near-vertical plane on the lower bank.
// Local x runs downhill, y points into the court and z runs along the wall.
function wallStone() {
  let center, edge;
  const site = {u:-13.04, v:0, spacing:1.8};
  const socket = {...site, capture(point,rim) { center = point; edge = rim; }};
  flagstones(STAGE_HALF,(x,z)=>bowlHeight(x,z,STAGE_HALF),{court:BOWL_COURT,socket,onlyCell:socket});
  const [bankX,y,z] = center;
  // Bring the face forward so the rising bank clears the lower rim.
  const x = bankX + .28;
  const angle = 78*Math.PI/180, c = Math.cos(angle), s = Math.sin(angle);
  const corners = edge.map(([a,b,d])=>[(a-bankX)*c-(b-y)*s,d-z]);
  return Object.freeze({...site,x,y,z,c,s,corners,edge});
}
export const SERVE = wallStone();
export const GOAL = SERVE;
const {x,y,z,c,s,corners} = SERVE;
export const wallPoint = (u,d,v) => [x+c*u+s*d,y-s*u+c*d,z+v];
export function insideSocket(u,v,margin = 0) {
  return corners.every(([a,b],i) => {
    const [m,n] = corners[(i+1)%corners.length];
    return (u-a)*(n-b) - (v-b)*(m-a) >= margin*Math.hypot(m-a,n-b);
  });
}
export const atServe = p => insideRaxball(p) && Math.hypot(p.x-x,p.z-z)<3.2 &&
  Math.abs(p.y-CFG.eyeHeight-bowlHeight(p.x,p.z,STAGE_HALF))<1;

const ease = t => t*t*(3 - 2*t);
const depth = -.64;
const ticks = seconds => Math.round(seconds / DT);

// Public #paintings from the AC Mime image/png board. Keep each credit
// with its code so a late join or a replay sees the room's original pick.
export const ballGallery = [
  ['qpu','@q13R608tx'], ['nrh','@Maelyn'], ['283','@wumbus'],
  ['bxb','@q13R608tx'], ['3sf','@m005e'], ['ugv','@jeffrey'],
].map(([code,artist])=>({code,artist}));

export function createBowlSoccer(match, parked = () => false) {
  let painting = Math.floor(Math.random()*ballGallery.length);
  const physics = createBowlBall(match);
  const { ball } = physics;
  const park = () => Object.assign(ball, { x:x+s*depth, y:y+c*depth, z, vx: 0, vy: 0, vz: 0 });
  park();
  let phase = 'ready', age = 0, opening = 0, cue, entry, cleared = false;
  let startedAt = 0, idle = 0;
  // A visit survives respawns. A replacement in the same seat starts fresh.
  const goals = new WeakMap(), bops = new WeakMap();
  let players = new WeakSet(), emptyTicks = 0;
  const playing = visit => players.has(visit) && !visit.trial;
  function assign(visit) {
    if (phase === 'ready' || !visit?.player) return;
    seatRaxball(visit.player, playing(visit));
    visit.ballSteps = null;
  }
  function setCourt(saved) {
    match.lockBowlMat?.(phase !== 'ready');
    players = new WeakSet();
    emptyTicks = 0;
    match.seats?.forEach((visit,i) => {
      if (!visit?.player) return;
      if (phase === 'ready') {
        delete visit.player.raxball;
        return;
      }
      if (!visit.trial && (Array.isArray(saved) ? saved.includes(i) :
          !parked(i) && insideRaxball(visit.player))) players.add(visit);
      assign(visit);
    });
  }
  let pendingBop, bop;
  let lastTouch = null, kicker, winner = null;
  const touch = () => match.seats && match.seats[lastTouch] !== kicker ? null : lastTouch;
  const change = next => { phase = next; age = 0; };
  // A timeout has no scorer. Retain prior goals for the next serve.
  const reset = () => {
    change('ready');
    setCourt();
    opening = startedAt = idle = 0;
    entry = cue = bop = pendingBop = kicker = undefined;
    cleared = false;
    winner = lastTouch = null;
    park();
  };
  const idleOf = saved => Number.isSafeInteger(saved.idle) && saved.idle > 0 ? Math.min(saved.idle, SCHEME_IDLE) : 0;
  return {
    ball, reset, playing, assign,
    watch(visit) {
      if (!players.delete(visit)) return;
      if (phase==='play' && kicker===visit) { lastTouch=null; kicker=undefined; }
      assign(visit);
    },
    get active() { return phase !== 'ready'; },
    get kicked() { return cue === 'kick'; },
    // A planned handoff has verified visits, unlike a loose ball left in an
    // empty room. Rebind the score and the last kick to the new seat objects.
    checkpoint() {
      const {scores, bops, players} = this.panels;
      return {phase, age, idle, opening, entry, cleared, startedAt, art:ballGallery[painting].code,
        ball:{x:ball.x, y:ball.y, z:ball.z, vx:ball.vx, vy:ball.vy, vz:ball.vz},
        scores, bops, players, lastTouch:touch(), winner};
    },
    restore(run) {
      // Older saves could include a live shot and another game. Retain
      // the scores, but put the ball back when that court is occupied.
      const active = match.bowlScheme;
      if (match.focusedBowl || (active && active !== 'soccer')) reset();
      else {
        idle = idleOf(run);
        ({phase, age, opening, entry, cleared, startedAt, lastTouch, winner} = run);
        Object.assign(ball, run.ball);
        setCourt(run.players);
      }
      const original = ballGallery.findIndex(p => p.code === run.art);
      if (original >= 0) painting = original;
      kicker = match.seats[lastTouch];
      if (!kicker) lastTouch = winner = null;
      for (const [i,n] of run.scores || []) if (match.seats[i]) goals.set(match.seats[i], n);
      for (const [i,n] of run.bops || []) if (match.seats[i]) bops.set(match.seats[i], n);
    },
    // Use the room's flight checkpoint. Time pauses with an empty bowl.
    // A returning ball has no owner. A finished shot stays in the hatch.
    flight() {
      if (phase !== 'play' && phase !== 'countdown' && phase !== 'pop') return null;
      const {x,y,z,vx,vy,vz} = ball;
      return {phase, age, idle, elapsed:match.tick-startedAt, cleared, art:ballGallery[painting].code,
        x,y,z,vx,vy,vz};
    },
    resume(saved) {
      if (!saved || match.focusedBowl || phase !== 'ready' || match.bowlScheme || !['countdown','pop','play'].includes(saved.phase)) return;
      const {x,y,z,vx,vy,vz,elapsed} = saved;
      if (![x,y,z,vx,vy,vz].every(Number.isFinite) || Math.hypot(x,z)>STAGE_HALF ||
          y < -1 || y > 100 || Math.hypot(vx,vy,vz)>100 ||
          !Number.isSafeInteger(elapsed) || elapsed<0 || !Number.isSafeInteger(saved.age) || saved.age<0 ||
          (saved.phase==='countdown' && saved.age>=SCHEME_LEAD) ||
          (saved.phase==='pop' && saved.age>ticks(1))) return;
      const original = ballGallery.findIndex(p => p.code === saved.art);
      if (original>=0) painting = original;
      Object.assign(ball, {x,y,z,vx,vy,vz});
      phase = saved.phase;
      age = saved.age;
      idle = idleOf(saved);
      startedAt = match.tick-elapsed;
      cleared = saved.cleared === true;
      opening = phase === 'countdown' ? ease(Math.min(1,age/ticks(.22))) : 1;
      // An empty-room flight has no surviving visits. Allow the loose
      // ball to finish, then reopen the stone for a new kickoff.
      setCourt([]);
    },
    playerBop(attacker, target) {
      if (phase !== 'play' || !playing(attacker) || !playing(target)) return false;
      bops.set(attacker, (bops.get(attacker) || 0) + 1);
      // Count simultaneous hits, but give the announcer only one line.
      pendingBop ??= { attacker, target };
      return true;
    },
    get panels() {
      const scores = [], hits = [], roster = [];
      match.seats?.forEach((visit,seat) => {
        if (playing(visit)) roster.push(seat);
        if (goals.has(visit)) scores.push([seat,goals.get(visit)]);
        if (bops.has(visit)) hits.push([seat,bops.get(visit)]);
      });
      const current=touch();
      return { phase, serve:opening, goal:opening,
        ...(scores.length && {scores}),
        ...(hits.length && {bops:hits}),
        ...(bop && {bop}),
        ...(phase !== 'ready' && {scheme:'soccer', players:roster, lastTouch:current,
          winner:current===winner ? winner : null, startedAt, painting:ballGallery[painting],
          ...(entry && {endedAt:entry.tick})}),
        ...(cue && {cue}) };
    },
    open(p) {
      if (match.focusedBowl || phase !== 'ready' || match.bowlScheme || !(atServe(p) || (insideRaxball(p) && boardReach(p)))) return false;
      painting = (painting+1)%ballGallery.length;
      startedAt = match.tick || 0;
      idle = 0;
      change('countdown');
      setCourt();
      return true;
    },
    step() {
      cue = bop = null;
      if (pendingBop) {
        const attacker = match.seats.indexOf(pendingBop.attacker);
        const target = match.seats.indexOf(pendingBop.target);
        if (attacker >= 0 && target >= 0) bop = {attacker, target};
        pendingBop = null;
      }
      if (phase === 'ready') return false;
      age++;
      if (phase === 'countdown') {
        if (age === 1) cue = 'open';
        opening = ease(Math.min(1,age / ticks(.22)));
        if (age >= SCHEME_LEAD) { change('pop'); cue = 'pop'; }
      } else if (phase === 'pop') {
        const d = depth + 9 * age * DT;
        ball.x = x+s*d;
        ball.y = y+c*d;
        if (d >= BALL.r) {
          Object.assign(ball, { vy: 4, vx: 8, vz: 0 });
          change('play');
        }
      } else if (phase === 'play') {
        const moving = physics.step();
        if (match.seats?.some(s=>s?.player) && !match.seats.some(playing)) emptyTicks++;
        idle = physics.kicked ? 0 : idle + 1;
        if (physics.kicked) {
          lastTouch = physics.kicker ?? null;
          kicker = match.seats?.[lastTouch];
          cue = 'kick';
        }
        // The launch must leave the stone before a return can score.
        // A floating ball can dip to the submerged mouth. Airborne shots
        // still need to clear the rim at their actual height.
        const dip = physics.afloat ? Math.max(0, ball.y-y) : 0;
        const dy = ball.y-y-dip;
        const distance = (ball.x-x)*s + dy*c;
        const downhill = (ball.x-x)*c - dy*s;
        if (distance > 1.5) cleared = true;
        if (cleared && distance <= BALL.r+.06 && distance >= -BALL.r &&
            insideSocket(downhill,ball.z-z,BALL.r)) {
          entry = { tick:match.tick, x: ball.x, y: ball.y, z: ball.z, dip };
          Object.assign(ball, {vx:0, vy:0, vz:0});
          winner = touch();
          if (winner != null && kicker) {
            goals.set(kicker,(goals.get(kicker) || 0)+1);
            match.onAction?.('goal', {seat:winner});
          }
          change('drop');
          cue = 'net';
        } else if (idle >= SCHEME_IDLE || emptyTicks >= SCHEME_LEAD) {
          reset();
          return true;
        }
        return moving || !!bop || phase === 'drop';
      } else if (phase === 'drop') {
        const t = age / ticks(.32);
        // Sink in front of the stone before sliding through it.
        const slide = ease(entry.dip ? Math.max(0,2*t-1) : t);
        const height = entry.y - entry.dip * ease(Math.min(1,2*t));
        ball.x = entry.x + (x+s*depth - entry.x) * slide;
        ball.z = entry.z + (z - entry.z) * slide;
        ball.y = height + (y+c*depth - height) * slide;
        if (t === 1) change('close');
      } else if (phase === 'close') {
        opening = 1 - ease(age / ticks(.3));
        if (!opening) { change('scored'); cue = 'goal'; }
      } else if (phase === 'scored' && age >= (winner === null ? ticks(.55) : SCHEME_CELEBRATION)) {
        reset();
      }
      return true;
    },
  };
}
