import { direction } from './world.mjs';
import { BOWL_LIP } from './skate-bowl.mjs';
import { waterSurface } from './bowl-ship.mjs';
import { isThreat } from './drone-training.mjs';
import { ENEMIES } from './enemies.mjs';
import { DEVICE_FRESH_MS } from './net.mjs';
import { EYE_RADIUS } from './spectator-models.mjs';
import { sprayRadius } from './bowl-paint.mjs';
import { OSKIE_PANEL, POOL_PANEL } from './bowl-walk.mjs';
import { cabinetAt } from './rail-bank.mjs';
import { paintScreen } from './no-paint.mjs';
import { dockPose, peek } from './dock.mjs';

// 🛫 The idle flyover
// A drone nobody is flying takes itself on a tour and comes round again. The
// tour is not written down: it is worked out from what there is to see when
// the drone is let go, and worked out afresh each lap, so it finds what was
// built or who came in since. Four movements, each handing on to the next:
//   1. the climb     a rising turn round the tower, foot to above the roof,
//                    eye on the tower all the way
//   2. the pull-out  back and up until the whole small planet is in view,
//                    and a slow arc round it at that distance
//   3. the sights    down among whatever is worth a look (`sights`: a pad to
//                    play, a screen, a build, the ball, whoever is about),
//                    nearest first from wherever it is, a part-turn round
//                    each with the eye held on it; one that moves (a person,
//                    the ball) is followed as it goes
//   4. the return    back to the foot of the climb
// With nothing told to it, it looks over the yard itself: the door, the walk
// up to it, and a turn through the trees.
// It is a list of places to pass through, each with a thing to look at and a
// speed to arrive at, joined by a smooth curve (Catmull-Rom), so the path has
// no corners and can be read off for any moment; a leg that would cut
// through the tower goes round its corner instead. Metres, in the plaza's
// own (x east, z north, y up; the tower's door faces south).
const TOWER = { x: 0, z: 4 };
const TOWER_HALF = 11; // the tower's footprint and a drone's width of air round it
// What of the tower is solid to a drone: the glass hall on the ground (the north half of its footprint, up to the first floor), and the floors over it up to the roof. Under the first floor, south of the hall's front, is open air between the legs.
export const solidAt = (x, y, z, roof) =>
  (Math.abs(x) < 8.6 && z > 0.9 && z < 8.6 && y < 12.5) || (Math.abs(x) < 8.8 && Math.abs(z) < 8.8 && y > 11.5 && y < roof + 1);

// Take a new zoom for up to five seconds. Hold one lens at a time so
// simultaneous zooms do not flicker. A long hold gets occasional revisits.
export function zoomDirector() {
  const lenses = new Map();
  let current = null;
  return {
    update(list, now) {
      const held = new Set();
      for (const [seat, zoom, outside] of list) {
        held.add(seat);
        let lens = lenses.get(seat);
        if (!lens || now - lens.at >= 500) {
          lens = { seat, next: now };
          lenses.set(seat, lens);
        }
        Object.assign(lens, { zoom, outside, at: now });
      }
      for (const seat of lenses.keys()) if (!held.has(seat)) lenses.delete(seat);
    },
    shot(now, eligible) {
      for (const [seat, lens] of lenses) {
        if (now - lens.at >= 500 || !eligible(seat)) lenses.delete(seat);
      }
      if (current && lenses.get(current.seat) === current && now < current.until) return current;
      current = null;
      for (const lens of lenses.values()) {
        if (lens.next <= now && (!current || lens.next < current.next)) current = lens;
      }
      if (current) {
        current.until = now + (current.until ? 4000 : 5000);
        current.next = now + 24000;
      }
      return current;
    },
  };
}

// The room repeats a raised arm every 900 ms. Keep its original place in
// line until lowered, even after LIVE has moved on to another player.
export function raisedWatches() {
  const raised = new Map();
  return {
    clear() { raised.clear(); },
    update(seat, open, now) {
      const watch = raised.get(seat);
      if (!open) raised.delete(seat);
      else if (watch && now - watch.at < 2600) watch.at = now;
      else {
        raised.delete(seat);
        raised.set(seat, { since: now, at: now });
      }
    },
    seats(now) {
      for (const [seat, watch] of raised) if (now - watch.at >= 2600) raised.delete(seat);
      return [...raised.keys()];
    },
    shot(now, bodyFor) {
      for (const [seat, { since, at }] of raised) {
        // Give the arm time to come up. One four-second cut per opening.
        if (now - since < 200 || now - since >= 4200 || now - at >= 1600) continue;
        const p = bodyFor(seat);
        if (!p?.alive || p.wrist === false) continue;
        // Look past the left cheek at the worn face other players see.
        const ahead = direction(p.yaw), left = direction(p.yaw + 90);
        const eye = p.y + .61 * (p.proneT || 0);
        const x = p.x + .26 * left.x + .1 * ahead.x, y = eye - .02, z = p.z + .26 * left.z + .1 * ahead.z;
        const lx = p.x + .14 * left.x + .31 * ahead.x, ly = eye - .36, lz = p.z + .14 * left.z + .31 * ahead.z;
        const yaw = Math.atan2(lx - x, lz - z) * 180 / Math.PI;
        const pitch = Math.atan2(ly - y, Math.hypot(lx - x, lz - z)) * 180 / Math.PI;
        return { x, y, z, lx, ly, lz, yaw, pitch, focalLength: 32, wristSeat: seat };
      }
      return null;
    },
  };
}

// A LIVE cut borrows only the camera pose the room already sees. Take the
// launch, then give the director most of each lap for the other players.
export function wristDirector() {
  let seat = -1, start = 0, last = 0, shot = null;
  return (device, body, now, selected = false) => {
    if (!device || !body?.alive || body.wrist === false || now - device.at >= DEVICE_FRESH_MS) {
      seat = -1;
      shot = null;
      return null;
    }
    const { x, y, z, yaw, pitch } = device;
    // The first report can still be inside the head during liftoff.
    if (Math.hypot(x - body.x, y - body.y, z - body.z) < .42) {
      shot = null;
      return null;
    }
    if (seat !== device.seat || now - last >= DEVICE_FRESH_MS) {
      seat = device.seat;
      start = now;
      shot = null;
    }
    const elapsed = now - start, dt = now - last;
    last = now;
    if (!selected && elapsed >= 5000 && elapsed % 24000 >= 4000) {
      shot = null;
      return null;
    }
    // The wire updates at most ten times a second. Ease between reports,
    // crossing north by the short arc. Never glide in from another shot.
    if (!shot || Math.hypot(x - shot.x, y - shot.y, z - shot.z) > 8) {
      shot = { x, y, z, yaw, pitch, wristSeat: seat };
    } else {
      const k = 1 - Math.exp(-dt / 75);
      shot.x += (x - shot.x) * k;
      shot.y += (y - shot.y) * k;
      shot.z += (z - shot.z) * k;
      shot.yaw = (shot.yaw + ((yaw - shot.yaw + 540) % 360 - 180) * k + 360) % 360;
      shot.pitch += (pitch - shot.pitch) * k;
    }
    return shot;
  };
}

// The TV stays with a walker through short stops. If several people keep
// moving, give them a turn in seat order, independent of roster updates.
export function tvGuestDirector() {
  let current = -1, since = 0, movingAt = 0;
  const walking = p => p?.alive && !p.skyEntry && Math.hypot(p.vx, p.vz) > .5;
  return (now, seat, members, players) => {
    if (seat !== current) {
      current = seat;
      since = movingAt = now;
    }
    if (seat < 0) return seat;
    if (walking(players[seat])) movingAt = now;
    if (now - movingAt < 2000 && now - since < 9000) return seat;
    let first = Infinity, next = Infinity;
    for (const m of members) {
      if (m.seat < 0 || m.seat === seat || m.idle || !walking(players[m.seat])) continue;
      first = Math.min(first, m.seat);
      if (m.seat > seat) next = Math.min(next, m.seat);
    }
    return next < Infinity ? next : first < Infinity ? first : seat;
  };
}

// Leave the card up for a full scan, even after a slow connection or an
// interrupted pairing. Only borrow an eye at a cut. If it vanishes, finish
// the shot over the bowl instead of cutting back and forth on a weak feed.
export function tvAttractDirector() {
  const follow = liveFollowDirector(), group = liveGroupDirector();
  let start, cut, source, lead;
  return (now, inputAt, room) => {
    if (!room) { start = cut = undefined; return null; }
    start = Math.max(start ?? now, inputAt);
    const elapsed = now - start, lap = Math.floor(elapsed / 36000);
    const time = elapsed % 36000;
    if (elapsed < 0 || time < 12000) { cut = undefined; return null; }
    const { eye, seat, cast, body, state, walk, aspect, heads } = room;
    const slot = time < 18000 ? 0 : time < 23000 ? 1 : time < 30000 ? 2 : 3;
    const stream = eye && eye.platforms?.length !== 0 && now - eye.at < 1200 && !state.offlineEyes?.includes('live');
    if (cut !== lap * 4 + slot) {
      cut = lap * 4 + slot;
      lead = seat;
      source = slot === 0 ? (stream ? 'live' : 'follow') :
        slot === 1 ? 'pov' : slot === 2 ? 'group' : null;
    }
    if (source === 'live' && stream) {
      const { x, y, z, yaw, pitch } = eye, d = direction(yaw, pitch);
      return { kind: source, shot: { x, y, z, yaw, pitch, focalLength: 18,
        lx: x + d.x * 8, ly: y + d.y * 8, lz: z + d.z * 8 } };
    }
    if ((source === 'follow' || source === 'pov') && lead >= 0 && cast.some(m => m.seat === lead)) {
      if (source === 'pov') return { kind: source, seat: lead };
      const shot = follow(now, lead, cast, state.players, body, walk)?.shot;
      if (shot) return { kind: source, shot };
    }
    if (source === 'group') {
      const shot = group(now, cast, body, state.items, walk, aspect, heads, state.training);
      if (shot) return { kind: source, shot };
    }
    source = null;
    return bowlTour(slot, time, lap, walk.inner, room.ocean);
  };
}

// The empty room has its own subjects. Visit a different stone each lap,
// skim over the trampoline, look down the drain, then reveal the whole ship.
const stones = [OSKIE_PANEL, paintScreen, POOL_PANEL];
function bowlTour(slot, time, lap, r, ocean) {
  const a = lap * 2.4;
  function shot(kind, x, y, z, lx, ly, lz, lens) {
    if (ocean && Math.hypot(x, z) < r) {
      const rise = Math.max(0, waterSurface(ocean, lx, lz) - ly);
      ly += rise;
      y = Math.max(y + rise, waterSurface(ocean, x, z) + 1);
    }
    return { kind, shot: lookAt(x, y, z, lx, ly, lz, lens) };
  }
  if (slot === 0) {
    const u = (time - 12000) / 6000, p = stones[lap % stones.length];
    const angle = p.yaw * Math.PI / 180, side = 3 - 6 * u;
    const back = 5.2 - 2.5 * Math.sin(u * Math.PI);
    const bank = shot('bank', p.x - back * Math.sin(angle) + side * Math.cos(angle),
      p.y + 1.2 + back * .35, p.z - back * Math.cos(angle) - side * Math.sin(angle),
      p.x, p.y, p.z, 28);
    return { ...bank, panel: p };
  }
  if (slot === 1) {
    const u = (time - 18000) / 5000, angle = a + 3.5 - .65 * u, radius = r * (.6 - .38 * u);
    return shot('glide', radius * Math.sin(angle), 3.4 - 1.5 * u, radius * Math.cos(angle), 0, .6, 0, 16);
  }
  if (slot === 2) {
    const u = (time - 23000) / 7000, angle = a + 1.2 * u;
    return shot('overhead', r * .36 * Math.sin(angle), r * (1.5 - .85 * u), r * .36 * Math.cos(angle), 0, 0, 0, 19);
  }
  const u = (time - 30000) / 6000, angle = a + 2 + .6 * u, radius = r * (1.04 + 1.18 * u);
  return shot('wide', radius * Math.sin(angle), r * (.75 + .9 * u), radius * Math.cos(angle), 0, 2, 0, 18);
}

// The guest camera and its gold eye use the same room clock and body pose.
// Only a change of shot or subject needs to cross the network.
export function guestShot(mode, body, seconds, half, subject = 0) {
  let x, y, z, lx = 0, ly = 1.2, lz = 0, focalLength = 12;
  if (mode === 'nopaint') {
    // The physical guest eye belongs at the same screen as the read-only view.
    ({x,y,z}=dockPose(paintScreen,{sx:1,sy:1}));
    lx = paintScreen.x;
    lz = paintScreen.z;
    ly = paintScreen.y;
    focalLength = 18;
  } else if (!body && mode !== 'overview') {
    const a = seconds / 9;
    x = half * .72 * Math.sin(a);
    y = 5 + 1.6 * Math.cos(2 * a);
    z = half * .72 * Math.cos(a);
  } else if (mode === 'overview') {
    // The short side of the lens contains the rim, even on a tall phone.
    x = 0;
    y = half * 1.72;
    z = -half * .62;
    ly = 2;
    focalLength = 14;
  } else {
    lx = body.x;
    ly = body.y - .55;
    lz = body.z;
    if (mode === 'chase') {
      const yaw = (body.lookYaw ?? body.yaw) * Math.PI / 180;
      x = lx - 4.4 * Math.sin(yaw);
      z = lz - 4.4 * Math.cos(yaw);
      // Lift before crossing the steep bank, including when just outside the rim.
      const bank = Math.max(0, Math.min(1, (Math.hypot(x, z) / half - .66) / .31));
      y = Math.max(body.y + 1.25, 2.9 + 3.4 * bank * bank);
      focalLength = 18;
    } else {
      // Give orbits around different players distinct positions on the same path.
      const a = seconds * .38 + .24 * Math.sin(seconds * .9) + subject * 2.4;
      x = 4.2 * Math.sin(a);
      z = 3.5 * Math.cos(a);
      const rise = Math.max(0, 1 - Math.hypot(lx - x, lz - z) / 3);
      y = Math.max(3.45 + .45 * Math.sin(3 * a) + .09 * Math.sin(seconds * 4), (body.y + 1.55) * rise);
      focalLength = Math.max(10, Math.min(28, 2.4 * Math.hypot(lx - x, ly - y, lz - z)));
    }
  }
  return lookAt(x, y, z, lx, ly, lz, focalLength);
}

function lookAt(x, y, z, lx, ly, lz, focalLength) {
  const yaw = Math.atan2(lx - x, lz - z) * 180 / Math.PI;
  const pitch = Math.atan2(ly - y, Math.hypot(lx - x, lz - z)) * 180 / Math.PI;
  return { x, y, z, lx, ly, lz, yaw, pitch, focalLength };
}

// Take off from the last rendered pose, even if another tap interrupts a hop.
// Track the live destination so landing on a moving player stays continuous.
export const GUEST_HOP_MS = 480;
export function guestHop(from, to, elapsed, previousYaw = from.yaw) {
  if (elapsed <= 0) return from;
  if (elapsed >= GUEST_HOP_MS) return to;
  const t = elapsed / GUEST_HOP_MS, u = t*t*(3 - 2*t);
  const mix = key => from[key] + (to[key] - from[key])*u;
  const distance = Math.hypot(to.x-from.x, to.z-from.z);
  const lift = 4*t*(1-t) * Math.min(3, .8 + .18*distance);
  // Swing around the subject so even opposite cameras keep it in frame.
  // Follow the previous heading through north if the destination moves.
  const targetYaw = previousYaw + ((to.yaw - previousYaw) % 360 + 540) % 360 - 180;
  const yaw = from.yaw + (targetYaw - from.yaw)*u, ahead = direction(yaw);
  const range = p => Math.hypot(p.lx - p.x, p.lz - p.z);
  const radius = range(from)*(1-u) + range(to)*u;
  const lx = mix('lx'), ly = mix('ly'), lz = mix('lz'), y = mix('y') + lift;
  return {
    x: lx - ahead.x*radius, y, z: lz - ahead.z*radius,
    lx, ly, lz, yaw, pitch: Math.atan2(ly-y, radius)*180/Math.PI,
    focalLength: mix('focalLength'),
  };
}

export const guestEyeKey = ({mode,subject}) => mode === 'overview' || mode === 'nopaint' ? mode : mode + subject;

// Smooth local zoom, with only sixteenth steps sent to the room.
export const guestZoom = z => Number.isFinite(z) ? Math.max(.5, Math.min(4, z)) : 1;
export const sharedZoom = z => Math.round(guestZoom(z)*16)/16;

// A shot has one physical lens. Its largest magnification sets the size
// for everyone who sees, paints or hits it, independent of roster order.
export function* guestLenses(guests, playerAt, seconds, half, offline) {
  const views = new Map(), screens = new Map();
  for (const m of guests) {
    if (m.seat >= 0 && m.screenFocus && !m.idle) screens.set(m.seat,m.screenFocus);
    if (!m.guestView || m.seat >= 0 || m.handle) continue;
    const key = guestEyeKey(m.guestView);
    if (offline?.has(key)) continue;
    const current = views.get(key);
    if (!current || (m.guestView.zoom ?? 1) > (current.zoom ?? 1)) views.set(key, m.guestView);
  }
  for (const [key, {mode,subject,zoom}] of views) {
    const body = playerAt(subject);
    const focus = mode !== 'overview' && mode !== 'nopaint' && body?.alive && screens.get(subject);
    const face = focus?.id === 'panel:oskie-panel' ? OSKIE_PANEL : focus?.id === 'panel:pool-panel' ? POOL_PANEL :
      focus?.id === 'panel:no-paint' ? paintScreen : focus && cabinetAt(focus.id)?.face;
    const pose = face && dockPose(face,{sx:1,sy:1});
    const {x,y,z,yaw,pitch} = pose ? peek(pose,face,pose.back,focus.peekX,focus.peekY)
      : guestShot(mode,body?.alive ? body : null,seconds,half,subject);
    yield {key,x,y,z,yaw,pitch,r:EYE_RADIUS*Math.sqrt(guestZoom(zoom))};
  }
}

export function cameraLenses(guests, playerAt, seconds, half, offline, tv) {
  const lenses = [...guestLenses(guests, playerAt, seconds, half, offline)];
  if (tv && !offline?.has('live')) lenses.push({key:'live',x:tv.x,y:tv.y,z:tv.z,r:EYE_RADIUS});
  return lenses;
}

// Resolve the first contact in the spray cone and keep the mark in eye space.
export function sprayEye(origin, end, guests, playerAt, seconds, half, offline) {
  const dx=end.x-origin.x, dy=end.y-origin.y, dz=end.z-origin.z;
  const length=Math.hypot(dx,dy,dz);
  if (length < .01) return null;
  const ux=dx/length, uy=dy/length, uz=dz/length;
  let first=null;
  for (const shot of guestLenses(guests,playerAt,seconds,half,offline)) {
    const {key}=shot;
    const x=shot.x-origin.x, y=shot.y-origin.y, z=shot.z-origin.z;
    const t=x*ux+y*uy+z*uz;
    if (t<=0 || t-shot.r>length || t>=(first?.t ?? Infinity)) continue;
    const rx=t*ux-x, ry=t*uy-y, rz=t*uz-z;
    const radius=shot.r+sprayRadius(t,end.pressure)*.65;
    const d2=rx*rx+ry*ry+rz*rz;
    if (d2>=radius*radius) continue;
    const depth=Math.sqrt(radius*radius-d2);
    const nx=(rx-depth*ux)/radius, ny=(ry-depth*uy)/radius, nz=(rz-depth*uz)/radius;
    const a=shot.yaw*Math.PI/180, b=shot.pitch*Math.PI/180;
    const ahead=nx*Math.sin(a)+nz*Math.cos(a);
    const normal=[nx*Math.cos(a)-nz*Math.sin(a),ny*Math.cos(b)-ahead*Math.sin(b),ny*Math.sin(b)+ahead*Math.cos(b)];
    first={key,t,normal,tip:{...end,air:true,x:shot.x+nx*shot.r,y:shot.y+ny*shot.r,z:shot.z+nz*shot.r}};
  }
  return first;
}

// Each spectator sees the same room clock and eye IDs. Even spacing is shared
// without a leader, so one drone can leave or take the controls independently.
export function homeDroneShot(eye, peers, seconds) {
  const ids = [eye, ...peers.map(peer => peer.id)].sort();
  const slot = ids.indexOf(eye);
  const angle = seconds * 0.18 + 2 * Math.PI * slot / ids.length;
  // The ring opens into a three-petal pattern, then rounds out again.
  const petals = (1 - Math.cos(seconds * 0.12)) / 2;
  const radius = 8 + 2 * petals * Math.cos(3 * angle);
  const x = radius * Math.sin(angle), z = radius * Math.cos(angle);
  const y = 6.5 + 1.2 * Math.sin(2 * angle + seconds * 0.08);
  const next = peers.find(peer => peer.id === ids[(slot + 1) % ids.length]);
  // Look across the ring to the next drone; a pilot leaving the tower cannot tow the group away.
  const peer = next && Math.hypot(next.x, next.y - 6.5, next.z) < 17 ? next : null;
  return { x, y, z, lx: peer?.x ?? 0, ly: peer?.y ?? 2, lz: peer?.z ?? 0 };
}

// The operator normally picks a living player. Keep the last subject through
// the plunge, death, new life and landing, even if the picker has moved on.
// The latest snapshot can cross a life boundary before the displayed pose.
export function liveFollowDirector() {
  let last;
  return (now, pick, members, players, shown, walk) => {
    const changing = p => p && (!p.alive || p.skyEntry || p.seaTicks);
    const member = seat => members.find(m => m.seat === seat && seat >= 0 && !m.idle);
    const old = last && member(last.seat);
    const same = old && old.handle === last.handle && players?.[old.seat];
    const keep = same && (changing(same) || same.life !== last.life || now < last.until);
    const who = keep ? old : member(pick);
    if (!who || !players?.[who.seat]) { last = null; return null; }
    const {seat, handle} = who, current = players[seat], p = shown(seat) ?? current;
    const previous = same && seat === last.seat ? last : null;
    const fresh = previous && p.life !== previous.life;
    const hold = changing(current) || changing(p) || fresh || current.life !== p.life;
    const until = hold ? now + 1200 : previous?.until ?? 0;

    // Keep a three-quarter silhouette and leave space in front. At speed,
    // follow the path of travel. At rest, follow the head. Ease short turns
    // through north but cut straight to a new life or subject.
    const speed = Math.hypot(p.vx || 0, p.vz || 0);
    const heading = speed > 1.5 ? Math.atan2(p.vx || 0, p.vz || 0) * 180 / Math.PI : p.lookYaw ?? p.yaw ?? 0;
    const dt = previous ? now - previous.at : Infinity;
    const angle = fresh || dt > 500 || dt < 0 ? heading :
      previous.angle + (((heading-previous.angle)%360+540)%360-180) * (1-Math.exp(-dt/180));
    last = {seat, handle, at:now, angle, life:p.life, until};

    const forward = direction(angle), back = direction(angle + 150);
    const radius = Math.hypot(p.x,p.z);
    let x = p.x + back.x*6.5, z = p.z + back.z*6.5, y = p.y + 2.5;
    if (radius > walk.outer && p.y < walk.y) {
      // Stay outside the hull when the swimmer is facing out to sea.
      const dot = (back.x*p.x + back.z*p.z)/radius;
      if (dot < 0) {
        const side = (back.x*p.z - back.z*p.x) < 0 ? -1 : 1;
        x = p.x + side*6.5*p.z/radius;
        z = p.z - side*6.5*p.x/radius;
      }
    } else {
      // Raise the boom as it crosses the coping and rail.
      const bank = Math.max(0, Math.min(1, (Math.hypot(x,z)/walk.inner - .64)/.36));
      y = Math.max(y, (walk.y+3.8)*bank*bank);
      // Pivot up if the lip would hide the player. Keep the camera at the
      // same distance instead of pulling far away on the steepest bank.
      if (radius < BOWL_LIP && Math.hypot(x,z) > BOWL_LIP) {
        const along = p.x*back.x + p.z*back.z;
        const run = Math.sqrt(along*along + BOWL_LIP**2 - radius**2) - along;
        const base = p.y-1.3, rise = walk.y+.1-base;
        if (rise*6.5 > (y-base)*run) {
          const k = Math.hypot(6.5,y-base)/Math.hypot(run,rise);
          x = p.x + back.x*run*k;
          z = p.z + back.z*run*k;
          y = base + rise*k;
        }
      }
    }
    const lead = p.alive && !p.skyEntry ? 1.6 : 0;
    const lx = p.x + forward.x*lead, lz = p.z + forward.z*lead;
    const ly = p.y - (p.prone || p.swimming ? .15 : p.alive ? .65 : 1.25);
    const shot = { x, y, z, lx, ly, lz, liveFollow:true, focalLength:23,
      yaw:Math.atan2(lx-x,lz-z)*180/Math.PI,
      pitch:Math.atan2(ly-y,Math.hypot(lx-x,lz-z))*180/Math.PI };
    return {seat, shot, locked:now < until};
  };
}

// The LIVE operator picks a single lead by activity. Frame the whole bowl
// group independently of that ranking, including a still partner watching
// someone paint. Leave a short window for the operator's detail shots.
export function liveGroupDirector() {
  let prev;
  return (now, cast, body, items, walk, aspect, heads = [], training) => {
    if (cast.length < 2 && !heads.length) { prev = null; return null; }
    let points = [];
    let count = 0;
    for (const {seat} of cast) {
      const p = body(seat);
      if (!p || p.skyEntry || p.drowned || !Number.isFinite(p.y) ||
          !(Math.hypot(p.x, p.z) <= walk.outer + 1)) continue;
      count++;
      points.push({x:p.x, y:p.y, z:p.z, r:.5},
        {x:p.x, y:p.y - (p.prone ? .2 : 1.5), z:p.z, r:.5});
      const held = items?.find(it => it.holder === seat && (it.sprayTip || it.chalkTip));
      const tip = held?.sprayTip || held?.chalkTip;
      if (tip && !tip.air && Math.hypot(tip.x-p.x, tip.y-p.y, tip.z-p.z) < 5)
        points.push({x:tip.x, y:tip.y, z:tip.z, r:.2});
    }
    // Use the poses being drawn, including heads arriving beyond the rim.
    const enemies = [];
    for (const [id,x,y,z,,kind,stage] of heads) {
      if (!isThreat(kind, training) || !Number.isFinite(x+y+z)) continue;
      const enemy = ENEMIES[kind];
      const r = enemy?.stages?.[stage ?? 0]?.r ?? enemy?.r ?? .6;
      enemies.push({id,x,y,z,r:r+.35});
    }
    if (count < 2 && !enemies.length) { prev = null; return null; }
    const dt = prev ? (now - prev.at) / 1000 : Infinity;
    const reset = dt > .5 || dt < 0;
    const start = reset ? now : prev.start;
    const age = (now - start) / 1000;
    // Give the oldest attacker a short tracking shot between wide shots.
    // Stay with its ID through reordering, cutting wide if it disappears.
    const close = age % 12 >= 2 && age % 12 < 5;
    const target = close ? prev?.target ?? enemies[0]?.id : undefined;
    const lead = enemies.find(e => e.id === target);
    if (lead) points = [lead];
    else points.push(...enemies);
    const cut = reset || prev.lead !== lead?.id;
    const mid = axis => (Math.min(...points.map(p => p[axis])) + Math.max(...points.map(p => p[axis]))) / 2;
    const follow = (a, b, rate) => cut ? b : b + (a-b)*Math.exp(-rate*dt);
    const lx = follow(prev?.lx, mid('x'), 7), ly = follow(prev?.ly, mid('y'), 7), lz = follow(prev?.lz, mid('z'), 7);
    const side = cut ? Math.atan2(-lx, -lz) : prev.side;
    const az = side + .55 * Math.sin(age * .15);
    const span = Math.max(...points.map(p => Math.hypot(p.x-lx, p.y-ly, p.z-lz) + p.r));
    const back = Math.max(.7 * span, follow(prev?.back, 3 + span, 4));
    const rise = Math.max(walk.y + 1.6 - ly, .85 * back, span);
    const x = lx + back*Math.sin(az), y = ly + rise, z = lz + back*Math.cos(az);
    const focusDistance = Math.hypot(back, rise);
    // Fit both axes of the 24 mm gate, including the nearer side of each
    // body. Widen immediately at the edge, ease back in as players converge.
    let lens = 28;
    for (const p of points) {
      const dx = p.x-lx, dy = p.y-ly, dz = p.z-lz;
      const along = dx*Math.sin(az) + dz*Math.cos(az);
      const across = dx*Math.cos(az) - dz*Math.sin(az);
      const up = (dy*back - along*rise) / focusDistance;
      const depth = focusDistance - (along*back + dy*rise) / focusDistance - p.r;
      lens = Math.min(lens, 9.6 * depth * Math.max(1, aspect) / (Math.abs(across)+p.r),
        9.6 * depth / (Math.min(1, aspect) * (Math.abs(up)+p.r)));
    }
    const focalLength = Math.min(lens, follow(prev?.focalLength, lens, 2));
    prev = {at:now, start, side, lx, ly, lz, back, focalLength, target, lead:lead?.id};
    // In a solo encounter, return to the player every twelve seconds.
    if (count === 1 ? age % 12 >= 8 : age % 24 >= 20) return null;
    return {x,y,z,lx,ly,lz, yaw:Math.atan2(lx-x, lz-z)*180/Math.PI,
      pitch:-Math.atan2(rise, back)*180/Math.PI, focalLength, focusDistance, aperture:8};
  };
}

// A three-quarter view of the live group. A sphere around the group fits
// even when the narrow side of the viewport changes on rotation.
export function actionShot(snapshot, movingBalls, aspect) {
  const subjects = [];
  for (const p of snapshot.players || [])
    if (p && p.alive !== false) subjects.push({ x: p.x, y: p.y - 0.65, z: p.z, r: 1.15 });
  for (const [, x, y, z] of snapshot.heads || []) subjects.push({ x, y, z, r: 1.3 });
  for (const drone of snapshot.drones || []) subjects.push({ x: drone.x, y: drone.y + 0.55, z: 0, r: 0.65 });
  for (const p of [...(snapshot.rockets || []), ...movingBalls]) subjects.push({ x: p.x, y: p.y, z: p.z, r: 0.4 });
  if (!subjects.length) return null;
  const middle = axis => (Math.min(...subjects.map(p => p[axis] - p.r)) + Math.max(...subjects.map(p => p[axis] + p.r))) / 2;
  const lx = middle('x'), ly = middle('y'), lz = middle('z');
  const radius = Math.max(...subjects.map(p => Math.hypot(p.x - lx, p.y - ly, p.z - lz) + p.r));
  const narrow = Math.min(1, Math.sqrt(3) * aspect) * 0.62;
  const back = Math.max(4, radius * Math.hypot(1, 1 / narrow));
  return { x: lx, y: ly + 0.6 * back, z: lz - 0.8 * back, lx, ly, lz };
}

// A sight: { x, y, z } its middle, r how big it is (metres), and if it moves, at() → { x, y, z } | null where it is now.
// roof: how high the tower stands. planet: the planet's radius. Back comes
// { seconds, keys, at(t) }, where at() gives { x, y, z } and what to look at
// { lx, ly, lz }, for t in seconds (any t: it goes round).
export function flyover(roof = 33, { sights = [], planet = 140 } = {}) {
  const keys = []; // [x, y, z, look ('ahead' | [x, y, z] | () => [x, y, z]), metres a second on the way here]
  const mid = roof * 0.55, towerLook = [TOWER.x, mid, TOWER.z];
  // A leg from the last place to (x, z) that would pass through the tower below its roof goes by the corner on its nearer side.
  const reach = (x, y, z, look, speed) => {
    const last = keys[keys.length - 1];
    if (last) {
      for (const u of [0.2, 0.35, 0.5, 0.65, 0.8]) {
        const mx = last[0] + (x - last[0]) * u, mz = last[2] + (z - last[2]) * u, my = last[1] + (y - last[1]) * u;
        if (solidAt(mx, my, mz, roof)) {
          // Out along the side of the leg its middle already lies on, well clear of the corner.
          const dx = x - last[0], dz = z - last[2], len = Math.hypot(dx, dz) || 1, side = (-dz * mx + dx * mz) >= 0 ? 1 : -1;
          keys.push([mx + ((-dz * side) / len) * (TOWER_HALF + 9), (last[1] + y) / 2, mz + ((dx * side) / len) * (TOWER_HALF + 9), look, speed]);
          break;
        }
      }
    }
    keys.push([x, y, z, look, speed]);
  };
  // 1. The climb: three quarters of a turn, 24 m out widening to 30.
  for (let k = 0; k <= 6; k++) {
    const s = k / 6, a = -Math.PI / 2 + s * Math.PI * 1.5, r = 24 + 6 * s;
    keys.push([TOWER.x + Math.cos(a) * r, 5 + (roof + 9 - 5) * s * s * (3 - 2 * s), TOWER.z + Math.sin(a) * r, [TOWER.x, mid * (0.5 + 0.5 * s), TOWER.z], 7]);
  }
  // 2. The pull-out: away and up until the whole ball is under the eye, then a third of the way round it.
  const far = Math.max(90, planet * 3.4), high = Math.max(108, planet * 2.2), ball = [0, -planet * 0.7, 0];
  const out = Math.atan2(keys[keys.length - 1][2], keys[keys.length - 1][0]);
  keys.push([Math.cos(out) * far * 0.45, roof + 30, Math.sin(out) * far * 0.45, towerLook, 16]);
  for (let k = 0; k <= 3; k++) {
    const a = out + (k / 3) * (Math.PI * 0.7);
    keys.push([Math.cos(a) * far, high - 10 * k, Math.sin(a) * far, ball, 22]);
  }
  // 3. The sights: nearest first from wherever the eye is, a part-turn round each.
  const todo = (sights.length ? sights : [
    { x: 0, y: 3, z: -5, r: 3 }, { x: 0, y: 2, z: -30, r: 6 }, { x: 34, y: 6, z: -14, r: 9 }, { x: -34, y: 6, z: -14, r: 9 }, { x: 0, y: 4, z: -52, r: 8 },
  ]).filter((s) => s && [s.x, s.y, s.z].every(Number.isFinite)).slice(0, 16);
  let from = keys[keys.length - 1];
  while (todo.length) {
    let best = 0;
    for (let i = 1; i < todo.length; i++)
      if (Math.hypot(todo[i].x - from[0], todo[i].z - from[2]) < Math.hypot(todo[best].x - from[0], todo[best].z - from[2])) best = i;
    const [s] = todo.splice(best, 1);
    const r = Math.max(3.5, Math.min(28, (s.r || 1) * 2.2 + 3)), y = Math.max(1.8, s.y + Math.max(0.6, (s.r || 1) * 0.5));
    const still = [s.x, s.y, s.z], look = s.at ? () => { const p = s.at(); return p ? [p.x, p.y, p.z] : still; } : still;
    // Come in on the side it is reached from, and turn about it the way that leads on from there.
    const a0 = Math.atan2(from[2] - s.z, from[0] - s.x), turn = todo.length % 2 ? 1 : -1;
    for (const [k, da] of [0, 0.9, 1.8].entries()) {
      const a = a0 + da * turn, x = s.x + Math.cos(a) * r, z = s.z + Math.sin(a) * r;
      // (Never inside the tower: a sight that stands in or against it is looked at only from its open side.)
      if (solidAt(x, y, z, roof)) continue;
      reach(x, y + 0.5 * k, z, look, k ? Math.max(2.5, r * 0.7) : 11);
    }
    // (One wholly inside, a screen on the hall's wall: from before the hall's front, through the glass.)
    if (keys[keys.length - 1] === from) reach(s.x * 0.8, Math.min(y, 4), -r - 1, look, 11);
    from = keys[keys.length - 1];
  }
  // 4. Back to the foot of the climb.
  reach(TOWER.x + 6, 6, TOWER.z - 30, [TOWER.x, mid * 0.5, TOWER.z], 8);
  // When each is reached: the way there, at the speed asked.
  const n = keys.length, when = [0];
  for (let i = 1; i <= n; i++) {
    const a = keys[i - 1], b = keys[i % n];
    when.push(when[i - 1] + Math.max(1.5, Math.hypot(b[0] - a[0], b[1] - a[1], b[2] - a[2]) / b[4]));
  }
  const seconds = when[n];
  const key = (i) => keys[((i % n) + n) % n];
  // The curve between two places, by the clock: each place has the velocity that carries its neighbours' places into one another in the time between them (so a short leg beside a long one is not flung through), and the leg between is the smooth one with those ends.
  const span = (i) => when[(((i % n) + n) % n) + 1] - when[((i % n) + n) % n];
  const velocity = (i, c) => (key(i + 1)[c] - key(i - 1)[c]) / (span(i - 1) + span(i));
  const place = (t) => {
    const s = ((t % seconds) + seconds) % seconds;
    let i = 0;
    while (i < n - 1 && when[i + 1] <= s) i++;
    const T = when[i + 1] - when[i], u = (s - when[i]) / T, u2 = u * u, u3 = u2 * u;
    const at = (c) => (2 * u3 - 3 * u2 + 1) * key(i)[c] + (u3 - 2 * u2 + u) * T * velocity(i, c) + (-2 * u3 + 3 * u2) * key(i + 1)[c] + (u3 - u2) * T * velocity(i + 1, c);
    return { i, u, x: at(0), y: Math.max(1.6, at(1)), z: at(2) };
  };
  const looked = (k, from, t) => {
    if (k[3] === 'ahead') { const on = place(t + 1.2); return [on.x, on.y - 0.6, on.z]; }
    return typeof k[3] === 'function' ? k[3]() : k[3];
  };
  return {
    seconds,
    keys: n,
    at(t) {
      const p = place(t), a = looked(key(p.i), p, t), b = looked(key(p.i + 1), p, t), e = p.u * p.u * (3 - 2 * p.u);
      return { x: p.x, y: p.y, z: p.z, lx: a[0] + (b[0] - a[0]) * e, ly: a[1] + (b[1] - a[1]) * e, lz: a[2] + (b[2] - a[2]) * e };
    },
  };
}
