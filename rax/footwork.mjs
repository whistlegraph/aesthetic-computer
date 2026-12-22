import { endWings, flap, flutter, glide, wingAir } from './wings.mjs';
import { clearSpin } from './spin.mjs';

// Fixed-step state travels with the player so fresh inputs, late packets and
// reconciliation all run the same landing windows and movement impulses.
export const FOOTWORK = Object.freeze({
  landingWindow: 14, jumpBuffer: 5, slideSpeed: 6.5, slideTicks: 33,
  dashTicks: 15, dashSpeed: 18, dashLift: 5.5, airLift: 10,
  wallSpeed: 4, wallTicks: 27, backflipTicks: 51, tuckedTurnTicks: 30,
  shortTurnTicks: 12, // Leave a late flip time to meet the floor while still turning.
  selfLift: 5.2, selfKick: 4, // A half-metre hop, with a kick away from a wall or ceiling.
  layoutSlow: 1.8, // 🤸 Let go of crouch mid-flip: the body opens out straight (a layout) and, opened, turns this much slower, as an open body does; a direction held as it opens twists it once round its own length
  layoutHold: 8, // (tucked at least this many ticks before letting go: a quick tap of crouch is the tucked flip it always was)
  gainerSpeed: 3, // (a backflip thrown while still going forward this fast, m/s along the facing, is a gainer)
  hopChain: 1, // 🦘 How many landing jumps chain: 1 is a plain jump every time; 3 brings the double and the triple back (off for now, 2026-12-06, @jeffrey: "get rid of the double jump triple jump tricks for now").
});

const isFlip = name => name === 'backflip' || name === 'frontflip' || name === 'sideflip';
const flipName = p => (p.footTrick === 'backflip' && p.flipGainer ? 'gainer' : p.footTrick); // (a backflip going forwards is a gainer)
const opened = p => (!p.flipOpen ? '' : p.flipOpen.twist ? ' full twist' : ' layout'); // (said after the flip's name)

function endPose(p) {
  delete p.flipBop;
  delete p.flipSeries;
  delete p.flipSide;
  delete p.flipAngle;
  delete p.flipHeading;
  delete p.flipTicks;
  delete p.flipOpen;
  delete p.flipGainer;
  delete p.footTrick;
  delete p.footFrames;
  delete p.footStartSeq;
}

function startPose(p, name, cmd) {
  p.footTrick = name;
  p.footFrames = 0;
  // Landings can complete while the seat is coasting without new commands.
  p.footStartSeq = cmd.seq ?? (p.footAward?.seq ?? 0) + 1;
}

function finishPose(p, name = p.footTrick) {
  if (p.footTrick) p.footAward = { name, seq: p.footStartSeq ?? (p.footAward?.seq ?? 0) + 1 };
  endPose(p);
}

function endChain(p) {
  delete p.hopChain;
  delete p.hopWindow;
}

// 🛹🦋 Wings on a skateboard (2026-12-13, @jeffrey: "make sure the butterfly wings are compatible with the skateboard and don't disappear"): off the ground on a board the bag flies as it does on foot. Jump pressed in the air flaps, held while falling glides. Not in a bowl air, which is the board's own arc (skateboard.mjs pipe): jump there first lets the body out of it.
export function boardWings(p, cmd, cfg) {
  const held = !!((cmd.buttons || 0) & 1), jump = cmd.jumpPressed ?? (held && !p.wingHeld);
  if (!cmd.noInput) { if (held) p.wingHeld = true; else delete p.wingHeld; }
  delete p.glide;
  if (p.onGround || !(p.wings > 0) || p.monowheel?.pipe) return endWings(p);
  if (jump) flap(p, cfg);
  wingAir(p, cfg);
  if (held && p.vy < 0) glide(p, cfg);
  flutter(p, cfg, held, jump);
}
export function clearFootwork(p, wings = false) {
  endPose(p);
  endChain(p);
  delete p.footButtons;
  delete p.dashHeld;
  delete p.dashTap;
  delete p.airJump;
  delete p.footBuffer;
  delete p.wallSpent;
  delete p.footAward;
  clearSpin(p);
  if (!wings) { endWings(p); delete p.wingHeld; }
  return p;
}

// A wall beside the shoulder, with forward velocity and input along its
// tangent. Exclude poles, ledges, ceilings and faces touched only at a corner.
function runningWall(p, cfg, cmd) {
  if (!(cmd.fwd > .35)) return null;
  const yaw = (cmd.yaw ?? p.yaw) * Math.PI / 180;
  const forwardX = Math.sin(yaw), forwardZ = Math.cos(yaw);
  const near = cfg.playerRadius + .15, feet = p.y - cfg.eyeHeight;
  for (const b of cfg.obstacles) {
    if (b.type !== 'box' || b.water || b.slab || b.yMax < feet + .85 || b.yMin > p.y - .3) continue;
    let x = 0, z = 0;
    if (p.z >= b.zMin && p.z <= b.zMax) {
      if (p.x >= b.xMax && p.x - b.xMax <= near) x = 1;
      else if (p.x <= b.xMin && b.xMin - p.x <= near) x = -1;
    }
    if (!x && p.x >= b.xMin && p.x <= b.xMax) {
      if (p.z >= b.zMax && p.z - b.zMax <= near) z = 1;
      else if (p.z <= b.zMin && b.zMin - p.z <= near) z = -1;
    }
    if (!(x || z) || Math.abs(forwardX * x + forwardZ * z) > .60) continue;
    const tangentSpeed = (p.vz * x - p.vx * z) * (forwardZ * x - forwardX * z);
    if (tangentSpeed >= FOOTWORK.wallSpeed) return { x, z };
  }
  return null;
}

// 🧱 A wall at the shoulder, whichever way the body faces or moves: for the HUD's "along the wall" hint (trick-hud.mjs), never for physics.
export function wallBeside(p, obstacles, radius) {
  const near = radius + .35, feet = p.y - 1.6;
  for (const b of obstacles || []) {
    if (b.type !== 'box' || b.water || b.slab || b.yMax < feet + .85 || b.yMin > p.y - .3) continue;
    const dx = Math.max(b.xMin - p.x, 0, p.x - b.xMax), dz = Math.max(b.zMin - p.z, 0, p.z - b.zMax);
    if ((dx === 0) !== (dz === 0) && Math.max(dx, dz) <= near) return true;
  }
  return false;
}

// Track direction edges even when dodging is disabled. Missing commands
// age the tap window without releasing held directions.
function dashDirection(p, cmd, eligible) {
  const held = p.dashHeld || 0;
  const down = (value, bit) => value >= ((held & bit) ? .3 : .65) ? bit : 0;
  const keys = cmd.noInput ? held :
    down(cmd.fwd, 1) | down(-cmd.fwd, 2) | down(cmd.right, 4) | down(-cmd.right, 8);
  if (keys) p.dashHeld = keys;
  else delete p.dashHeld;

  const press = keys & ~held, tap = p.dashTap;
  delete p.dashTap;
  if (!eligible) return 0;
  // L3 and double-taps use the same grounded launch. Only the direction
  // comes from the pad. A diagonal never adds speed.
  if (cmd.dashPressed && !cmd.noInput) {
    const length = Math.hypot(cmd.fwd, cmd.right);
    if (length > 0) return { forward: cmd.fwd / length, right: cmd.right / length };
  }
  if (press) {
    if (press === tap?.dir) return {
      forward: press === 1 ? 1 : press === 2 ? -1 : 0,
      right: press === 4 ? 1 : press === 8 ? -1 : 0,
    };
    if (!(press & (press - 1))) p.dashTap = { dir: press, left: FOOTWORK.dashTicks };
  } else if (tap?.left > 1) p.dashTap = { dir: tap.dir, left: tap.left - 1 };
  return 0;
}

function dash(p, cmd, cfg, dir) {
  const yaw = (cmd.yaw ?? p.yaw) * Math.PI / 180;
  const { forward, right } = dir;
  p.vx = FOOTWORK.dashSpeed * (forward * Math.sin(yaw) - right * Math.cos(yaw));
  p.vz = FOOTWORK.dashSpeed * (forward * Math.cos(yaw) + right * Math.sin(yaw));
  cfg.jumpVelocity = FOOTWORK.dashLift;
  p.footAward = { name: 'side dash', seq: cmd.seq ?? (p.footAward?.seq ?? 0) + 1 };
}

// p and cfg belong to this invocation of world.move. Apply impulses before
// pmove so horizontal sweeps, gravity and ceilings process every boost.
export function prepareFootwork(p, cmd, cfg, dt, swimming = false) {
  const buttons = cmd.buttons || 0, grounded = p.onGround;
  const jump = cmd.jumpPressed ?? !!((buttons & 1) && !(p.footButtons & 1));
  const crouch = !!(buttons & 2);
  const crouchStart = crouch && !(p.footButtons & 2);
  const crouchEnd = !crouch && !!(p.footButtons & 2) && !cmd.noInput;
  if (!cmd.noInput) {
    if (buttons) p.footButtons = buttons;
    else delete p.footButtons;
  }
  const mobile = !swimming && !cmd.rag && !cmd.bike && !p.limp && !p.prone &&
    !p.layout && !p.balloon && !p.skyEntry && !p.trampoline && !p.trampolineBeat;
  const dir = dashDirection(p, cmd, mobile && grounded && !crouch && !p.footTrick && !jump && !p.footBuffer);
  // True until the second press, false once spent. Other moves and landings
  // clear the field so a cancelled jump never sounds like a double jump.
  if (!mobile || grounded || p.wings > 0) delete p.airJump;
  if (p.footTrick) p.footFrames++;
  delete p.glide;
  if (swimming) {
    if (!isFlip(p.footTrick)) endPose(p);
    endChain(p);
    delete p.footBuffer;
    delete p.wallSpent;
    delete p.wingHeld;
    endWings(p);
  }
  const speed = Math.hypot(p.vx, p.vz);
  const running = Math.hypot(cmd.fwd || 0, cmd.right || 0) > .35;

  if (p.footTrick === 'slide') {
    if (!grounded || !crouch || jump || speed < 2.6 || p.footFrames >= FOOTWORK.slideTicks) {
      if (p.footFrames >= 6) finishPose(p);
      else endPose(p);
    }
  } else if (grounded && crouchStart && !jump && running && speed >= FOOTWORK.slideSpeed) {
    startPose(p, 'slide', cmd);
    endChain(p);
  }
  if (p.footTrick === 'slide') {
    cfg.groundFriction = 1.6;
    cfg.groundAccel = 0;
  }

  if (!swimming && !grounded && !crouch && (!p.wallSpent || p.footTrick === 'wall run') && speed >= FOOTWORK.wallSpeed) {
    const wall = runningWall(p, cfg, cmd);
    if (wall && !['backflip', 'frontflip', 'sideflip', 'triple jump'].includes(p.footTrick)) {
      if (p.footTrick !== 'wall run') {
        delete p.airJump;
        startPose(p, 'wall run', cmd);
        p.wallSpent = true;
        endChain(p);
      } else if (jump) {
        p.vx += wall.x * 7;
        p.vz += wall.z * 7;
        p.vy = 9;
        delete p.footBuffer;
        startPose(p, 'wall jump', cmd);
        return buttons;
      }
      if (p.footFrames < FOOTWORK.wallTicks) {
        p.vy = Math.max(-.9, Math.min(3.5, p.vy));
        cfg.gravity *= .28;
        return buttons;
      }
    }
  }
  if (p.footTrick === 'wall run') {
    if (p.footFrames >= 6) finishPose(p);
    else endPose(p);
  }
  if (!grounded) {
    const turning = isFlip(p.footTrick);
    const turnDone = turning && p.footFrames >= (p.flipTicks || FOOTWORK.backflipTicks);
    const forward = cmd.fwd || 0, side = cmd.right || 0;
    const directed = Math.hypot(forward, side) > .25;
    // Water has no ballistic landing deadline. Keep the same turn and release timing.
    const flightLeft = () => {
      if (swimming) return Infinity;
      const height = Math.max(0, p.y - cfg.eyeHeight - cfg.groundY);
      return Math.floor((p.vy + Math.sqrt(p.vy * p.vy + 2 * cfg.gravity * height)) / cfg.gravity / dt) - 1;
    };
    // 🤸 Tucked and turning, crouch let go: the body opens into a layout. Opened, it turns slower (the rest of
    // the turn stretched, never past the water or the ground), and with a direction held it twists once round
    // its own length on the way: a layout, a full twist; thrown backwards while going forwards, a gainer.
    if (turning && !turnDone && crouchEnd && !p.flipOpen && !p.layout && p.footFrames >= FOOTWORK.layoutHold) {
      const flight = flightLeft();
      const ticks = p.flipTicks || FOOTWORK.backflipTicks, left = ticks - p.footFrames;
      const stretched = Math.max(left, Math.min(flight - 1, Math.round(left * FOOTWORK.layoutSlow)));
      p.flipOpen = { at: p.footFrames, t0: p.footFrames / ticks, twist: directed ? Math.sign(side) || 1 : 0 };
      p.flipTicks = p.footFrames + stretched;
    }
    if (crouch && directed && !p.layout && !cmd.noInput && (!turning || turnDone)) {
      const remaining = flightLeft();
      // Keep the existing short tuck on ordinary jumps. A second turn needs a full
      // rotation's worth of flight, so holding tuck near touchdown cannot farm flips.
      if (!turning || remaining >= FOOTWORK.tuckedTurnTicks) {
        if (turning) {
          const prior = p.flipSeries;
          p.flipSeries = { count: (prior?.count || 0) + 1,
            kind: prior && prior.kind !== flipName(p) ? 'flip' : flipName(p) };
        }
        const sideways = Math.abs(side) > Math.abs(forward);
        delete p.flipBop;
        startPose(p, sideways ? 'sideflip' : forward > 0 ? 'frontflip' : 'backflip', cmd);
        p.flipAngle = Math.atan2(side, forward);
        p.flipHeading = (cmd.yaw ?? p.yaw) * Math.PI / 180 - p.flipAngle;
        if (sideways) p.flipSide = Math.sign(side); else delete p.flipSide;
        p.flipTicks = Math.max(FOOTWORK.shortTurnTicks, Math.min(FOOTWORK.tuckedTurnTicks, remaining));
        delete p.flipOpen;
        const along = p.vx * Math.sin(p.flipHeading + p.flipAngle) + p.vz * Math.cos(p.flipHeading + p.flipAngle);
        if (p.footTrick === 'backflip' && along >= FOOTWORK.gainerSpeed) p.flipGainer = true; else delete p.flipGainer;
        endChain(p);
      }
    }
    if (swimming) {
      // Without a landing, the first completed turn that doesn't link ends the series.
      if (turnDone && !(crouch && directed) && !cmd.noInput) finishLanding(p);
      return buttons;
    }
    // 🦋 Wearing wings (wings.mjs): jump pressed in the air flaps, held while falling glides. A wall run's kick comes first, above.
    const flapped = jump && flap(p, cfg), held = !!(buttons & 1) && !crouch;
    wingAir(p, cfg);
    if (p.wings > 0 && held && p.vy < 0) glide(p, cfg);
    flutter(p, cfg, held, jump);
    // Reset a fall to full lift. Preserve any faster rise from a step jump.
    if (jump && p.airJump) {
      p.vy = Math.max(p.vy, FOOTWORK.airLift);
      p.airJump = false;
      delete p.footBuffer;
    }
    if (jump && p.vy < 0 && !flapped) p.footBuffer = FOOTWORK.jumpBuffer;
    else if (p.footBuffer && !--p.footBuffer) delete p.footBuffer;
    return buttons;
  }
  delete p.wallSpent;
  endWings(p);
  if (dir) dash(p, cmd, cfg, dir);
  if (dir || jump || p.footBuffer) {
    if (mobile && !(p.wings > 0)) p.airJump = true;
    delete p.footBuffer;
    if (running && !crouch) {
      p.hopChain = p.hopWindow > 0 && p.hopChain < FOOTWORK.hopChain ? p.hopChain + 1 : 1;
      delete p.hopWindow;
      if (p.hopChain >= 2) {
        cfg.jumpVelocity += p.hopChain === 2 ? 1.7 : 4;
        startPose(p, p.hopChain === 2 ? 'double jump' : 'triple jump', cmd);
      }
    } else endChain(p);
    return buttons | 1;
  }
  if (p.hopWindow && !--p.hopWindow) endChain(p);
  return buttons & ~1;
}

export function canSelfBop(p) {
  return !p.flipBop && isFlip(p.footTrick) && p.footFrames > 0 &&
    p.footFrames < (p.flipTicks || FOOTWORK.backflipTicks) && !p.skyEntry &&
    !p.balloon && !p.layout && !p.swimming && !p.trampoline && !p.trampolineBeat;
}

// Keep turning through the rebound. Contact can last several steps and even
// touch two faces in a corner, but the same turn earns only one self bop.
export function selfBop(p, surface, nx = 0, nz = 0) {
  if (!canSelfBop(p)) return;
  p.flipBop = surface;
  p.footAward = {name: 'self bop', seq: p.footStartSeq ?? (p.footAward?.seq ?? 0) + 1};
  p.vx += nx * FOOTWORK.selfKick;
  p.vz += nz * FOOTWORK.selfKick;
  p.vy = surface === 'ceiling' ? -FOOTWORK.selfKick : Math.max(p.vy, FOOTWORK.selfLift);
  p.onGround = false;
}

// Land only after the rest of world.move has resolved platforms and ceilings.
export function landFootwork(p, prevGround, seq) {
  if (p.onGround) delete p.airJump;
  if (!p.onGround || prevGround) return;
  if (p.hopChain && p.hopChain < FOOTWORK.hopChain) p.hopWindow = FOOTWORK.landingWindow;
  else endChain(p);
  // The impact already named a single trick. A linked run still gets its
  // own landing sequence so the announcer can rank the completed turns.
  if (p.flipBop && !p.flipSeries) endPose(p);
  else {
    if (p.flipBop) p.footStartSeq = seq ?? (p.footAward?.seq ?? 0) + 1;
    finishLanding(p);
  }
  delete p.wallSpent;
  endWings(p);
}

function finishLanding(p) {
  if (p.flipSeries) {
    const complete = p.footFrames >= (p.flipTicks || FOOTWORK.backflipTicks) - 1;
    const count = p.flipSeries.count + Number(complete);
    const kind = (complete && p.flipSeries.kind !== flipName(p) ? 'flip' : p.flipSeries.kind) + opened(p);
    const prefix = ['', '', 'double ', 'triple '][count] ?? (count + '× ');
    finishPose(p, prefix + kind);
  } else if (p.footTrick === 'backflip' && p.footFrames < (p.flipTicks || FOOTWORK.backflipTicks) - 4) endPose(p);
  else if (isFlip(p.footTrick)) finishPose(p, flipName(p) + opened(p));
  else if (p.footTrick) finishPose(p);
}
