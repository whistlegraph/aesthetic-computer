import { endWings, flap, flutter, glide, wingAir } from './wings.mjs';

// Fixed-step state travels with the player so fresh inputs, late packets and
// reconciliation all run the same landing windows and movement impulses.
export const FOOTWORK = Object.freeze({
  landingWindow: 14, jumpBuffer: 5, slideSpeed: 6.5, slideTicks: 33,
  wallSpeed: 4, wallTicks: 27, backflipTicks: 51, tuckedTurnTicks: 30,
});

const isFlip = name => name === 'backflip' || name === 'frontflip' || name === 'sideflip';

function endPose(p) {
  delete p.flipSeries;
  delete p.flipSide;
  delete p.flipTicks;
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

export function clearFootwork(p) {
  endPose(p);
  endChain(p);
  delete p.footButtons;
  delete p.footBuffer;
  delete p.wallSpent;
  delete p.footAward;
  endWings(p);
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

// p and cfg belong to this invocation of world.move. Apply impulses before
// pmove so horizontal sweeps, gravity and ceilings process every boost.
export function prepareFootwork(p, cmd, cfg, dt) {
  const buttons = cmd.buttons || 0, grounded = p.onGround;
  const jump = cmd.jumpPressed ?? !!((buttons & 1) && !(p.footButtons & 1));
  const crouch = !!(buttons & 2);
  const crouchStart = crouch && !(p.footButtons & 2);
  if (!cmd.noInput) {
    if (buttons) p.footButtons = buttons;
    else delete p.footButtons;
  }
  if (p.footTrick) p.footFrames++;
  delete p.glide;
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

  if (!grounded && !crouch && (!p.wallSpent || p.footTrick === 'wall run') && speed >= FOOTWORK.wallSpeed) {
    const wall = runningWall(p, cfg, cmd);
    if (wall && !['backflip', 'frontflip', 'sideflip', 'triple jump'].includes(p.footTrick)) {
      if (p.footTrick !== 'wall run') {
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
    const risingBounce = p.vy > cfg.jumpVelocity * 1.5;
    if (crouch && !cmd.noInput && (turning ? turnDone : crouchStart || risingBounce)) {
      const height = Math.max(0, p.y - cfg.eyeHeight - cfg.groundY);
      const seconds = (p.vy + Math.sqrt(p.vy * p.vy + 2 * cfg.gravity * height)) / cfg.gravity;
      const remaining = Math.floor(seconds / dt) - 1;
      // Keep the existing short tuck on ordinary jumps. A second turn needs a full
      // rotation's worth of flight, so holding tuck near touchdown cannot farm flips.
      if (!turning || remaining >= FOOTWORK.tuckedTurnTicks) {
        if (turning) {
          const prior = p.flipSeries;
          p.flipSeries = { count: (prior?.count || 0) + 1,
            kind: prior && prior.kind !== p.footTrick ? 'flip' : p.footTrick };
        }
        const forward = cmd.fwd || 0, side = cmd.right || 0;
        const sideways = Math.abs(side) > .2 && Math.abs(side) > Math.abs(forward);
        startPose(p, sideways ? 'sideflip' : forward > .2 ? 'frontflip' : 'backflip', cmd);
        if (sideways) p.flipSide = Math.sign(side); else delete p.flipSide;
        p.flipTicks = Math.max(6, Math.min(FOOTWORK.tuckedTurnTicks, remaining));
        endChain(p);
      }
    }
    // 🦋 Wearing wings (wings.mjs): jump pressed in the air flaps, held while falling glides. A wall run's kick comes first, above.
    const flapped = jump && flap(p, cfg), held = !!(buttons & 1) && !crouch;
    wingAir(p, cfg);
    if (p.wings > 0 && held && p.vy < 0) glide(p, cfg);
    flutter(p, cfg, held, jump);
    if (jump && p.vy < 0 && !flapped) p.footBuffer = FOOTWORK.jumpBuffer;
    else if (p.footBuffer && !--p.footBuffer) delete p.footBuffer;
    return buttons;
  }
  delete p.wallSpent;
  endWings(p);
  if (jump || p.footBuffer) {
    delete p.footBuffer;
    if (crouch && cmd.fwd < -.45 && !p.sitting) {
      cfg.jumpVelocity = 12.4;
      const yaw = (cmd.yaw ?? p.yaw) * Math.PI / 180;
      p.vx = -Math.sin(yaw) * 6.2;
      p.vz = -Math.cos(yaw) * 6.2;
      endChain(p);
      startPose(p, 'backflip', cmd);
    } else if (crouch && Math.abs(cmd.right ?? 0) > .45 && !p.sitting) {
      // 🤸 A sideflip (2026-12-03, @jeffrey: "maybe now sideflip?"): crouched, a push to one side and a jump: up and over that way, turning over sideways.
      cfg.jumpVelocity = 11.8;
      const yaw = (cmd.yaw ?? p.yaw) * Math.PI / 180, side = Math.sign(cmd.right);
      p.vx = -Math.cos(yaw) * 5.4 * side; // (the body's right is (-cos, sin) of its yaw, as view.mjs direction(yaw - 90))
      p.vz = Math.sin(yaw) * 5.4 * side;
      endChain(p);
      startPose(p, 'sideflip', cmd);
      p.flipSide = side;
    } else if (running && !crouch) {
      p.hopChain = p.hopWindow > 0 && p.hopChain < 3 ? p.hopChain + 1 : 1;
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

// Land only after the rest of world.move has resolved platforms and ceilings.
export function landFootwork(p, prevGround) {
  if (!p.onGround || prevGround) return;
  if (p.hopChain && p.hopChain < 3) p.hopWindow = FOOTWORK.landingWindow;
  else endChain(p);
  if (p.flipSeries) {
    const complete = p.footFrames >= (p.flipTicks || FOOTWORK.backflipTicks) - 1;
    const count = p.flipSeries.count + Number(complete);
    const kind = complete && p.flipSeries.kind !== p.footTrick ? 'flip' : p.flipSeries.kind;
    const prefix = ['', '', 'double ', 'triple '][count] ?? (count + '× ');
    finishPose(p, prefix + kind);
  } else if (p.footTrick === 'backflip' && p.footFrames < (p.flipTicks || FOOTWORK.backflipTicks) - 4) endPose(p);
  else if (p.footTrick) finishPose(p);
  delete p.wallSpent;
  endWings(p);
}
