// 🌀 The foot spin (2026-12-12, @jeffrey: "left right left right spinning like in oskiewar … so you can spin
// around and see ur rpm … holding both directions should be like ebraking it … can holding duck actually be the ebrake cuz both directions is not possible on analog sticks … ur aim is what controls
// movement direction not … look direction").
//
// Left-right-left fast winds a body up into a spin; every further flick the other way adds to it. It keeps
// turning on its own and slows under friction (slowly in the air). The spin turns the body and its eye, not
// its aim: the legs still go where the aim points, so a direction held mid-spin drifts the body along the aim
// while the room whirls past. Crouch held is the brake, on a stick as on the keys.
//
// Pure, and its state travels on the body, so the client's prediction and the server run the same spin.
// Angles are degrees (positive yaw turns left, as everywhere in rax); rates are degrees a second.
export const SPIN = Object.freeze({
  flick: .7, release: .27, // the stick out past `flick` is a press; back inside `release` lets it go (bike.mjs)
  window: 27, // ticks between one flick and the next in the wind-up (60 Hz: 0.45 s, oskiewar's spinWindowUs)
  start: 504, // the rate it starts at: 84 rpm (oskiewar: spinKick × 1.6)
  kick: 189, // what each further flick adds (spinKick × 0.6)
  top: 1948, // about 325 rpm (spinTop)
  friction: .7, airFriction: .25, // per second, on the ground and off it
  brake: 9, // crouch held: the handbrake
  end: 52, brakeEnd: 360, // slower than this it stops turning and settles
  settle: 7, brakeSettle: 14, // how fast the last part-turn eases back onto the aim (1/s)
  slip: .7, loose: .5, // at speed the feet lose this much of their grip and of their push: the drift
  drift: 900, // (the rate at which the drift is whole)
});

export const spinRpm = (p) => (p?.spinRate || 0) / 6;

export function clearSpin(p) {
  delete p.spinTurn;
  delete p.spinRate;
  delete p.spinSide;
  delete p.spinSettle;
  delete p.spinGesture;
  return p;
}

// `p` and `cfg` belong to this invocation of world.move.
export function stepSpin(p, cmd, cfg, dt) {
  const right = cmd.right;
  if (!p.spinGesture && !p.spinRate && !p.spinTurn && !(Math.abs(right) >= SPIN.flick)) return;
  const g = p.spinGesture = { ...p.spinGesture };
  // A missing command can advance the spin; only a received sample can press or release.
  let side = g.side || 0;
  if (Math.abs(right) >= SPIN.flick) side = Math.sign(right);
  else if (Math.abs(right) <= SPIN.release) side = 0;
  g.chain = Math.max(0, (g.chain || 0) - 1);
  if (side && side !== g.side) {
    const turned = side === -g.last;
    g.flicks = turned && g.chain ? (g.flicks || 1) + 1 : 1;
    g.last = side;
    g.chain = SPIN.window + 1;
    if (p.spinRate) {
      if (turned) p.spinRate = Math.min(SPIN.top, p.spinRate + SPIN.kick);
    } else if (g.flicks >= 3) {
      p.spinRate = SPIN.start;
      p.spinSide = side; // (it turns the way of the last flick)
      p.spinTurn ||= 0;
      delete p.spinSettle;
      g.flicks = 1;
    }
  }
  g.side = side;
  if (p.spinRate) {
    if (!cmd.noInput) g.brake = !!(cmd.buttons & 2);
    const braking = !!g.brake;
    p.spinTurn = ((p.spinTurn || 0) - p.spinSide * p.spinRate * dt) % 360;
    p.spinRate *= Math.exp(-dt * (braking ? SPIN.brake : p.onGround ? SPIN.friction : SPIN.airFriction));
    if (p.spinRate < (braking ? SPIN.brakeEnd : SPIN.end)) {
      // It stops turning; what is left of the turn eases the short way back onto the aim.
      delete p.spinRate;
      delete p.spinSide;
      p.spinTurn = ((p.spinTurn + 540) % 360 + 360) % 360 - 180;
      p.spinSettle = braking ? SPIN.brakeSettle : SPIN.settle;
    } else if (p.onGround) {
      const k = Math.min(1, p.spinRate / SPIN.drift);
      cfg.groundFriction *= 1 - SPIN.slip * k;
      cfg.groundAccel *= 1 - SPIN.loose * k;
    }
  } else if (p.spinTurn) {
    p.spinTurn *= Math.exp(-dt * (p.spinSettle || SPIN.settle));
    if (Math.abs(p.spinTurn) < .5) {
      delete p.spinTurn;
      delete p.spinSettle;
    }
  }
  if (!p.spinRate) delete g.brake;
  if (!side && !g.chain && !p.spinRate && !p.spinTurn) delete p.spinGesture;
}
