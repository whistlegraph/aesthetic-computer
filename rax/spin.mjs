// 🌀 The foot spin (2026-12-12, @jeffrey: "left right left right spinning like in oskiewar … so you can spin
// around and see ur rpm … holding both directions should be like ebraking it … can holding duck actually be the ebrake cuz both directions is not possible on analog sticks … ur aim is what controls
// movement direction not … look direction").
//
// A direction tapped twice fast starts a spin that way (2026-12-13, @jeffrey: "can spinning left or right be done not by alternatie but by double dipping / tappng directins?"; it was
// left and right seven times). Every further tap the same way inside the window adds to it, and the other way tapped twice turns it round. It keeps
// turning on its own and slows under friction (slowly in the air). The spin turns the body and its eye, not
// its aim: the legs still go where the aim points, so a direction held mid-spin drifts the body along the aim
// while the room whirls past. Crouch held is the brake, on a stick as on the keys.
//
// 🧭 The stick let go mid-spin and pushed again starts from where the body is looking by then (2026-12-12,
// @jeffrey: "when spinning if you stop moing a direction then pick a new one / can it neutal in the direion
// your spin points in / view points in"): the push is read against the view as it was turned at that moment
// (`spinGesture.frame`, degrees off the aim), and holds that line while it is held, so the body goes straight
// and does not spiral. A direction held from before the spin began is still along the aim. Seen from the
// drone behind (`cmd.outside`: third person), the camera does not turn with the spin, so there a push goes the
// way the drone points: along the aim, as before.
//
// Pure, and its state travels on the body, so the client's prediction and the server run the same spin.
// Angles are degrees (positive yaw turns left, as everywhere in rax); rates are degrees a second.
export const SPIN = Object.freeze({
  flick: .7, release: .27, // the stick out past `flick` is a press; back inside `release` lets it go (bike.mjs)
  // (Not by accident, 2026-12-12, @jeffrey: "can spinm happen way less / extreme": the second tap is inside a quarter second of the first, and the stick is let go between them. It is meant, or it does not happen.)
  window: 15, // ticks from one tap to the next (60 Hz: 0.25 s)
  taps: 2, // how many the same way start it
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
    const again = side === g.last && g.chain > 0;
    g.flicks = again ? (g.flicks || 1) + 1 : 1; // (taps the same way, each inside the window of the last)
    g.last = side;
    g.chain = SPIN.window + 1;
    if (g.flicks >= SPIN.taps) {
      if (p.spinRate && p.spinSide === side) p.spinRate = Math.min(SPIN.top, p.spinRate + SPIN.kick);
      else {
        p.spinRate = SPIN.start;
        p.spinSide = side; // (it turns the way that was tapped)
        p.spinTurn ||= 0;
        delete p.spinSettle;
      }
    }
  }
  g.side = side;
  // 🧭 Which way a push goes: taken from the view when the stick leaves its middle, kept while it is out.
  const out = Math.hypot(cmd.fwd || 0, right || 0) > SPIN.release;
  if (!cmd.noInput) {
    if (!out) { delete g.frame; g.idle = true; }
    else if (g.idle) { delete g.idle; if (p.spinRate && !cmd.outside) g.frame = p.spinTurn || 0; }
  }
  if (g.frame !== undefined && !p.spinRate) { if (p.spinTurn) g.frame = p.spinTurn; else delete g.frame; } // (the spin over, the line comes back onto the aim with the view)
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

// 🧭 A command's stick as the legs are to take it: turned from the view's line (above) on to the aim's.
export function spinStick(p, fwd = 0, right = 0) {
  const turn = p.spinGesture?.frame;
  if (!turn) return { fwd, right };
  const a = turn * Math.PI / 180, c = Math.cos(a), sn = Math.sin(a);
  return { fwd: fwd * c + right * sn, right: right * c - fwd * sn };
}
