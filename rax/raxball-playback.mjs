import { bowlAt, bowlHorizon, kickBall } from './ball.mjs';
import { HZ } from './world.mjs';

const playing = b => b?.panels?.scheme === 'soccer' && b.panels.phase === 'play';
const moving = b => b.vx*b.vx + b.vy*b.vy + b.vz*b.vz > .25;
const axes = ['x','y','z'];
const stale = 800;
const withinFlight = (b,t) => Math.max(0,Math.min(bowlHorizon(b),t));

// A motion update may pass older positions, never a missing kick, call,
// serve or goal. BallClock still rejects duplicates on either transport.
export const canPlayFlight = (previous, flight, after) =>
  playing(previous) && playing(flight) && previous.panels.startedAt === flight.panels.startedAt &&
  Number.isSafeInteger(after) && after <= previous.tick;

// The packet sequence orders both delivery routes. The room tick also
// knows the measured link delay and runs on the hatch's clock.
function ageOf(b, now, tick) {
  const room = tick != null && b.roomTick != null ? (tick-b.roomTick)/HZ : 0;
  let elapsed = (now-b.at)/1000;
  // On long links keep the first 50 ms of a strike at full speed, then
  // spread the preview over the wait rather than freezing at the cap.
  if (b.preview && elapsed>.05) elapsed = .05 - .2*Math.expm1(-((elapsed-.05)/.2));
  return Math.min(bowlHorizon(b), Math.max(0, elapsed, room));
}

// The hatch, possession and points only ever come from the room. A local
// collision borrows the shared physics until the round trip completes.
export class BowlPlayback {
  constructor(wire) {
    this.wire = wire;
    this.reset();
  }

  watch(wire) {
    if (this.wire !== wire) this.last = this.movingAt = null;
    this.wire = wire;
  }

  reset() {
    this.pending = this.last = this.lead = this.strike = null;
    this.movingAt = null;
    this.quietUntil = 0;
  }

  // The ball runs after the room applies movement. Until the room has
  // processed this particular footstep, a stationary ball is not a miss.
  // Keep the first acknowledgement even as later snapshots arrive.
  acknowledge(seq,tick) {
    const shot=this.pending;
    if (shot && seq>=shot.seq) shot.processedAt ??= tick;
  }

  // Seconds between two samples of one trajectory. A new strike, local
  // preview or first frame after a pause starts a fresh clock.
  sampleStep(b, now) {
    const last = this.last;
    if (!last || now<last.at || now-last.at>=180 || this.strike!==last.strike ||
        !Number.isFinite(b.roomTick) || !Number.isFinite(last.source.roomTick)) return null;
    return (b.roomTick-last.source.roomTick)/HZ;
  }

  // A ping correction can move the room clock by several frames. Follow it
  // gradually in simulation time so a bounce still happens on the bank.
  // Contact prediction and drawing must use the same instant on that path.
  flightTime(b, now, tick, shift = this.sampleStep(b,now)) {
    if (!b.panels) return ageOf(b,now,tick);
    const lead = this.lead;
    // requestAnimationFrame stamps the start of a frame. The kick may
    // have arrived between that stamp and this draw, even in a batch.
    const dt = shift == null ? 0 : (now-this.last.at)/1000;
    if (lead && now<lead.at) { now=lead.at; tick=lead.tick; }
    const extra = lead ? Math.max(0,lead.seconds-(now-lead.at)*.0004) : 0;
    const horizon = bowlHorizon(b);
    const target = Math.min(horizon, ageOf(b,now,tick) + extra);
    if (shift == null) return target;
    // Repay a local kick's head start at up to 40% of its speed. For normal
    // clock jitter limit the rate change to 10% and ease small differences.
    const next = this.last.age + dt - shift;
    const limit = dt * (extra ? .4 : .1);
    const adjust = (target-next) * (extra ? 1 : -Math.expm1(-dt/.1));
    // A newer packet can land ahead of this instant. Keep the signed time
    // for the comparison with the old path. Only draw within the sample.
    return next + Math.max(-limit,Math.min(limit,adjust));
  }

  // Remember one-tick hits even if several more samples arrive before paint.
  // Returning false silences a confirmation of a kick we already heard.
  receive(previous, b, now, tick, seat, fast = false) {
    if (!playing(b) || previous?.panels?.startedAt !== b.panels.startedAt) this.reset();
    if (!playing(b)) return true;
    this.wire?.ballPacket(true, fast, this.movingAt == null ? 0 : now-this.movingAt);
    this.movingAt = moving(b) ? now : null;
    const old = previous?.panels?.startedAt === b.panels.startedAt && previous?.contacts;
    // A new ping may move the room estimate behind a contact received
    // earlier in this batch. Also expire by elapsed local simulation time.
    const keep = h => h && tick-h.tick < .6*HZ && now-h.at < 600 ? h : null;
    const {cue, bop, lastTouch} = b.panels;
    const shot = this.pending;
    const elapsed = shot && now-shot.source.at;
    const expired = elapsed > stale;
    const echo = cue === 'kick' && shot && !expired && lastTouch === shot.seat && seat === shot.seat;
    // A stride replayed in batches can give the ball a second impulse as
    // the runner accelerates. This uses the room's contact clock even if
    // the local flash has already faded by the time the impulse arrives.
    const follow = cue === 'kick' && lastTouch!=null && this.strike?.seat===lastTouch &&
      b.roomTick-this.strike.tick <= .15*HZ;
    const kick = cue !== 'kick' || follow ? keep(old?.kick)
      : echo ? shot.hit : {tick,at:now,x:b.x,y:b.y,z:b.z};
    const target = bop ? {tick,at:now,target:bop.target} : keep(old?.bop);
    if (kick || target) b.contacts = {kick,bop:target};
    if (cue === 'kick') {
      this.strike = {tick:b.roomTick,seat:lastTouch,echo};
      if (!follow) this.lead = null;
    }
    if (echo) {
      const seen = bowlAt(shot.source,ageOf(shot.source,now,tick));
      const age = ageOf(b,now,tick), here = bowlAt(b,age);
      const speed2 = here.vx**2+here.vz**2;
      const ahead = (seen.x-here.x)*here.vx + (seen.z-here.z)*here.vz;
      // Even a confirmation that starts ahead can lose ground on the
      // next ping when the clock adjusts. Track it with zero extra time.
      if (speed2 > 1 && here.vx*seen.vx+here.vz*seen.vz>0) {
        this.lead = {at:now,tick,roomTick:b.roomTick,seconds:Math.min(.18,.25-age,Math.max(0,ahead/speed2))};
      }
    }
    // Over a long stall the foot can still be approaching after the room
    // consumes the first batch. Give it one input batch to finish the stride.
    const grace = elapsed > 250 ? .2*HZ : 0;
    const miss = shot?.processedAt!=null && b.roomTick>=shot.processedAt+grace;
    if (shot && (cue==='kick' || expired || miss)) {
      this.wire?.ballKick(echo ? 'confirmed' : 'rejected',elapsed);
      this.pending=null;
    }
    if (cue === 'kick' && lastTouch === seat) this.quietUntil = now + 150;
    return !echo && !follow;
  }

  // Called on the local movement steps, including catch-up steps between
  // two renders. Never apply a preview to an old image of the room.
  touch(b, player, seat, now, tick, rtt = 0, seq) {
    if (!playing(b) || seat < 0 || !player?.alive || now-b.at > stale ||
        now < this.quietUntil || this.pending) return;
    const age = withinFlight(b,this.flightTime(b,now,tick));
    if (age > .25) return; // extended coasting is only for drawing
    const flight = bowlAt(b,age);
    if (!kickBall(flight,player,0,0,true)) return;
    // A lost datagram can put the ordered copy well behind the ping.
    // Bound travel at 250 ms, then hold that position until fresh evidence.
    const preview = rtt>100;
    this.quietUntil = now + 110;
    this.lead = null;
    this.wire?.ballKick('preview');
    this.pending = {
      seat, seq,
      hit:{tick,at:now,x:flight.x,y:flight.y,z:flight.z},
      source:{...flight, at:now, wash:(b.wash || 0)+age, preview},
    };
    return flight;
  }

  frame(b, now, tick) {
    if (!playing(b)) return {...b, shownTick:tick};
    const shot = this.pending;
    const source = shot?.source || b;
    const last = this.last;
    const dt = last && (now-last.at)/1000;
    const follow = last && dt>=0 && dt<.18 && (!shot || last.source===source);
    const shift = this.sampleStep(source,now);
    const time = this.flightTime(source,now,tick,shift);
    const age = withinFlight(source,time);
    const raw = bowlAt(source,age);
    const position = {...raw};
    const offset = {x:0,y:0,z:0};
    let previous;
    if (follow) {
      // Compare the two paths at the *same* instant. Easing the position
      // itself would add a permanent lag on every pass.
      const cutoff = bowlHorizon(last.source);
      if (source === last.source) previous = raw;
      else if (shift != null && time+shift>cutoff) {
        // A fresh packet advances the limit even when the previous frame
        // sat exactly on it. Compare the full step that the new packet
        // allows, without drawing past the new limit.
        const wash = (last.source.wash || 0)+last.age;
        previous = bowlAt({...last.raw,wash},Math.min(time,bowlHorizon(source))+shift-last.age);
      } else {
        previous = bowlAt(last.source,shift == null ? this.flightTime(last.source,now,tick,null) : time+shift);
      }
      for (const k of axes) offset[k] = last.offset[k]+previous[k]-position[k];
      const gap = Math.hypot(offset.x,offset.y,offset.z);
      let decay = Math.exp(-dt/.038);
      // After a stall, spread a forward catch-up along the same shot.
      // Allow a third of the ball's speed, with faster recovery for a
      // big miss. Leave a steal, turn or rebound free to take effect.
      const {vx,vz} = raw;
      if (gap<3 && (shift != null || this.strike?.echo) && last.raw.vx*vx+last.raw.vz*vz>0 &&
          offset.x*vx+offset.z*vz<0) {
        const rate = Math.max(2, Math.hypot(vx,vz)/3, gap/.1);
        decay = Math.max(decay,1-dt*rate/gap);
      }
      if (gap*decay>3) decay=0;
      for (const k of axes) {
        offset[k] *= decay;
        position[k] += offset[k];
      }
    }
    // A slower confirmed shot can fall short of the preview even at the
    // 250 ms limit. Hold its progress along the new path until it catches
    // up. A real turn or rebound is free to change direction immediately.
    if (last && this.lead && b.roomTick-this.lead.roomTick < .5*HZ) {
      const p=last.position, {vx,vz}=position;
      const speed2=vx*vx+vz*vz;
      const back=(p.x-position.x)*vx+(p.z-position.z)*vz;
      if (speed2>1 && back>0 && p.vx*vx+p.vz*vz>0) {
        position.x+=vx*back/speed2;
        position.z+=vz*back/speed2;
      }
    }
    if (this.wire) {
      let jump = 0, held = false;
      if (follow && dt>0 && dt<=.1 && (last.strike===this.strike || this.strike?.echo)) {
        // Subtract the old path's planned travel, including bounces and
        // the intentional slowdown while a preview gives up its lead.
        const dx=position.x-last.position.x, dy=position.y-last.position.y, dz=position.z-last.position.z;
        jump = Math.hypot(dx-(previous.x-last.raw.x), dy-(previous.y-last.raw.y), dz-(previous.z-last.raw.z));
        held = last.age===bowlHorizon(last.source) && age===bowlHorizon(source) &&
          moving(raw) && Math.hypot(dx,dy,dz)<.1*dt;
      }
      this.wire.ballFrame(moving(source) ? age : 0,held,jump,this.movingAt == null ? 0 : now-this.movingAt);
    }
    this.last = {at:now,source,offset,position,raw,age,strike:this.strike};
    const contacts = shot ? {...b.contacts, kick:shot.hit} : b.contacts;
    return {...b, ...position, shownTick:tick, contacts};
  }
}

// The bowl sends an explicit change of phase or balls-away. Keep its last
// good picture over a stall. Dispenser balls still have their normal expiry.
export const visibleBall = (b, now) => !!b.panels || now-b.at < 4000;
