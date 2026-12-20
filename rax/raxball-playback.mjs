import { FLIGHT_TICKS, bowlAt, bowlHorizon, kickBall } from './ball.mjs';
import { DT, HZ } from './world.mjs';

const playing = b => b?.panels?.scheme === 'soccer' && b.panels.phase === 'play';
const moving = b => b.vx*b.vx + b.vy*b.vy + b.vz*b.vz > .25;
const axes = ['x','y','z'];
const stale = 800;
const flightInterval = FLIGHT_TICKS * DT;
const blend = .1; // seconds to match the room's kick speed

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
  // A sudden stall can precede the first slow ping. Even on a fast link,
  // ease into the prediction limit with continuous position and speed.
  if (b.cruise && elapsed > b.cruise) {
    const left = bowlHorizon(b) - b.cruise;
    elapsed = b.cruise - left * Math.expm1(-(elapsed-b.cruise)/left);
  }
  return Math.min(bowlHorizon(b), Math.max(0, elapsed, room));
}

// Match the preview's speed at the echo, then return to the room clock.
// A linear change of speed integrates to a quadratic change of position.
// Ease the remaining time difference out with zero slope at both ends.
function leadAt(lead, now) {
  if (!lead) return 0;
  const elapsed = Math.max(0, (now-lead.at)/1000);
  const t = elapsed/lead.duration;
  if (t >= 1) return 0;
  return lead.ramp * Math.max(0,1-elapsed/lead.blend)**2 + lead.seconds * (1-t)**2 * (1+2*t);
}

// Keep a send interval of travel in hand. The first flight slot repeats
// the kick, so spend that interval over two slots. Ease out the last tick
// in case the next packet is late.
function reserveAt(lead, now) {
  if (!lead) return 0;
  const elapsed = Math.max(0,now-lead.packetAt)/1000;
  const left = lead.interval - (lead.retry ? elapsed/2 : elapsed);
  return left > DT ? left : DT*Math.exp(left/DT-1);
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
    this.movingAt = this.missedAt = null;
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
    const extra = leadAt(lead,now);
    const horizon = bowlHorizon(b);
    const target = Math.min(horizon, ageOf(b,now,tick) + extra);
    if (shift == null) return target;
    // Follow the scheduled change in pace. Only clock jitter is limited
    // to 10%, so a new ping cannot restart or reverse the handoff.
    const next = this.last.age + dt - shift + extra - leadAt(lead,this.last.at);
    const limit = dt * .1;
    const adjust = (target-next) * -Math.expm1(-dt/.1);
    // A newer packet can land ahead of this instant. Keep the signed time
    // for the comparison with the old path. Only draw within the sample.
    const time = next + Math.max(-limit,Math.min(limit,adjust));
    if (!lead || this.last.rate == null || dt <= 0) return time;
    // After easing into the prediction limit, regain full speed over a
    // flight interval instead of spending the new packet on one frame.
    const rate = Math.max(1/3,this.last.rate) + dt/flightInterval;
    return Math.min(time,this.last.age-shift + dt*rate);
  }

  // Remember one-tick hits even if several more samples arrive before paint.
  // Returning false silences a confirmation of a kick we already heard.
  receive(previous, b, now, tick, seat, fast = false, repeated = false) {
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
    if (follow) {
      // Keep the same trajectory identity when a later step of the same
      // stride adds speed. Restarting the clock here can lose a whole frame.
      this.strike.tick = b.roomTick;
    } else if (cue === 'kick') {
      this.strike = {tick:b.roomTick,seat:lastTouch,echo};
      this.lead = null;
    }
    const interval = fast ? flightInterval : DT;
    const retry = fast && !repeated && !!echo;
    if (echo) {
      const previewAge = ageOf(shot.source,now,tick);
      const seen = bowlAt(shot.source,previewAge);
      const age = ageOf(b,now,tick), here = bowlAt(b,age);
      const speed2 = here.vx**2+here.vz**2;
      const ahead = (seen.x-here.x)*here.vx + (seen.z-here.z)*here.vz;
      // Match travel along the shot in either direction. A paced preview
      // can already be behind a packet that spent a long time in transit.
      const along = here.vx*seen.vx+here.vz*seen.vz;
      if (speed2 > 1 && along>0) {
        const limit = bowlHorizon(shot.source);
        const pace = Math.min(1,(limit-previewAge)/(limit-shot.source.cruise));
        const rate = Math.max(-.85,Math.min(.7,pace*along/speed2-1));
        // Leave a tick for easing into the retry, or more for a speed-up.
        const margin = Math.max(retry ? interval+DT : interval,interval*(1+rate));
        const start = Math.max(-age,Math.min(.18,bowlHorizon(b)-margin-age,ahead/speed2));
        // When the retry itself confirms the shot, the next slot is free.
        const match = retry ? blend+flightInterval : blend;
        const ramp = -rate*match/2, seconds = start-ramp;
        // Smoothstep peaks at 1.5 times its mean rate. Allow a 40% slowdown
        // when ahead and a 25% catch-up when behind.
        const duration = Math.max(.18,1.5*Math.abs(seconds)/(seconds>0 ? .4 : .25));
        this.lead = {at:now,tick,seconds,ramp,duration,blend:match};
      }
    }
    if (this.lead) {
      this.lead.packetAt = now;
      this.lead.interval = interval;
      this.lead.retry = retry;
    }
    // Over a long stall the foot can still be approaching after the room
    // consumes the first batch. Give it one input batch to finish the stride.
    const grace = elapsed > 250 ? .2*HZ : 0;
    const miss = shot?.processedAt!=null && b.roomTick>=shot.processedAt+grace;
    if (shot && (cue==='kick' || expired || miss)) {
      this.wire?.ballKick(echo ? 'confirmed' : 'rejected',elapsed);
      if (cue !== 'kick' && this.last?.source === shot.source) this.missedAt = this.last.at;
      this.pending=null;
    }
    if (cue === 'kick') this.missedAt = null;
    if (cue === 'kick' && lastTouch === seat) this.quietUntil = now + 150;
    return !echo && !follow;
  }

  canPreview(b, now) {
    return playing(b) && now-b.at <= stale && !this.pending && this.missedAt == null;
  }

  // Called on the local movement steps, including catch-up steps between
  // two renders. Never apply a preview to an old image of the room.
  touch(b, player, seat, now, tick, rtt = 0, seq) {
    if (!this.canPreview(b,now) || seat < 0 || !player?.alive || now < this.quietUntil) return;
    if (player.raxball===false || (b.panels.players && !b.panels.players.includes(seat))) return;
    // Use the pose we would draw at this footstep, including any correction
    // still easing out. Sampling here must not advance the display clock.
    const {age, position:flight} = this.pose(b,now,tick);
    if (age > .25) return; // extended coasting is only for drawing
    if (!kickBall(flight,player,0,0,true)) return;
    // A lost datagram can put the ordered copy well behind the ping.
    // Bound travel at 250 ms. Start pacing earlier on known slow links.
    const cruise = rtt > 100 ? .05 : .1;
    this.quietUntil = now + 110;
    this.lead = null;
    this.wire?.ballKick('preview');
    this.pending = {
      seat, seq,
      hit:{tick,at:now,x:flight.x,y:flight.y,z:flight.z},
      source:{...flight, at:now, wash:(b.wash || 0)+age, cruise},
    };
    return flight;
  }

  pose(b, now, tick) {
    const shot = this.pending;
    const source = shot?.source || b;
    const last = this.last;
    const dt = last && (now-last.at)/1000;
    const follow = last && dt>=0 && dt<.18 && (!shot || last.source===source);
    const shift = this.sampleStep(source,now);
    const time = this.flightTime(source,now,tick,shift);
    const age = Math.max(0,Math.min(bowlHorizon(source)-reserveAt(this.lead,now),time));
    const rate = this.lead && shift!=null && dt>0 ? (age+shift-last.age)/dt : null;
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
      const {vx,vz} = raw;
      const forward = last.raw.vx*vx+last.raw.vz*vz>0;
      const joining = this.lead && forward;
      if (this.missedAt != null && gap>0) {
        // A late denial can leave several metres to return. Turn around
        // over 50 ms and bound the return by a running kick's speed.
        const speed = 15 * Math.min(1,(now-this.missedAt)/50);
        decay = Math.max(decay,1-dt*speed/gap);
      } else if (joining && gap>0) {
        // The confirmed kick can be slower or at an angle. Spend only part
        // of this frame's travel on a correction and carry the rest forward
        // in the offset. Pinning the ball at its last position loses motion.
        const travel = Math.hypot(previous.x-last.raw.x,previous.y-last.raw.y,previous.z-last.raw.z);
        const weight = Math.min(1,Math.max(0,(now-this.lead.at)/1000/blend));
        const correction = Math.min(dt * 4 * weight, .095, travel*.55);
        decay = Math.max(decay,1-correction/gap);
      } else if (gap<3 && shift != null && forward && offset.x*vx+offset.z*vz<0) {
        // Spread ordinary forward catch-up over a few frames after a stall.
        const rate = Math.max(2, Math.hypot(vx,vz)/3, gap/.1);
        decay = Math.max(decay,1-dt*rate/gap);
      }
      if (!joining && this.missedAt == null && gap*decay>3) decay=0;
      for (const k of axes) {
        offset[k] *= decay;
        position[k] += offset[k];
      }
    }
    return {at:now,source,offset,position,raw,age,rate,strike:this.strike,previous};
  }

  frame(b, now, tick) {
    if (!playing(b)) return {...b, shownTick:tick};
    const last = this.last, shot = this.pending;
    const pose = this.pose(b,now,tick);
    const {source,position,raw,age,previous} = pose;
    if (this.wire) {
      let jump = 0, held = false;
      const dt = last && (now-last.at)/1000;
      if (previous && dt>0 && dt<=.1 && (last.strike===this.strike || this.strike?.echo)) {
        // Subtract the old path's planned travel, including bounces and
        // the intentional slowdown while a preview gives up its lead.
        const dx=position.x-last.position.x, dy=position.y-last.position.y, dz=position.z-last.position.z;
        jump = Math.hypot(dx-(previous.x-last.raw.x), dy-(previous.y-last.raw.y), dz-(previous.z-last.raw.z));
        held = last.age===bowlHorizon(last.source) && age===bowlHorizon(source) &&
          moving(raw) && Math.hypot(dx,dy,dz)<.1*dt;
      }
      this.wire.ballFrame(moving(source) ? age : 0,held,jump,this.movingAt == null ? 0 : now-this.movingAt);
    }
    if (this.missedAt != null && Math.hypot(pose.offset.x,pose.offset.y,pose.offset.z)<.01)
      this.missedAt = null;
    this.last = pose;
    const contacts = shot ? {...b.contacts, kick:shot.hit} : b.contacts;
    return {...b, ...position, shownTick:tick, contacts};
  }
}

// The bowl sends an explicit change of phase or balls-away. Keep its last
// good picture over a stall. Dispenser balls still have their normal expiry.
export const visibleBall = (b, now) => !!b.panels || now-b.at < 4000;
