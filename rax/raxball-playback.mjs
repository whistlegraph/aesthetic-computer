import { bowlAt, kickBall } from './ball.mjs';
import { HZ } from './world.mjs';

const playing = b => b?.panels?.scheme === 'soccer' && b.panels.phase === 'play';
const axes = ['x','y','z'];
const stale = 800;

// The packet sequence orders both delivery routes. The room tick also
// knows the measured link delay and runs on the hatch's clock.
function ageOf(b, now, tick) {
  const room = tick != null && b.roomTick != null ? (tick-b.roomTick)/HZ : 0;
  let elapsed = (now-b.at)/1000;
  // On long links keep the first 50 ms of a strike at full speed, then
  // spread the preview over the wait rather than freezing at the cap.
  if (b.preview) elapsed -= Math.min(b.preview, .4*Math.max(0,elapsed-.05));
  return Math.min(.25, Math.max(0, elapsed, room));
}

// The hatch, possession and points only ever come from the room. A local
// collision borrows the shared physics until the round trip completes.
export class BowlPlayback {
  reset() {
    this.pending = this.last = this.lead = this.strike = null;
    this.quietUntil = 0;
  }

  // The ball runs after the room applies movement. Until the room has
  // processed this particular footstep, a stationary ball is not a miss.
  // Keep the first acknowledgement even as later snapshots arrive.
  acknowledge(seq,tick) {
    const shot=this.pending;
    if (shot && seq>=shot.seq) shot.processedAt ??= tick;
  }

  // A local foot can start the same pass a network hop before the room.
  // Pay back that time along the ball's actual path, at most 40% of its
  // speed. A fixed spatial blend can pull a hard shot back through a foot.
  flightAge(b, now, tick) {
    const lead=this.lead;
    if (!lead || !b.panels) return ageOf(b,now,tick);
    // requestAnimationFrame stamps the start of a frame. The kick may
    // have arrived between that stamp and this draw, even in a batch.
    if (now<lead.at) { now=lead.at; tick=lead.tick; }
    const extra = Math.max(0,lead.seconds-(now-lead.at)*.0004);
    return Math.min(.25, ageOf(b,now,tick) + extra);
  }

  // Remember one-tick hits even if several more samples arrive before paint.
  // Returning false silences a confirmation of a kick we already heard.
  receive(previous, b, now, tick, seat) {
    if (!playing(b) || previous?.panels?.startedAt !== b.panels.startedAt) this.reset();
    if (!playing(b)) return true;
    const old = previous?.panels?.startedAt === b.panels.startedAt && previous?.contacts;
    const keep = h => h && tick-h.tick >= -2 && tick-h.tick < .6*HZ ? h : null;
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
      : echo ? shot.hit : {tick,x:b.x,y:b.y,z:b.z};
    const target = bop ? {tick,target:bop.target} : keep(old?.bop);
    if (kick || target) b.contacts = {kick,bop:target};
    if (cue === 'kick') {
      this.strike = {tick:b.roomTick,seat:lastTouch};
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
    if (cue==='kick' || expired || miss) this.pending=null;
    if (cue === 'kick' && lastTouch === seat) this.quietUntil = now + 150;
    return !echo && !follow;
  }

  // Called on the local movement steps, including catch-up steps between
  // two renders. Never apply a preview to an old image of the room.
  touch(b, player, seat, now, tick, rtt = 0, seq) {
    if (!playing(b) || seat < 0 || !player?.alive || now-b.at > stale ||
        now < this.quietUntil || this.pending) return;
    const age = this.flightAge(b,now,tick);
    const flight = bowlAt(b,age);
    if (!kickBall(flight,player,0,0,true)) return;
    // A lost datagram can put the ordered copy well behind the ping.
    // Bound travel at 250 ms, then hold that position until fresh evidence.
    const preview = Math.min(.15,Math.max(0,rtt/2000-.05));
    this.quietUntil = now + 110;
    this.lead = null;
    this.pending = {
      seat, seq,
      hit:{tick,x:flight.x,y:flight.y,z:flight.z},
      source:{...flight, at:now, wash:(b.wash || 0)+age, preview},
    };
    return flight;
  }

  frame(b, now, tick) {
    if (!playing(b)) return {...b, shownTick:tick};
    const shot = this.pending;
    const source = shot?.source || b;
    const position = bowlAt(source,this.flightAge(source,now,tick));
    const last = this.last;
    const offset = {x:0,y:0,z:0};
    if (last && now >= last.at && now-last.at < 180 && (!shot || last.source === source)) {
      // Compare the two paths at the *same* instant. Easing the position
      // itself would add a permanent lag on every pass.
      const previous = source === last.source ? position : bowlAt(last.source,this.flightAge(last.source,now,tick));
      const decay = Math.exp(-(now-last.at)/38);
      for (const k of axes) offset[k] = (last.offset[k]+previous[k]-position[k])*decay;
      if (Math.hypot(offset.x,offset.y,offset.z)>3) offset.x = offset.y = offset.z = 0;
      for (const k of axes) position[k] += offset[k];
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
    this.last = {at:now,source,offset,position};
    const contacts = shot ? {...b.contacts, kick:shot.hit} : b.contacts;
    return {...b, ...position, shownTick:tick, contacts};
  }
}

// The bowl sends an explicit change of phase or balls-away. Keep its last
// good picture over a stall. Dispenser balls still have their normal expiry.
export const visibleBall = (b, now) => !!b.panels || now-b.at < 4000;
