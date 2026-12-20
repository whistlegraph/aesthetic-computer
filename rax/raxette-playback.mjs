import { HZ, SCHEME_LEAD } from './world.mjs';
import { MOVES, SABER_LAG_TICKS, saberMove, saberPress } from './raxette.mjs';

const ms = 1000 / HZ;
const sameFight = (a,b) => a?.startedAt != null && a.kind!=='rocket' && b?.kind!=='rocket' &&
  a.startedAt === b?.startedAt && b.holders?.length===2 &&
  a.holders.every((id,i)=>id===b.holders[i]);

// A datagram can move two blades already on screen. Only a full snapshot
// can hand one out, end a fight, move a body or change either health bar.
export function canPlayDuel(packet, snapshot, seat, seq) {
  return seat>=0 && packet.seat===seat && sameFight(snapshot?.duel,packet.duel) &&
    packet.duel.holders.includes(seat) && Number.isSafeInteger(packet.tick) && packet.tick>snapshot.tick &&
    Number.isSafeInteger(packet.ack) && packet.ack>=0 && packet.ack<=seq &&
    packet.life===snapshot.players[seat]?.life && Array.isArray(packet.blades) &&
    (packet.duel.moves==null || (Array.isArray(packet.duel.moves) && packet.duel.moves.length===2 &&
      packet.duel.moves.every(m=>m==null || (Object.hasOwn(MOVES,m.name) &&
        Number.isSafeInteger(m.at) && m.at>=packet.duel.startedAt && m.at<=packet.tick))));
}

// A saber has a single contact tick. Waiting for the interpolated body
// clock to reach it can hide the whole windup. Run each hand from its
// first sample and keep the local hand on the original input clock.
export class DuelPlayback {
  constructor() { this.reset(); }

  reset(visit=true) {
    this.duel = this.pending = null;
    this.tick = -1;
    if (visit) this.cueId = 0;
    this.moves = [null,null];
    this.presses = [];
  }

  receive(duel,{tick,seat,ack,life,now}) {
    if (duel?.startedAt == null || duel.kind==='rocket' || !duel.holders.includes(seat)) {
      if (this.duel) this.reset(false);
      return;
    }
    if (!sameFight(this.duel,duel) || this.seat!==seat || this.life!==life) this.reset(false);
    if (tick<=this.tick) return false;
    this.tick=tick;
    this.seat=seat;
    this.life=life;
    this.duel=duel;
    const mine=duel.holders.indexOf(seat);
    this.moves=duel.holders.map((_,i)=>{
      const move=duel.moves?.[i], prior=this.moves[i];
      // Ordered snapshots can deliver contact and the end of the swing
      // together. Show the follow-through on the rival's hand for up to
      // 150 ms. A guard, clash, interruption or new move always replaces it.
      const stroke=i!==mine && (move || prior);
      const spec=stroke && MOVES[stroke.name];
      if (spec?.contact) {
        const age=tick-stroke.at;
        if (!move && (age<spec.ticks-1 || (now-prior.began)/ms>=spec.ticks)) return null;
        const same=prior && prior.at===stroke.at && prior.name===stroke.name;
        const shown=Math.max(Math.min(age,spec.contact),age-SABER_LAG_TICKS);
        return {...stroke,began:Math.min(same ? prior.began : now,now-shown*ms)};
      }
      if (!move) return null;
      const same=prior && prior.at===move.at && prior.name===move.name;
      const sample=now-(tick-move.at)*ms;
      if (same) return {...prior,began:Math.min(sample,prior.began)};
      const press=i===mine && this.presses.findLast(p=>move.seq!=null ? move.seq===p.seq :
        p===this.pending && ack>=p.seq && p.name===move.name);
      if (press) press.confirmed=move.at;
      return {...move,began:press ? Math.min(press.began,sample) : sample};
    });
    // A snapshot from before the input cannot reject the local swing.
    // A hit or a clash can interrupt it even before the input gets there.
    const reaction=this.moves[mine];
    if (this.pending && (ack>=this.pending.seq || (reaction && reaction.at>this.pending.after &&
        (reaction.name==='hurt' || reaction.name==='recoil')))) this.pending=null;
    return true;
  }

  predict(p,c,now) {
    if (!this.duel || this.tick<this.duel.startedAt+SCHEME_LEAD || p.seat!==this.seat ||
        p.life!==this.life || !saberPress(p,c)) return;
    const move=this.pending || this.moves[this.duel.holders.indexOf(this.seat)];
    if (move && (now-move.began)/ms < MOVES[move.name].ticks-1e-6) return;
    const name=saberMove(p,c);
    this.pending={name,seq:c.seq,began:now,after:this.tick};
    this.presses.push(this.pending);
    if (this.presses.length>16) this.presses.shift();
    return name;
  }

  // Fast copies and the ordered event list share ids. Never advance the
  // room event cursor here; unrelated events still belong to the snapshot.
  audible(event) {
    if (event.id<=this.cueId) return false;
    this.cueId=event.id;
    return event.type!=='saberMove' || event.seat!==this.seat ||
      !this.presses.some(p=>event.seq!=null ? event.seq===p.seq : event.tick===p.confirmed);
  }

  frame(duel,now) {
    if (!sameFight(this.duel,duel)) return duel;
    const moves=duel.holders.map((seat,i)=>{
      const pending=seat===this.seat && this.pending;
      const move=pending || this.moves[i];
      if (!move) return null;
      const age=Math.max(0,(now-move.began)/ms);
      if (age>=MOVES[move.name].ticks) return null;
      return {name:move.name,at:move.at ?? this.tick,age,pending:!!pending,
        sample:pending ? null : this.tick-move.at};
    });
    return {...duel,moves};
  }
}
