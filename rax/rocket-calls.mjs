// One call for a whole blast. The impact on the rival takes precedence over
// recoil, except when a player's own splash ends the fight.
export const CALL_SECONDS = 1.25;
export const ROCKET_CALLS = {
  ready:'Rocket fight!', go:'Go!', direct:'Direct hit!',
  air:'Air strike!', ko:'Knock out!', splash:'Splash hit!',
  jump:'Rocket jump!', own:'Backfire!', win:'Victory!', loss:'Good game!',
};
export function rocketHit(event) {
  const hits=event.rocket?.hits;
  if (!hits?.length) return null;
  const hit=hits.find(h=>h.ko) || hits.find(h=>h.seat!==event.seat) || hits[0];
  const recoil=hit.seat===event.seat;
  const call=recoil ? (hit.ko ? 'own' : 'jump') : hit.direct ? (hit.air ? 'air' : 'direct') :
    hit.ko ? 'ko' : 'splash';
  return {...hit,call,recoil};
}

// Resolve the fresh events in one snapshot together. A nearby explosion
// can hurt both players, and the result drops the old holders immediately.
export function rocketReport(events, duel, seat) {
  if (duel?.kind!=='rocket') {
    // In co-op only the shooter hears a call. A teammate's shot never
    // gets a duel result, even when the last zombie goes down.
    const blast=events.findLast(e=>e.type==='blast' && e.rocket?.coop && e.seat===seat);
    const hit=blast && rocketHit(blast);
    if (hit && (!hit.recoil || hit.ko || hit.dmg>=18)) return {call:hit.call};
    return;
  }
  const result=duel.result;
  if (seat>=0 && !duel.holders.includes(seat) && seat!==result?.winner && seat!==result?.loser) return;
  let call, finish;
  for (const e of events) {
    if (e.type==='blast' && e.rocket) {
      const hit=rocketHit(e);
      if (!hit || (hit.recoil && !hit.ko && (hit.dmg<18 || seat!==e.seat))) continue;
      call=hit.call;
    }
    if (e.type==='duelWon' && result?.endedAt===e.tick)
      finish=seat<0 ? (call ? null : 'ko') : seat===e.seat ? 'win' : 'loss';
  }
  return call || finish ? {call,finish} : null;
}
