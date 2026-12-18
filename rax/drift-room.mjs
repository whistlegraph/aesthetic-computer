// Two drivers per Origin. Inputs come only from verified, focused seats.
// The room owns the clock, track, collisions, finish order and rematch.
import {advance,grid,idle} from './pieces/drift-rules.mjs';

const timeout=3000;
export function driftRoom(sendText) {
  const drivers=[null,null], viewers=new Set();
  let race=grid(), ticks=0;
  function snapshot() {
    // Keep identifiers out of the broadcast. The public seat is sufficient
    // for a client to tell its own cockpit from an occupied one.
    return JSON.stringify({type:'drift-state',seats:drivers.map(d=>d?.seat??-1),race},
      (_,n)=>typeof n==='number' ? Math.round(n*1000)/1000 : n);
  }
  const driving=ws=>drivers.some(d=>d?.ws===ws);
  function tell(all=false) {
    if(!viewers.size)return;
    const word=snapshot();
    for(const ws of viewers)
      if(ws.bufferedAmount<32768 && (all || !(ticks%9) || driving(ws)))sendText(ws,word);
  }
  function watch(ws,on) {
    if(!on) { viewers.delete(ws); return; }
    viewers.add(ws);
    sendText(ws,snapshot());
  }
  function release(ws) {
    const i=drivers.findIndex(d=>d?.ws===ws);
    if(i<0)return;
    drivers[i]=null;
    // A player left alone goes back to the starting grid. There is never a
    // single-driver lap or a free win on disconnect.
    race=grid(drivers[1-i] ? 1<<(1-i) : 0);
    ticks=0;
    tell(true);
  }
  function leave(ws) { viewers.delete(ws); release(ws); }
  function input(ws,seat,account,{side,turn,buttons},now) {
    if (!viewers.has(ws) || !Number.isInteger(seat) || seat<0 || (side!==0 && side!==1) ||
        !Number.isInteger(turn) || Math.abs(turn)>100 ||
        !Number.isInteger(buttons) || buttons<0 || buttons>3) return false;
    let d=drivers[side];
    if(!d) {
      const other=drivers[1-side];
      if(!(buttons&1) || other && (other.ws===ws || other.seat===seat ||
          (account && other.account===account))) return false;
      d=drivers[side]={ws,seat,account,at:-Infinity,keys:idle};
    }
    if(d.ws!==ws || d.seat!==seat || d.account!==account || now-d.at<12)return false;
    // A brief tap can begin and end between two simulation ticks.
    if(buttons&1)d.tap=true;
    d.at=now;
    d.keys={turn,buttons};
    return true;
  }
  function step(now) {
    if(!drivers[0] && !drivers[1])return;
    for(const d of drivers) if(d && now-d.at>timeout)release(d.ws);
    const occupied=Number(!!drivers[0])+2*Number(!!drivers[1]);
    if(!occupied)return;
    const mode=race.mode, ready=race.ready, won=race.winner;
    const inputs=drivers.map(d=>{
      if(!d)return idle;
      if(!d.tap)return d.keys;
      d.tap=false;
      return {...d.keys,buttons:d.keys.buttons|1};
    });
    advance(race,inputs,occupied);
    ticks++;
    const changed=mode!==race.mode || ready!==race.ready || won!==race.winner;
    if(changed || !(ticks%60)) tell(true);
    else if(!(ticks%3) && race.mode!=='wait' && (race.mode!=='podium'||race.frame<=90)) tell();
  }
  return {watch,release,leave,input,step,driving};
}
