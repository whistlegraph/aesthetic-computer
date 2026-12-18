// One owner per rail, six independent clocks. No images or client scores
// cross this lane. Spectators can paint any snapshot without earlier packets.
import {rides,rideFor,fresh,start,tick,duration,cooldown} from './pieces/rail-rules.mjs';

const timeout=2500;
export function railRoom(scores,sendText) {
  const watchers=new Set(), running=new Map(), owned=new Map();
  const starts=new WeakMap(), boards=new Map();
  const leaders=slug=>{
    if (!boards.has(slug)) boards.set(slug,scores.rideLeaders(slug));
    return boards.get(slug);
  };
  function broadcast(msg,except) {
    const text=JSON.stringify(msg);
    // A lost in-flight view is replaced in 100 ms. Keep the last picture
    // and the score even when the spectator falls behind.
    for (const peer of watchers) if (peer!==except && (msg.state?.mode!=='ride' || peer.bufferedAmount<16384))
      sendText(peer,text);
  }
  function view({game:g,handle},notes=[]) {
    const {slug,mode,frame,hits,score,x,y,combo,mark,pick,charge,done,cracked,traps,fired,flash}=g;
    const state={mode,frame,hits,score,x,y,combo,done,fired};
    if (mark>=0) Object.assign(state,{mark,pick,charge});
    if (cracked) state.cracked=cracked;
    if (traps) state.traps=traps;
    if (flash && frame-flash.frame<26) state.flash=flash;
    return {type:'rail-view',slug,handle,notes:notes.length ? notes : undefined,state};
  }
  function release(ws) {
    const run=owned.get(ws);
    if (!run) return;
    owned.delete(ws);
    running.delete(run.game.slug);
    if (run.game.mode==='ride') broadcast({type:'rail-end',slug:run.game.slug},ws);
  }
  function expire(now) {
    for (const [ws,run] of owned) if (now-run.last>=timeout) release(ws);
  }
  function watch(ws,on,now) {
    if (!on) { watchers.delete(ws); release(ws); return; }
    if (watchers.has(ws)) return;
    expire(now);
    watchers.add(ws);
    const rows=Object.fromEntries(rides.map(({slug})=>[slug,leaders(slug)]));
    sendText(ws,JSON.stringify({type:'rail-boards',rows}));
    for (const run of running.values()) if (run.ws!==ws) sendText(ws,JSON.stringify(view(run)));
  }
  function begin(ws,slug,handle,now) {
    if (!rideFor(slug) || !watchers.has(ws) || now-(starts.get(ws) ?? -Infinity)<500) return;
    starts.set(ws,now);
    expire(now);
    const other=running.get(slug);
    if (other && other.ws!==ws) {
      sendText(ws,JSON.stringify(view(other)));
      return;
    }
    release(ws);
    const game=fresh(slug);
    start(game);
    const run={ws,game,handle,start:now,last:now};
    running.set(slug,run);
    owned.set(ws,run);
    broadcast(view(run),ws);
  }
  function pulse(ws,{slug,frame,shots},handle,now) {
    const run=owned.get(ws);
    if (!run || run.game.slug!==slug || run.handle!==handle) return;
    const g=run.game;
    if (now-run.last>=timeout || now-run.start>60000) return release(ws);
    // Allow normal frame and network jitter, never a submitted final state.
    if (!Number.isInteger(frame) || frame>duration || frame>g.frame+120 ||
        frame>12+(now-run.start)*.06 || frame-g.frame<6 && frame!==duration ||
        !Array.isArray(shots) || shots.length>14) return;
    let previous=g.fired;
    for (const shot of shots) {
      if (!Array.isArray(shot) || shot.length!==3 || !shot.every(Number.isInteger)) return;
      const [t,x,y]=shot;
      if (t<=g.frame || t>frame || t-previous<cooldown || x<14 || x>242 || y<34 || y>218) return;
      previous=t;
    }
    run.last=now;
    const notes=[];
    const tone=(hz,d)=>{if (notes.length<4) notes.push([hz,d]);};
    let i=0;
    while (g.frame<frame) {
      const shot=shots[i];
      const firing=shot?.[0]===g.frame+1;
      if (firing) { g.x=shot[1]; g.y=shot[2]; i++; }
      tick(g,firing,tone);
    }
    if (frame===duration) {
      const improved=!!handle && scores.recordRide(handle,slug,g.score);
      if (improved) {
        boards.delete(slug);
        broadcast({type:'rail-boards',rows:{[slug]:leaders(slug)}});
      }
      const best=handle ? scores.person({handle})?.rails?.[slug] ?? 0 : null;
      sendText(ws,JSON.stringify({type:'rail-result',slug,handle,best,score:g.score,improved}));
      release(ws);
    }
    broadcast(view(run,notes),ws);
  }
  return {watch,begin,pulse,expire,release,
    riding:ws=>owned.has(ws),
    leave(ws) { watchers.delete(ws); release(ws); },
  };
}
