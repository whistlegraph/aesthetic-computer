// One owner per rail, six independent clocks. No images or client scores
// cross this lane. Spectators can paint any snapshot without earlier packets.
import {rides,rideFor,fresh,start,tick,duration,cooldown} from './pieces/rail-rules.mjs';
import {randomUUID} from 'node:crypto';
import {RULES} from './fair-play.mjs';

const timeout=2500;
// An authenticated drone can also play a cabinet. Taking a seat changes
// the visit and invalidates old pulses just like changing accounts.
const visitOf = m => m.seat >= 0 ? m.room.match.seats[m.seat] : m;
const handleOf = m => m.signedIn && m.accountId && !m.trial ? m.handle : null;
export function railRoom(scores,sendText) {
  const watchers=new Set(), running=new Map(), owned=new Map();
  const starts=new WeakMap(), boards=new Map();
  const leaders=slug=>{
    if (!boards.has(slug)) boards.set(slug,scores.rideLeaders(slug));
    return boards.get(slug);
  };
  // If a socket fills halfway through a burst of six, the last stones
  // must get the next turn. Replacing a Map value preserves its place in
  // line. Keep at most one complete snapshot per game, shared across peers.
  const delayed=new Map(), limit=16384;
  function flush(ws,queue) {
    for (const [slug,text] of queue) {
      if (!text) continue;
      if (ws.bufferedAmount>=limit) return;
      queue.delete(slug);
      queue.set(slug,null); // Next snapshot takes the back of the line.
      sendText(ws,text);
    }
    // Coalesce arrivals until the next room tick while under pressure.
    // Otherwise the first game in every burst can take two turns.
    if (ws.bufferedAmount<limit/2) delayed.delete(ws);
  }
  function broadcast(msg,except) {
    const text=JSON.stringify(msg);
    for (const peer of watchers) if (peer!==except) {
      let queue=delayed.get(peer);
      if (msg.state?.mode!=='ride') {
        // Results and departures bypass the queue and cancel an older view.
        if (queue?.delete(msg.slug) && !queue.size) delayed.delete(peer);
        sendText(peer,text);
      } else if (!queue && peer.bufferedAmount<limit) {
        sendText(peer,text);
      } else {
        if (!queue) delayed.set(peer,queue=new Map());
        queue.set(msg.slug,text);
        if (peer.bufferedAmount<limit/2) flush(peer,queue);
      }
    }
  }
  function view({game:g,handle},notes=[]) {
    const {slug,mode,frame,hits,score,x,y,combo,mark,pick,charge,done,cracked,traps,fired,flash}=g;
    const state={mode,frame,hits,score,x,y,combo,done,fired};
    if (g.ahead && frame<1080) state.ahead=true;
    if (mode==='win' && !g.misses) state.misses=0;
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
    for (const [ws,queue] of delayed) if (ws.bufferedAmount<limit) flush(ws,queue);
  }
  function leave(ws) {
    watchers.delete(ws);
    delayed.delete(ws);
    release(ws);
  }
  function watch(ws,on,now) {
    if (!on) return leave(ws);
    if (watchers.has(ws)) return;
    expire(now);
    watchers.add(ws);
    const rows=Object.fromEntries(rides.map(({slug})=>[slug,leaders(slug)]));
    sendText(ws,JSON.stringify({type:'rail-boards',rows}));
    for (const run of running.values()) if (run.ws!==ws) sendText(ws,JSON.stringify(view(run)));
  }
  function begin(ws,slug,member,now) {
    if (!rideFor(slug) || !watchers.has(ws) || now-(starts.get(ws) ?? -Infinity)<500) return;
    const visit=visitOf(member);
    if (!visit) return;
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
    const run={ws,game,handle:handleOf(member),start:now,last:now,id:randomUUID(),
      visit,account:member.accountId};
    running.set(slug,run);
    owned.set(ws,run);
    sendText(ws,JSON.stringify({type:'rail-ready',slug,id:run.id,rules:RULES}));
    broadcast(view(run),ws);
  }
  function pulse(ws,{slug,frame,shots,id},member,now) {
    const run=owned.get(ws);
    if (!run || run.game.slug!==slug || run.id!==id || run.handle!==handleOf(member) ||
        run.visit!==visitOf(member) || run.account!==member.accountId) return;
    const {handle}=run;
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
      sendText(ws,JSON.stringify({type:'rail-result',slug,id:run.id,rules:RULES,
        verification:handle ? 'server-replayed' : 'practice',handle,best,score:g.score,improved}));
      release(ws);
    }
    broadcast(view(run,notes),ws);
  }
  return {watch,begin,pulse,expire,release,leave,riding:ws=>owned.has(ws)};
}
