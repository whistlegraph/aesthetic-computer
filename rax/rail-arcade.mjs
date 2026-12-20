// Only the local player's game opens an opaque .oskie cartridge. Covers
// and room snapshots share a scratch surface on the jukebox.
import {cabinets} from './rail-bank.mjs';
import {oskiePiece} from './pieces/oskie-panel.mjs';
import {fresh,controls,duration,resultTicks} from './pieces/rail-rules.mjs';
import {brush} from './pieces/rail-ink.mjs';
import {render} from './pieces/rail-game.mjs';

function previewSurface() {
  const canvas=typeof OffscreenCanvas==='function' ? new OffscreenCanvas(256,256) : document.createElement('canvas');
  canvas.width=canvas.height=256;
  const ctx=canvas.getContext('2d',{willReadFrequently:true});
  const colors=new Map();
  function color(r,g,b) {
    const c=(r<<16)|(g<<8)|b;
    if (!colors.has(c)) colors.set(c,'#'+c.toString(16).padStart(6,'0'));
    return colors.get(c);
  }
  const pen=brush({
    view:()=>({width:256,height:256}),
    bitmap(pixels,w,h) { ctx.putImageData(new ImageData(pixels,w,h),0,0); },
    box(x,y,w,h,r,g,b) { ctx.fillStyle=color(r,g,b); ctx.fillRect(x,y,w,h); },
    circle(x,y,radius,r,g,b) {
      ctx.fillStyle=color(r,g,b); ctx.beginPath(); ctx.arc(x,y,radius,0,2*Math.PI); ctx.fill();
    },
    line(x,y,u,v,w,r,g,b) {
      ctx.strokeStyle=color(r,g,b); ctx.lineWidth=w; ctx.beginPath(); ctx.moveTo(x,y); ctx.lineTo(u,v); ctx.stroke();
    },
    triangle(x,y,u,v,a,d,r,g,b) {
      ctx.fillStyle=color(r,g,b); ctx.beginPath(); ctx.moveTo(x,y); ctx.lineTo(u,v); ctx.lineTo(a,d); ctx.fill();
    },
  });
  return (pixels,g,alpha,board)=>{
    render(pen,g,alpha,board);
    pixels.set(ctx.getImageData(0,0,256,256).data);
  };
}

export function railArcade({panels,send,sound,renderer}) {
  const slots=new Map();
  let watching=false, confirmed=false, subscribedAt=-Infinity, surface, active, next=0;
  function mount({ride,face}) {
    const {slug,title}=ride;
    const state={ride,rows:[],note:'',remote:null,paintAt:null,previewedAt:-Infinity,dirty:true,draws:0};
    let game=fresh(slug), shots=[], last=0, run=null;
    function reset() {
      if (game.mode==='ride') send({type:'rail-stop'});
      game=fresh(slug);
      state.dirty=true;
      state.note='';
      shots=[]; last=0; run=null;
    }
    // These are the exact input steps that produced the returned picture.
    // Buffer only actual trigger events, never held keys or controller data.
    function step(request) {
      for (let i=0;i<request.steps;i++) {
        const before=game.mode;
        controls(game,request);
        if (before!==game.mode) state.dirty=true;
        if (before!=='board' && game.mode==='board') state.readUntil=performance.now()+4000;
        if (before!=='ride') {
          if (game.mode==='ride') {
            shots=[]; last=0; run=null;
            state.note='LOCAL RUN';
            send({type:'rail-start',slug});
          }
          continue;
        }
        const {frame,x,y}=game;
        if (game.fired===frame && shots.length<14) shots.push([frame,x,y]);
        if (run && (frame-last>=6 || frame===duration)) {
          if (send({type:'rail-pulse',slug,id:run,frame,shots})) { last=frame; shots=[]; }
        }
      }
    }
    const local=oskiePiece({title,face,sound,renderer,
      url:new URL('./oskie/examples/'+slug+'.oskie',import.meta.url),
      controls:{step,reset,resting:()=>!game.down && (game.mode==='ready' || game.mode==='board')},
    });
    function stop() {
      local.leave();
      reset();
      if (active===state) active=null;
    }
    function paint(api) {
      if (active===state && game.mode!=='ready' && game.mode!=='board') {
        return local.paint(api);
      }
      if (state.paintAt===null) return false;
      const now=state.paintAt;
      state.paintAt=null;
      state.dirty=false;
      const other=state.remote;
      const g=other?.state || game;
      const alpha=other && g.mode==='ride' ? 1+Math.max(0,Math.min(6,(now-other.at)*.06)) : 1;
      const note=other ? state.panel.rider : state.note;
      surface ??= previewSurface();
      surface(api.screen.pixels,g,alpha,{rows:state.rows,note,watching:!!other});
      state.previewedAt=now;
      state.draws++;
    }
    state.panel=panels.mount({...face,ride,piece:{
      keys:true,
      act(event) { if (active===state) local.act(event); },
      paint,leave:stop,
    }});
    state.stop=stop;
    state.loaded=()=>local.hasPicture;
    state.play=(now,pad)=>local.tick(now,false,true,state.panel.pen,pad);
    state.game=()=>state.remote?.state || game;
    state.ready=id=>{ if (game.mode==='ride') run=id; };
    state.result=data=>{
      if (run!==data.id || game.score!==data.score) return;
      state.note=data.best==null ? 'LOCAL RUN' : '@'+data.handle+(data.improved ? ' NEW BEST' : ' BEST '+data.best);
      state.dirty=true;
    };
    slots.set(slug,state);
    return state;
  }
  const list=cabinets.map(mount);
  function receive(data) {
    if (!watching) return;
    confirmed=true;
    if (data.type==='rail-boards') {
      for (const [slug,rows] of Object.entries(data.rows)) {
        const slot=slots.get(slug);
        if (!slot) continue;
        if (slot.rows[0]?.[0]!==rows[0]?.[0] || slot.rows[0]?.[1]!==rows[0]?.[1] ||
            slot.game().mode==='board') slot.dirty=true;
        slot.rows=rows;
      }
      return;
    }
    const slot=slots.get(data.slug);
    if (!slot) return;
    if (data.type==='rail-ready') { slot.ready(data.id); return; }
    if (data.type==='rail-result') { slot.result(data); return; }
    if (data.type==='rail-end') slot.remote=null;
    if (data.type==='rail-view') {
      if (active===slot) slot.stop();
      slot.remote={handle:data.handle,at:performance.now(),
        state:{...data.state,slug:data.slug,result:0}};
      if (data.notes && !slot.panel.hidden) {
        const mix=sound();
        if (mix.ready) for (const [hz,d] of data.notes)
          mix.voice(hz,d,{type:'sine',volume:.045,place:slot.panel});
      }
    }
    slot.dirty=true;
  }
  function pause() {
    if (active) active.stop();
    if (!watching) return;
    send({type:'rail-watch',on:false});
    watching=confirmed=false;
    for (const s of list) {
      if (s.remote) s.dirty=true;
      s.remote=null;
    }
  }
  function tick(now,focused,pad,mirror) {
    // Opening the glass can race the room handshake. The initial board is
    // the server's acknowledgement. Retry until the subscription arrives.
    if (!confirmed && now-subscribedAt>=(watching ? 1000 : 120) && send({type:'rail-watch',on:true})) {
      watching=true; subscribedAt=now;
    }
    if (active && active.panel!==focused) active.stop();
    for (const slot of list) {
      const {remote,panel}=slot;
      if (remote) {
        const age=now-remote.at;
        if (remote.state.mode==='ride') {
          if (age>2600) { slot.remote=null; slot.dirty=true; }
        } else if (age>6200) {
          slot.remote=null; slot.dirty=true;
        } else if (age>=resultTicks*1000/60 && remote.state.mode!=='board') {
          remote.state.mode='board'; slot.dirty=true;
        }
      }
      panel.rider=slot.remote ? (slot.remote.handle ? '@'+slot.remote.handle : 'guest') : null;
      if (focused===panel && !slot.remote) {
        active=slot;
        slot.play(now,pad);
      }
      // A borrowed camera gets a smooth view between room packets.
      if (slot.remote?.state.mode==='ride' && (panel===mirror || panel===focused)) slot.paintAt=now;
    }
    // Only draw a cover when it comes onto the glass or its leader changes.
    for (let i=0;i<list.length;i++) {
      const slot=list[next];
      next=(next+1)%list.length;
      if (slot.panel.hidden || !slot.dirty || slot.paintAt!==null) continue;
      if (active===slot && slot.game().mode!=='ready' && slot.game().mode!=='board') continue;
      // Keep only the latest snapshot behind the camera. Focus and mirrors
      // were scheduled above. A result or a new high score always gets drawn.
      if (slot.remote?.state.mode==='ride') {
        const hz=slot.panel.previewHz;
        if (hz===0 || (hz>0 && now-slot.previewedAt<1000/hz)) continue;
      }
      slot.paintAt=now;
      break;
    }
  }
  return {
    panels:list.map(s=>s.panel), tick,pause,receive,
    // Defer a page replacement during local play and let the player read the
    // score. An unattended leaderboard must eventually allow the update.
    get playing() {
      if (!active) return false;
      const {mode}=active.game();
      return mode==='board' ? performance.now()<active.readUntil : mode!=='ready';
    },
    stats:()=>list.map(s=>{
      const {mode,frame,hits,score}=s.game();
      return {id:s.panel.id,mode,clock:frame,hits,score,active:s===active,loaded:s.loaded(),remote:!!s.remote,
        frames:s.panel.frame,previews:s.draws,previewHz:s.panel.previewHz,leaders:s.rows,note:s.note};
    }),
  };
}
