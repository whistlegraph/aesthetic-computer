import {driftCabinets} from './rail-bank.mjs';
import {oskiePiece} from './pieces/oskie-panel.mjs';
import {drive,grid} from './pieces/drift-rules.mjs';
import {clamp} from './pieces/drift-track.mjs';

// Extrapolate short gaps in the room stream without predicting a collision,
// a winner, or a new lap. The next room packet always replaces the estimate.
export function displayRace(g,elapsed) {
  const dt=clamp(elapsed/1000,0,.095);
  if(g.mode!=='race' || !dt)return g;
  return {...g,frame:g.frame+dt*60,cars:g.cars.map(c=>c.time ? c : {
    ...c,s:c.s+dt*c.v,x:clamp(c.x+dt*c.u,-5.79,5.79),hard:Math.max(0,c.hard-dt*60),
  })};
}

// A small engine and tyre rack at the occupied screen. Feed the existing
// game mix so master volume, mute and the listener all apply to the cart.
function motor(mix,face) {
  const a=mix.audio, out=mix.positionedOutput(face,3), oscillators=[];
  const engine=a.createGain(), filter=a.createBiquadFilter();
  engine.gain.value=0;
  filter.type='lowpass'; filter.Q.value=.9;
  engine.connect(filter).connect(out);
  for(const [type,volume,ratio] of [['sawtooth',.56,1],['triangle',.35,2.007],['square',.185,3.02]]) {
    const src=a.createOscillator(), gain=a.createGain();
    src.type=type; gain.gain.value=volume;
    src.connect(gain).connect(engine); src.start();
    oscillators.push({src,ratio});
  }
  const noise=a.createBuffer(1,a.sampleRate,a.sampleRate), data=noise.getChannelData(0);
  for(let i=0;i<data.length;i++)data[i]=Math.random()*2-1;
  const hiss=a.createBufferSource(), tyre=a.createBiquadFilter(), scrape=a.createGain();
  hiss.buffer=noise; hiss.loop=true; tyre.type='bandpass'; tyre.Q.value=3;
  scrape.gain.value=0;
  hiss.connect(tyre).connect(scrape).connect(out); hiss.start();
  let light,crash=0,impact=0,boost=0,mode;
  function step(g,i,gas) {
    const c=g.cars[i], now=a.currentTime, running=g.mode==='race' && !c.time;
    const rate=43+(gas?6:0)+3.13*c.v+7*Math.sin(c.v*.77)+(c.boost?32:0);
    for(const {src,ratio} of oscillators)src.frequency.setTargetAtTime(rate*ratio,now,.039);
    engine.gain.setTargetAtTime(running ? (gas ? .083 : .054) : g.mode==='count' ? .045 : 0,now,.038);
    filter.frequency.setTargetAtTime(360+c.v*31+(gas?620:0),now,.038);
    tyre.frequency.setTargetAtTime(720+26*c.v,now,.038);
    scrape.gain.setTargetAtTime(running ? .16*c.slip+.31*c.impact : 0,now,.019);
    const note=(hz,duration,slide,volume,type='sine')=>
      mix.voice(hz,duration,{slide,volume,type,place:face});
    if(g.mode==='count') {
      const n=Math.ceil(-g.frame/60);
      if(n!==light)note(494,.16,.94,.115);
      light=n;
    } else light=null;
    if(mode==='count' && running)note(988,.41,1.1,.13);
    if(mode==='race' && g.mode==='podium')for(const hz of [330,494,659])note(hz,.6,1,.074);
    if(c.crashes>crash || (c.impact>.15 && !impact)) {
      note(109,.35,.19,.18,'sawtooth');
      note(825,.135,.31,.065,'square');
    }
    if(c.boost && !boost)note(240,.37,3.3,.06,'triangle');
    mode=g.mode; impact=c.impact; crash=c.crashes; boost=c.boost;
  }
  function stop() {
    for(const {src} of oscillators)src.stop();
    hiss.stop();
    filter.disconnect(); scrape.disconnect();
    if(out!==mix.output && out!==mix.silent)out.disconnect();
  }
  return {step,stop};
}

export function driftArcade({panels,send,sound,renderer,choose}) {
  let race=grid(), seats=[-1,-1], at=-Infinity, watching=false, asked=-Infinity;
  let driver=null, engine=null, last=null, sent=-Infinity;
  const url=new URL('./oskie/examples/drift-carts.oskie',import.meta.url);
  function stop() {
    if(driver) {
      send({type:'drift-stop'});
      driver.keys.clear();
      driver.tap=false;
      driver.joinUntil=0;
      driver=null;
    }
    engine?.stop();
    engine=last=null;
    sent=-Infinity;
  }
  const slots=driftCabinets.map(({ride,face})=>{
    const side=ride.side, keys=new Set();
    const wall=oskiePiece({url,title:ride.title,face,sound,renderer,sharedDisplay:true});
    const s={side,keys,wall,stamp:null,submitted:-Infinity,tap:false,joinUntil:0};
    s.panel=panels.mount({...face,ride,driftSide:side,piece:{
      keys:true,paint:wall.paint,
      act({event}) {
        if(event.device==='remote')return;
        if(event.is('keyboard:down')) {
          keys.add(event.code);
          if(!event.repeat && (drive([event.code]).buttons&1))s.tap=true;
        }
        if(event.is('keyboard:up'))keys.delete(event.code);
        if(event.is('touch'))s.tap=true;
      },
      leave() {
        if(driver===s)stop();
        s.tap=false; s.joinUntil=0; keys.clear(); wall.leave(); s.stamp=null;
      },
    }});
    return s;
  });
  function pause() {
    if(!watching && !driver)return;
    stop();
    if(watching)send({type:'drift-watch',on:false});
    watching=false;
    seats=[-1,-1]; race=grid(); at=-Infinity;
    for(const s of slots) {
      s.keys.clear(); s.tap=false; s.joinUntil=0; s.stamp=null;
      s.wall.pause();
    }
  }
  function receive(data) {
    if(!watching || data.type!=='drift-state')return;
    race=data.race; seats=data.seats; at=performance.now();
  }
  const freeSide=seat=>seats.includes(seat) ? seats.indexOf(seat) : seats.indexOf(-1);
  function tick(now,focused,pad,mirror,seat,automatic=false) {
    const active=slots.find(s=>s.panel===focused && seat>=0);
    if(!active && !automatic && !slots.some(s=>s.panel===mirror ||
        (!focused && !mirror && !s.panel.hidden && s.panel.previewHz>0)))return pause();
    if(!watching || (!Number.isFinite(at) && now-asked>600)) {
      if(now-asked>125 && send({type:'drift-watch',on:true})) {
        watching=true; asked=now;
      }
    }
    if(driver && driver!==active)stop();
    if(active) {
      const {side,keys,panel}=active;
      const move=drive([...keys],pad,panel.pen);
      // A first tap can reach the room before the focus heartbeat. Keep
      // it briefly until the server acknowledges the seat.
      if(seats[side]===seat)active.joinUntil=0;
      else if(active.tap || move.buttons&1)active.joinUntil=now+650;
      if(active.tap || now<active.joinUntil)move.buttons|=1;
      const occupied=seats[side]!==-1 && seats[side]!==seat;
      if(occupied && seats[1-side]===-1 && (automatic || active.tap || move.buttons&1)) {
        slots[1-side].joinUntil=active.joinUntil;
        keys.clear(); active.tap=false; active.joinUntil=0;
        choose(slots[1-side].panel.id);
        return;
      }
      if(!occupied) {
        driver=active;
        const changed=last?.turn!==move.turn || last?.buttons!==move.buttons;
        const due=changed ? 18 : seats[side]!==seat && (move.buttons&1)?100:240;
        if((seats[side]===seat || move.buttons&1) && now-sent>=due &&
            send({type:'drift-drive',side,...move})) {
          last=move; sent=now; active.tap=false;
        }
        if(sound().ready && seats[side]===seat) {
          engine??=motor(sound(),panel);
          engine.step(race,side,move.buttons&1);
        } else if(engine) {
          engine.stop(); engine=null;
        }
      } else {
        active.tap=false; active.joinUntil=0;
        if(driver)stop();
      }
    }
    const picture=displayRace(race,now-at);
    for(const s of slots) {
      const {side,wall,panel}=s;
      if (panel.hidden) continue;
      const here=active===s || panel===mirror;
      const occupied=seats[side]!==-1 && seats[side]!==seat;
      panel.rider=occupied?'P'+(side+1):null;
      if(!here && !active && panel.previewHz===0)continue;
      const hz=here?60:active?6:Math.min(12,panel.previewHz||10);
      if(now-s.submitted<1000/hz-1)continue;
      const stamp=[race.mode,race.ready,occupied,race.mode==='podium'?race.frame>=90:
        race.mode==='wait'?0:Math.floor(picture.frame)].join('/');
      if(s.stamp===stamp && (wall.settled || (wall.inFlight && now-s.submitted<6000)))continue;
      // Only the shared simulation goes to the display worker. Keyboard, pen
      // and pad bindings are never broadcast or supplied to the other side.
      if(wall.tick(now,true,false,{x:-1,y:-1,down:false},null,true,{race:picture,side,occupied})) {
        s.stamp=stamp; s.submitted=now;
      }
    }
  }
  return {
    tick,receive,pause,panels:slots.map(s=>s.panel),
    get playing(){return !!driver && seats[driver.side]!==-1 &&
      (race.mode==='race' || race.mode==='count' || (race.mode==='podium' && race.frame<300));},
    preferred(seat) {return slots[freeSide(seat)]?.panel.id || slots[0].panel.id;},
    stats:()=>({seats,mode:race.mode,ready:race.ready,frame:race.frame,winner:race.winner,
      cars:race.cars.map(({s,x,v,slip,boost,time,crashes})=>({s,x,v,slip,boost,time,crashes})),
      panels:slots.map(s=>({id:s.panel.id,frames:s.panel.frame,loaded:s.wall.hasPicture,focused:s===driver}))}),
  };
}
