// One unopposed pass across the bowl. Replay exactly the same server ticks
// over each link. Compare frame displacements with the undelayed flight so a
// real turn, a hard bounce or an uneven display cadence isn't itself a skip.
// Run with node rax/test/raxball-watch.mjs
import { BALL, FLIGHT_TICKS, BallClock, bowlAt, clearPass, createBowlBall } from '../ball.mjs';
import { BowlPlayback, canPlayFlight } from '../raxball-playback.mjs';
import { MatClock } from '../trampoline-clock.mjs';
import { WireWatch } from '../wire.mjs';
import { CFG, HZ } from '../world.mjs';
import { pathToFileURL } from 'node:url';

const dt = 1000 / HZ;
const axes = ['x','y','z'];
const distance = p => Math.hypot(p.x,p.y,p.z);
const delta = (a,b) => ({x:a.x-b.x,y:a.y-b.y,z:a.z-b.z});
const cm = n => Math.round(n*1000)/10;
const p95 = list => list.sort((a,b)=>a-b)[Math.floor(.95*list.length)];
export const links = {
  wired: {rtt:30,jitter:2},
  wifi: {rtt:80,jitter:24,stall:85},
  mobile: {rtt:150,jitter:40,stall:125},
  clock: {rtt:150,jitter:8,shift:5},
  backlog: {rtt:80,jitter:12,stall:360},
  loss: {rtt:80,jitter:12,stall:360,udp:true,loss:.2},
};

export function watchBall({fps=60, rtt, jitter, stall=0, shift=0, udp=false, loss=0, seed=11, seats=[], cadence}) {
  const random = () => ((seed=(Math.imul(seed,1664525)+1013904223)>>>0)/4294967296);
  let laneSeed=seed+41;
  const lane = () => ((laneSeed=(Math.imul(laneSeed,1664525)+1013904223)>>>0)/4294967296);
  const room = createBowlBall({now:()=>Date.UTC(2026,11,13),ballBodies:()=>[]});
  Object.assign(room.ball,{x:-7,y:BALL.r,z:1,vx:14,vy:2,vz:1});
  const truth=[], packets=[];
  const panels={scheme:'soccer',phase:'play',startedAt:0};
  let ordered=0;
  for(let i=0;i<=4*HZ;i++){
    const at=i*dt, tick=100+i;
    const b={tick,roomTick:tick,panels,wash:0};
    if (clearPass(room.ball,seats)) b.clear=true;
    truth.push({...room.ball});
    for(const k of ['x','y','z','vx','vy','vz']) b[k]=Math.round(room.ball[k]*1000)/1000;
    // The ordered link queues subsequent updates behind a missing segment.
    const arrival=at+rtt/2+(random()-.5)*jitter;
    const burst=at>=600 && at<600+stall ? 600+stall+rtt/2 : 0;
    ordered=Math.max(ordered,arrival,burst);
    packets.push({at:ordered,b});
    if(udp && tick%FLIGHT_TICKS===0 && lane()>=loss)
      packets.push({at:at+rtt/2+(lane()-.5)*jitter,b,fast:true});
    room.step();
  }
  packets.sort((a,b)=>a.at-b.at);
  const stamps=new BallClock(), clock=new MatClock(), wire=new WireWatch(()=>0), view=new BowlPlayback(wire);
  const error=[], drift=[];
  let index=0, latest, last, lastAt, before, holds=0, reversals=0;
  for(let f=0,next=0;next<4000-1e-6;f++) {
    const now=next;
    next=cadence ? now+cadence[f%cadence.length] : (f+1)*1000/fps;
    // Exercise a change to the measured offset while the pass is in flight.
    const tickAt=t=>(clock.tick(t)??100)+(t>=700 && t<1150 ? shift : 0);
    while(index<packets.length && packets[index].at<=now) {
      const packet=packets[index++], {b,fast}=packet;
      // On a busy page, several network callbacks run together before paint.
      const at=cadence ? now : packet.at;
      if(fast && !canPlayFlight(latest,b,0)) continue;
      // Only the ordered stream carries room snapshots in this exercise.
      if(!fast) clock.hear(b.roomTick,at,rtt,HZ);
      const stamp=stamps.sample(b.tick,at);
      if(stamp===null) { wire.ballPacket(false,fast); continue; }
      const current={...b,at:stamp};
      view.receive(latest,current,at,tickAt(at),-1,fast);
      latest=current;
    }
    if(!latest) continue;
    const shown=view.frame(latest,now,tickAt(now));
    const t=now/dt, i=Math.floor(t), target={};
    for(const k of axes) target[k]=truth[i][k]+(truth[i+1][k]-truth[i][k])*(t-i);
    if(last && now>350) {
      const step=delta(shown,last), reference=delta(target,before);
      error.push(distance(delta(step,reference)));
      drift.push(distance(delta(shown,target)));
      if(distance(reference)>.5*(now-lastAt)/1000) {
        if(distance(step)<.1*distance(reference)) holds++;
        if(step.x*reference.x+step.z*reference.z<-.1*distance(reference)**2) reversals++;
      }
    }
    last=shown; lastAt=now; before=target;
  }
  const row=wire.tick(5000);
  return {fps,step95Cm:cm(p95(error)),worstStepCm:cm(Math.max(...error)),drift95Cm:cm(p95(drift)),holds,reversals,
    gapMs:row.ballGapMs,ageMs:row.ballAgeMs,heldFrames:row.ballHolds,skips:row.ballSkips,fast:row.ballFast};
}

// Give the room a slightly different stride. Check on-screen displacement
// independently of the wire counters, including frames between room ticks.
export function watchKick({fps=60, rtt=350, measured=rtt, pace=10, side=0, cadence, after=700,
  fast=false, dropKick=false}={}) {
  const wire=new WireWatch(()=>0), view=new BowlPlayback(wire), clock=new BallClock();
  const panels={scheme:'soccer',phase:'play',startedAt:0,lastTouch:null};
  const foot={alive:true,seat:0,x:-6.67,y:CFG.eyeHeight,z:0,vx:10,vz:0};
  const bodies=[{...foot,vx:pace,z:side}];
  const room=createBowlBall({now:()=>Date.UTC(2026,11,13),ballBodies:()=>bodies});
  Object.assign(room.ball,{x:-6,z:0});
  const first=Math.ceil(rtt/2/dt), echo=first*dt+rtt/2;
  // The retry has the original kick's tick even when it arrives a full
  // flight interval later. It doesn't delay any subsequent room steps.
  const retry=fast && dropKick ? FLIGHT_TICKS-(300+first)%FLIGHT_TICKS : 0;
  const due=i=>echo+(i || retry)*dt;
  const tickAt=now=>300+now/dt;
  let packet={...room.ball,panels,roomTick:300-first,at:clock.sample(300-first,0)};
  view.receive(null,packet,0,300,0);
  view.frame(packet,0,300);
  view.touch(packet,foot,0,0,300,measured,1);
  let before=view.frame(packet,0,300), at=0, i=0, min=Infinity, max=0, change=0, speed;
  for (let f=0; at<due(0)+after; f++) {
    const span=cadence ? cadence[f%cadence.length] : 1000/fps;
    at+=span;
    while (due(i)<=at+1e-6) {
      const arrival=cadence ? at : due(i), roomTick=300+first+i;
      room.step();
      bodies.length=0;
      // Only the second flight slot onward brings fresh positions.
      if (fast && i && (i<=FLIGHT_TICKS || roomTick%FLIGHT_TICKS)) { i++; continue; }
      const b={...room.ball,at:clock.sample(roomTick,arrival),roomTick,
        panels:{...panels,lastTouch:0,...(i===0 && {cue:'kick'})}};
      if (i && clearPass(b,[{player:foot}])) b.clear=true;
      view.receive(packet,b,arrival,tickAt(arrival),0,fast,dropKick && !i);
      packet=b;
      i++;
    }
    const shown=view.frame(packet,at,tickAt(at));
    const step=delta(shown,before), forward=step.x*1000/span;
    min=Math.min(min,forward);
    max=Math.max(max,distance(step)*1000/span);
    if (speed!=null) change=Math.max(change,Math.abs(forward-speed));
    speed=forward;
    before=shown;
  }
  const target=bowlAt(packet,(tickAt(at)-packet.roomTick)/HZ), row=wire.tick(5000);
  return {fps,rtt,min,max,change,driftCm:cm(distance(delta(before,target))),
    skips:row.ballSkips,holds:row.ballHolds,confirms:row.ballConfirms};
}

if(process.argv[1] && import.meta.url===pathToFileURL(process.argv[1]).href) {
  console.table(Object.entries(links).flatMap(([link,settings])=>
    [30,60,120].map(fps=>({link,...watchBall({...settings,fps})}))));
}
