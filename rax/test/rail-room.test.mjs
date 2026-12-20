import {test} from 'node:test';
import assert from 'node:assert/strict';
import {mkdtemp,rm} from 'node:fs/promises';
import {join} from 'node:path';
import {tmpdir} from 'node:os';
import {railRoom} from '../rail-room.mjs';
import {ScoreStore} from '../scores.mjs';
import {rides,targets,tick,fresh,start,duration,cooldown} from '../pieces/rail-rules.mjs';

const player = handle => ({signedIn:!!handle,accountId:handle && 'account-'+handle,handle,seat:-1});
const ticket = ws => ws.messages.findLast(m=>m.type==='rail-ready')?.id;

function pool() {
  const scores=new ScoreStore();
  const room=railRoom(scores,(ws,text)=>{
    assert.ok(text.length<8192);
    ws.bytes+=text.length;
    if (ws.metered) ws.bufferedAmount+=text.length;
    ws.messages.push(JSON.parse(text));
  });
  function watch(at=0,handle=null) {
    const peer={messages:[],bytes:0,bufferedAmount:0,member:player(handle)};
    room.watch(peer,true,at);
    return peer;
  }
  return {room,scores,watch};
}

function pilot(room,ws,slug,handle) {
  const g=fresh(slug);
  start(g);
  const member=player(handle);
  room.begin(ws,slug,member,0);
  return (frame,now)=>{
    const shots=[];
    while (g.frame<frame) {
      const list=targets(g,g.frame+1);
      const d=list.find(d=>!d.skull && d.open!==false && !d.selected &&
        (slug!=='sock-hop' || list.filter(x=>x.pattern===d.pattern).length===2));
      const fire=!!d && g.frame+1-g.fired>=cooldown;
      if (fire) {
        g.x=Math.round(d.x); g.y=Math.round(d.y);
        shots.push([g.frame+1,g.x,g.y]);
      }
      tick(g,fire);
    }
    room.pulse(ws,{id:ticket(ws),slug,frame,shots,score:99999,handle:'spoof'},member,now);
    return g.score;
  };
}

test('six simultaneous rides use snapshots, admit late watchers and replay scores from timed aim only',()=>{
  const {room,scores,watch}=pool();
  const viewer=watch(), peers=rides.map(()=>watch());
  const players=rides.map(({slug},i)=>pilot(room,peers[i],slug,'pilot'+i));
  let final;
  for (let frame=6;frame<=duration;frame+=6) {
    const now=frame*1000/60;
    final=players.map(play=>play(frame,now));
    if (frame===900) {
      const late=watch(now);
      assert.equal(late.messages[0].type,'rail-boards');
      assert.equal(late.messages.length,7);
      for (const {state} of late.messages.slice(1)) assert.equal(state.frame,900);
      room.leave(late);
    }
  }
  assert.ok(viewer.bytes<30*16000,viewer.bytes+' bytes');
  assert.equal(viewer.messages.some(m=>m.picture || m.shots),false);
  for (const [i,{slug}] of rides.entries()) {
    const best=[['@pilot'+i,final[i]]];
    assert.deepEqual(scores.rideLeaders(slug),best);
    const frames=viewer.messages.filter(m=>m.type==='rail-view' && m.slug===slug);
    assert.equal(frames.length,301);
    assert.equal(frames.at(-1).state.mode,'win');
    assert.equal(frames.at(-1).state.score,final[i]);
    assert.equal(peers[i].messages.some(m=>m.type==='rail-view' && m.slug===slug),false);
    const result=peers[i].messages.find(m=>m.type==='rail-result');
    assert.equal(result.best,final[i]);
    assert.equal(result.verification,'server-replayed');
    assert.equal(result.id,ticket(peers[i]));
    assert.deepEqual(watch(31000).messages[0].rows[slug],best);
  }
  assert.equal(scores.people.spoof,undefined);
});

test('no handle means no ranking, even for a complete winning run',()=>{
  const {room,scores,watch}=pool();
  const guest=watch(), play=pilot(room,guest,'croak',null);
  for (let frame=60;frame<=duration;frame+=60) play(frame,frame*1000/60);
  const result=guest.messages.at(-1);
  assert.equal(result.type,'rail-result');
  assert.ok(result.score>5000);
  assert.equal(result.best,null);
  assert.equal(result.verification,'practice');
  assert.deepEqual(scores.rideLeaders('croak'),[]);
});

test('reject impossible shots, overspeed, wrong cabinet, wrong owner and changed identity',()=>{
  const {room,scores,watch}=pool();
  const peer=watch(0,'yolk'), watcher=watch(), slug='egg-moon';
  room.begin(peer,slug,peer.member,0);
  const count=watcher.messages.length;
  for (const data of [
    {frame:0},{frame:5},{frame:6.5},{frame:duration},{frame:80},{slug:'croak'},
    {shots:'x'},{shots:[[1,15,99],[9,16,98]]},{shots:[[25,14,34]]},
    {shots:[[3,12,115]]},{shots:[[3,90,219]]},{shots:[[3,100,100.2]]},
    {shots:[[3,128,90,0]]},{shots:[[3,128,null]]},
  ]) room.pulse(peer,{id:ticket(peer),slug,frame:24,shots:[],...data},peer.member,400);
  room.pulse(watcher,{id:ticket(peer),slug,frame:24,shots:[]},peer.member,400);
  room.pulse(peer,{id:ticket(peer),slug,frame:24,shots:[]},player('other'),400);
  assert.equal(watcher.messages.length,count);
  room.pulse(peer,{id:ticket(peer),slug,frame:24,shots:[[24,120,120]],score:75000},peer.member,400);
  assert.equal(watcher.messages.at(-1).state.score,0);
  room.pulse(peer,{id:ticket(peer),slug,frame:30,shots:[[29,120,120]]},peer.member,500);
  assert.equal(watcher.messages.length,count+1);
  room.expire(2100);
  assert.ok(room.riding(peer));
  assert.ok(!room.riding(watcher));
  room.expire(2900);
  assert.ok(!room.riding(peer));
  assert.equal(watcher.messages.at(-1).type,'rail-end');
  assert.deepEqual(scores.rideLeaders(slug),[]);
});

test('a private run ID binds pulses to one account and visit, including a rematch',()=>{
  const {room,watch}=pool();
  const peer=watch(), viewer=watch(), slug='egg-moon', member=player('yolk');
  const seats=[{}];
  Object.assign(member,{room:{match:{seats}},seat:0});
  room.begin(peer,slug,member,0);
  const first=ticket(peer);
  assert.ok(first);
  assert.ok(!JSON.stringify(viewer.messages).includes(first));
  room.begin(peer,slug,member,600);
  const id=ticket(peer), before=viewer.messages.length;
  assert.notEqual(id,first);
  const send=id=>room.pulse(peer,{id,slug,frame:12,shots:[]},member,800);
  send(first);
  send(undefined);
  member.accountId='another-account';
  send(id);
  member.accountId='account-yolk';
  const original=seats[0];
  seats[0]={};
  send(id);
  member.seat=-1;
  send(id);
  assert.equal(viewer.messages.length,before);
  member.seat=0;
  seats[0]=original;
  send(id);
  assert.equal(viewer.messages.at(-1).state.frame,12);
  assert.equal(viewer.messages.length,before+1);
});

test('one owner at a time, congestion skips views, a departure frees the cabinet',()=>{
  const {room,watch}=pool();
  const a=watch(0,'one'), b=watch(0,'two'), c=watch();
  const slug='cow-tow';
  c.bufferedAmount=65536;
  room.begin(a,slug,a.member,0);
  room.begin(b,slug,b.member,1);
  assert.equal(b.messages.at(-1).handle,'one');
  assert.equal(c.messages.length,1);
  c.bufferedAmount=0;
  room.pulse(a,{id:ticket(a),slug,frame:6,shots:[]},a.member,100);
  assert.equal(c.messages.at(-1).state.frame,6);
  room.leave(a);
  assert.equal(c.messages.at(-1).type,'rail-end');
  room.begin(b,slug,b.member,550);
  assert.equal(c.messages.at(-1).handle,'two');
  room.watch(b,false,560);
  assert.equal(c.messages.at(-1).type,'rail-end');
  room.begin(a,slug,a.member,650);
  assert.equal(c.messages.at(-1).type,'rail-end');
});

test('a busy viewer gets a fair turn for all six stones, including the last two in each burst',()=>{
  const {room,watch}=pool(), viewer=watch(), clear=watch();
  const players=rides.map(({slug})=>{
    const ws=watch(0,'pilot');
    room.begin(ws,slug,ws.member,0);
    return {ws,slug};
  });
  // The browser drains about four pictures out of every six between bursts.
  viewer.metered=true;
  for (let t=100;t<=7000;t+=100) {
    viewer.bufferedAmount=15800;
    room.expire(t);
    for (const {ws,slug} of players) room.pulse(ws,{id:ticket(ws),slug,frame:t*.06,shots:[]},ws.member,t);
    assert.ok(viewer.bufferedAmount<16800);
  }
  const counts=rides.map(({slug})=>{
    const frames=peer=>peer.messages.filter(m=>m.slug===slug).map(m=>m.state.frame);
    assert.equal(frames(clear).length,71);
    const seen=frames(viewer);
    assert.ok(seen.at(-1)>=402);
    assert.ok(seen.every((n,i)=>!i || n>seen[i-1]));
    return seen.length;
  });
  assert.ok(Math.min(...counts)>35);
  assert.ok(Math.max(...counts)-Math.min(...counts)<=2);
});

test('a congested screen keeps only its newest view and never replays one after leaving or finishing',()=>{
  const {room,watch}=pool(), viewer=watch(), peer=watch(), slug='egg-moon';
  viewer.bufferedAmount=65536;
  const play=pilot(room,peer,slug,'yolk');
  for (let frame=6;frame<=60;frame+=6) play(frame,frame*1000/60);
  assert.equal(viewer.messages.length,1);
  viewer.bufferedAmount=0;
  room.expire(1001);
  assert.equal(viewer.messages.length,2);
  assert.equal(viewer.messages.at(-1).state.frame,60);
  const other=watch(1001);
  viewer.bufferedAmount=other.bufferedAmount=65536;
  play(120,2000);
  room.watch(other,false,2000);
  const before=other.messages.length;
  for (let frame=180;frame<=duration;frame+=60) play(frame,frame*1000/60);
  assert.equal(viewer.messages.at(-1).state.mode,'win');
  assert.equal(viewer.messages.at(-2).type,'rail-boards');
  viewer.bufferedAmount=other.bufferedAmount=0;
  room.expire(30001);
  assert.equal(viewer.messages.at(-1).state.mode,'win');
  assert.equal(other.messages.length,before);
  viewer.bufferedAmount=65536;
  room.begin(peer,slug,player('yolk'),30500);
  room.release(peer);
  viewer.bufferedAmount=0;
  room.expire(31000);
  assert.equal(viewer.messages.at(-1).type,'rail-end');
});

test('the top three are per game, case insensitive and preserved with the existing scores on disk',async t=>{
  const dir=await mkdtemp(join(tmpdir(),'rail-scores-'));
  t.after(()=>rm(dir,{recursive:true,force:true}));
  const a=new ScoreStore(dir);
  await a.load();
  const slug='sock-hop';
  a.count({handle:'Ada'},5,7);
  for (const [handle,value] of [['Ada',1300],['ada',1800],['bo',2000],['cy',2000],['d',900]]) {
    assert.ok(a.recordRide(handle,slug,value));
  }
  assert.ok(!a.recordRide('ADA',slug,1100));
  assert.ok(!a.recordRide('bad name',slug,1100));
  assert.ok(!a.recordRide('ada','drop',6700));
  assert.ok(!a.recordRide('ada',slug,Infinity));
  assert.ok(a.recordRide('constructor','egg-moon',1234));
  await a.close();
  const b=new ScoreStore(dir);
  t.after(()=>b.close());
  await b.load();
  const p=b.person({handle:'ada'});
  assert.deepEqual([p.k,p.d,p.rails[slug]],[5,7,1800]);
  assert.deepEqual(b.rideLeaders(slug),[['@bo',2000],['@cy',2000],['@Ada',1800]]);
  assert.deepEqual(b.rideLeaders('egg-moon'),[['@constructor',1234]]);
  assert.deepEqual(b.rideLeaders('croak'),[]);
});
