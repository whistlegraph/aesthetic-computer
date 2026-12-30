import test from 'node:test';
import assert from 'node:assert/strict';

// Run with the same bare Origin geometry as the browser.
const runner = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { Match } = await import('../match.mjs');
const { STAGE, STAGE_HALF, HZ, DT, CFG, roofBoxes, spawn, move, eyeHeightOf, surfaceHit } = await import('../world.mjs');
const { WALK } = await import('../bowl-walk.mjs');
const { voyage, oceanGrid, openWater, waterSurface, deckWaterLevel, FULL_AT, WASH_END, TIP_PEAK } = await import('../bowl-ship.mjs');
const { TRAMP_BOWL:bowl, TRAMP_BED:bed, trampFloor, trampBank, trampRadius, trampWater, trampRay, inTrampBowl } = await import('../tramp-bowl.mjs');
const { edgeProximity, fallDepth } = await import('../sfx.mjs');
const { BOWL_TRAMPOLINE:main, Trampoline, trampolineHeight, sampleTrampoline } = await import('../trampoline.mjs');
const { bowlTrampolineMat, videotramp, trampBowlHull } = await import('../trampoline-props.mjs');
const { skinOf } = await import('../skin.mjs');
const { reconcile } = await import('../net.mjs');
const { trickWatch } = await import('../trick-calls.mjs');
const { letterFor, alphabetLines } = await import('../tramp-alphabet.mjs');
const { bounceCounter } = await import('../trampoline-combo.mjs');
if (runner != null) process.env.NODE_TEST_CONTEXT = runner;

const epoch = Date.UTC(2026,11,13);
const roof = roofBoxes(STAGE_HALF,STAGE);
const feet = p => p.y-eyeHeightOf(p);
const close = (a,b,epsilon=.001) => assert.ok(Math.abs(a-b)<epsilon, a+' vs '+b);
const course = m => voyage(m.now()/1000,m.focusedBowl,!!m.trampBowl);
function room(age=90,focused=false,sideBowl=true) {
  const m = new Match();
  m.enableSideBowl = sideBowl;
  m.now = () => epoch + 1000*(age+m.tick/HZ);
  m.half = STAGE_HALF;
  m.setStageScheme('practice');
  m.setWalls(roof);
  if (focused) m.setFocusedBowl(true);
  m.phase = 'playing';
  return m;
}
function join(m,z,floor,vz=0) {
  const seat=m.join();
  m.seats[seat].player={...spawn(seat),x:0,z,y:floor+CFG.eyeHeight,yaw:180,pitch:0,onGround:true,vz};
  return m.seats[seat];
}
const input = (seq,yaw=180,fwd=0,jump=false) => ({seq,yaw,pitch:0,fwd,right:0,buttons:+jump,jumpPressed:jump});

test('the smaller hull leaves a clear channel and the large springs meet the bank',()=>{
  close(-bowl.z-bowl.outer-WALK.outer,bowl.gap);
  assert.ok(bowl.gap>2*CFG.playerRadius && bowl.outer<WALK.outer && bowl.outer>.8*WALK.outer);
  assert.ok(bed.half>2*main.half && bed.half<bowl.half && bed.dip<bed.pit);
  assert.equal(trampBank(bed.half+bed.ring,bed.z),0);
  assert.ok(trampBank(bed.half+bed.ring+.01,bed.z)>0);
  close(trampBank(bowl.outer,bowl.z)+trampFloor(),WALK.y);
  const hull=trampBowlHull(12);
  for (let i=0;i<hull.length;i+=6) {
    const r=Math.hypot(hull[i],hull[i+2]);
    if (hull[i+1]>=0 && (r<=bowl.half+.001 || hull[i+1]>bowl.lip-.001)) close(hull[i+1],trampBank(r,bowl.z));
    else close(r,trampRadius(hull[i+1]));
  }
  assert.ok(!new Match().snapshot().trampBowl);
});

test('double jump from the south glass, compress and rebound with the side bowl enabled',()=>{
  // Stand against the glass or run over the coping. A closed court, the
  // swimming hole and the tide never interrupt the second bed.
  for (const age of [FULL_AT+5,WASH_END-6,93,TIP_PEAK]) {
    const m=room(age), speed=age>80 ? 0 : CFG.runSpeed;
    const s=join(m,speed ? -WALK.inner : -WALK.railAt+CFG.playerRadius,WALK.y,-speed);
    const start={...s.player}, clock=m.now(), commands=[];
    let compressed=false, launch=0, peak=0;
    for (let seq=1;seq<=2.5*HZ;seq++) {
      const c=input(seq,180,+(seq<=110),seq===1 || seq===26);
      commands.push(c);
      m.input(s.player.seat,[c]);
      m.step();
      const p=s.player;
      assert.ok(p.alive && !p.swimming && !p.seaTicks);
      if (p.trampoline) {
        assert.ok(inTrampBowl(p.x,p.z));
        if (feet(p)<trampFloor(course(m))-.03) compressed=true;
      }
      if (p.trampolineBeat?.phase==='rise') launch=p.trampolineBeat.launch;
      if (launch) peak=Math.max(peak,feet(p));
    }
    assert.ok(compressed && launch>8 && peak>WALK.y,'age '+age+' launch '+launch+' peak '+peak);
    assert.ok(m.snapshot().trampBowl.length);
    assert.ok(!m.trampoline?.active);
    const predicted = new Trampoline([],bed);
    const replay = reconcile(start,commands,0,[],0,roof,false,null,STAGE_HALF,null,
      new Trampoline([],main),[],clock,false,predicted);
    for (const k of ['x','y','z','vy']) close(replay.player[k],s.player[k]);
    assert.deepEqual(predicted.snapshot(),m.trampBowl.snapshot());
  }
});

test('ordinary running jumps and an early second tap fall short, wings carry a rider across',()=>{
  for (const [speed,wings,second] of [[CFG.runSpeed,0,0],[0,0,6],[0,3,0],[0,3,24]]) {
    const m=room(93), s=join(m,-14.5,WALK.y,-speed);
    if (wings) {
      m.setObjects([{id:'bag',item:'wings',x:0,z:0}]);
      Object.assign(m.items.get('bag'),{wearer:s.player.seat,hp:wings});
      s.player.wings=wings;
    }
    let crossed=false;
    for (let seq=1;seq<=HZ*3;seq++) {
      m.input(s.player.seat,[input(seq,180,+(seq<=110),seq===1 || seq===second)]);
      m.step();
      if (s.player.seaTicks) break;
      if (s.player.trampolineBeat?.letters) {crossed=true;break;}
    }
    assert.equal(crossed,!!wings);
    if (!wings) assert.ok(s.player.swimming && !m.trampBowl.active);
  }
});

for (const focus of [false,true]) test((focus ? 'focus' : 'open play')+' leaves water at the old hull for swimmers, sights and prediction',()=>{
  const m=room(90,focus,focus);
  m.setWalls(roof);
  const c=course(m), z=bowl.z, down={x:0,y:-1,z:0};
  assert.equal(m.snapshot().trampBowl,undefined);
  assert.equal(trampFloor(c),null);
  close(waterSurface(c,0,z,4),openWater(c,0,z));
  assert.equal(trampRay({x:0,y:8,z},down,20,trampFloor(c)),null);
  assert.equal(surfaceHit({x:0,y:8,z},down,20,[],0,STAGE_HALF,null,m.slab,[],m.trampY),null);
  const rim=z+bowl.outer-.25;
  assert.ok(edgeProximity(m.slab,0,rim,true)>0);
  assert.equal(edgeProximity(m.slab,0,rim,false),0);
  const falling={alive:true,x:0,z,y:3,vy:-10};
  assert.equal(fallDepth(falling,100,true,true),null);
  assert.ok(fallDepth(falling,100,true,false)>0);
  const s=join(m,z,2), commands=[];
  s.player.onGround=false;
  const start={...s.player}, clock=m.now();
  for (let n=1;n<=HZ*2;n++) {
    const cmd=input(n);
    commands.push(cmd);
    m.input(s.player.seat,[cmd]);
    m.step();
    assert.ok(!s.player.trampoline && !s.player.onGround);
    if (s.player.seaTicks) break;
  }
  assert.ok(s.player.swimming && s.player.seaTicks);
  const replay=reconcile(start,commands,0,[],0,roof,false,null,STAGE_HALF,null,null,[],clock,focus);
  const stale=focus && reconcile(start,commands,0,[],0,roof,false,null,STAGE_HALF,null,null,[],clock,true,new Trampoline([],bed));
  for (const k of ['x','y','z','vy']) {
    close(replay.player[k],s.player[k]);
    if (stale) close(stale.player[k],s.player[k]);
  }
});

test('a shallow meteor wake on the walkway does not swallow the jump input',()=>{
  const z=-14.5;
  const c={...voyage(epoch/1000+90,false,true),surge:{x:29,z:4,dt:Math.hypot(29,z-4)/7.5}};
  const depth=deckWaterLevel(c,0,z)-WALK.y;
  assert.ok(depth>.5 && depth<1);
  const start={...spawn(0),x:0,y:WALK.y+CFG.eyeHeight,z,onGround:true};
  const next=move(start,input(1,180,1,true),[],DT,roof,false,null,STAGE_HALF,null,null,c,new Trampoline([],bed));
  assert.ok(!next.swimming && next.vy>8 && feet(next)>WALK.y);
  // Farther out, the second hull parts the crest. The rider meets the
  // drawn waterline in the channel, even at the peak of the swell.
  const edge=bowl.z+bowl.outer+.5, high={...c,surge:{x:0,z:edge-11,dt:11/7.5}};
  const crest=openWater(high,0,edge);
  const surface=waterSurface(high,0,edge,next.y);
  assert.ok(surface<crest);
  close(surface,trampWater(0,edge,trampFloor(high),crest));
});

test('the facing lip lets a standing player double jump back across the glass',()=>{
  const m=room(94);
  const s=join(m,bowl.z+bowl.half+.35,trampFloor(course(m))+bowl.lip);
  let landed=false;
  for (let seq=1;seq<=HZ*2;seq++) {
    m.input(s.player.seat,[input(seq,0,1,seq===1 || seq===25)]);
    m.step();
    assert.ok(!s.player.seaTicks);
    if (s.player.onGround || s.player.swimming) {
      landed=s.player.z > -WALK.railAt;
      break;
    }
  }
  assert.ok(landed);
});

test('double jump, A B C on the big bed, then a number on the little one',()=>{
  const m=room(), s=join(m,-14.5,WALK.y);
  const heard=[], watch=trickWatch(()=>assert.fail('alphabet ranked as a number'));
  for (let n=0;n<600;n++) {
    // Turn on B, fly home from C and jump on the numbered bed.
    const home=n>=316, ready=home && s.player.trampolineBeat?.phase==='ready';
    m.input(s.player.seat,[input(n+1,home?0:180,+(n<110 || (home && !ready)),n===0 || n===24 || ready)]);
    m.step();
    assert.ok(!s.player.seaTicks && !s.player.swimming);
    for (const call of watch(m.seats)) heard.push(...call.keys);
    if (heard.length===4) break;
  }
  assert.deepEqual(heard,['abc-A','abc-B','abc-C','n-1']);
  assert.ok(Math.hypot(s.player.x,s.player.z)<main.half && m.trampoline.active);
  assert.equal(s.player.trampolineBeat.letters,undefined);
});

test('release forward over the big bed and stay for a full alphabet, then A again',()=>{
  const m=room(96), s=join(m,-14.5,WALK.y);
  const watch=trickWatch(), heard=[];
  for (let n=0;n<95*HZ && heard.length<27;n++) {
    m.input(s.player.seat,[input(n+1,180,+(n<110),n===0 || n===24)]);
    m.step();
    for (const call of watch(m.seats)) {
      assert.equal(call.game,'alphabet');
      assert.equal(call.count,heard.length+1);
      assert.equal(m.snapshot().players[s.player.seat].trampolineBeat.letters,call.count);
      heard.push(call.keys[0]);
    }
  }
  assert.deepEqual(heard,[...'ABCDEFGHIJKLMNOPQRSTUVWXYZA'].map(ch=>'abc-'+ch));
});

test('the alphabet has two words per letter, with matching sounds on wide and narrow screens',()=>{
  assert.equal(alphabetLines.size,78);
  assert.equal(letterFor(0),null);
  assert.equal(letterFor(27),letterFor(1));
  assert.equal(letterFor(1).examples[0].phones,'ænt');
  assert.equal(letterFor(17).examples[0].phones,'kwɪz');
  assert.equal(letterFor(24).examples[1].phones,'fɑks');
  for (let n=1;n<=26;n++) {
    const {letter,examples,key}=letterFor(n);
    assert.equal(alphabetLines.get(key).text,letter);
    assert.equal(examples.length,2);
    assert.notEqual(examples[0].word,examples[1].word);
    for (const e of examples) {
      assert.equal(alphabetLines.get(e.key).text,e.word);
      assert.ok((e.last ? e.word.slice(e.letters) : e.word.slice(0,e.letters)).includes(letter.toLowerCase()));
    }
    for (const [w,h] of [[128,238],[195,422],[320,180],[640,360]]) {
      const plan = bounceCounter(n,w,h,4,true);
      assert.equal(plan.letter,letter);
      assert.deepEqual(plan.sides.map(s=>s.line),examples.map(e=>e.word));
      const ink = (part,phase) => {
        const painted=[];
        part.draw((x,y,z,a,b,color)=>{
          assert.ok(Number.isFinite(x+y+z+a+b+color) && a>0 && b>0);
          assert.ok(w/2-x-a>=0 && w/2-x<=w && h/2-y-b>=0 && h/2-y<=h);
          painted.push(x,y,z,a,b,color);
        },{phase,progress:.9},true);
        assert.ok(painted.length);
        return painted;
      };
      for (const part of [plan,...plan.sides]) assert.deepEqual(ink(part,'rise'),ink(part,'compress'));
    }
  }
});

test('players press only their own cloth, with independent spectator and saved states',()=>{
  const m=room();
  const a=join(m,0,0), b=join(m,bowl.z,trampFloor(course(m)));
  a.player.x = 1;
  const rest=m.snapshot();
  assert.deepEqual(rest.trampBowl,[]);
  assert.ok(!m.flight()?.trampBowl);
  for (let i=1;i<=12;i++) {
    m.input(a.player.seat,[input(i)]);
    m.input(b.player.seat,[input(i)]);
    m.step();
  }
  assert.ok(a.player.trampoline && b.player.trampoline);
  const both=m.snapshot(), kept=m.flight();
  for (const [name,g,other] of [['trampBowl',bed,a],['trampoline',main,b]]) {
    const h=trampolineHeight(both[name],g.x,g.z,g);
    assert.ok(h<-.05);
    close(trampolineHeight(sampleTrampoline([rest,both],6,name),g.x,g.z,g),h/2);
    assert.deepEqual(kept[name],both[name]);
    const idle=new Trampoline([],g);
    idle.step([other.player],DT);
    assert.deepEqual(idle.snapshot(),[]);
  }
  assert.notDeepEqual(both.trampBowl,both.trampoline);
  const rejoined=room(119);
  rejoined.resume(kept);
  assert.deepEqual(rejoined.snapshot().trampBowl,both.trampBowl);
  const s = rejoined.seats[rejoined.join()];
  assert.ok(rejoined.restorePose(s,m.returnPose(b.player)));
  close(feet(s.player),trampFloor(course(rejoined)));
  const saved=m.returnPose(b.player);
  m.setFocusedBowl(true);
  assert.ok(!b.player.trampoline && !a.player.trampoline);
  assert.ok(b.player.alive && Math.hypot(b.player.x,b.player.z)<WALK.inner);
  assert.equal(m.snapshot().trampBowl,undefined);
  assert.equal(m.restorePose(b,saved),false);
  m.resume(kept);
  assert.equal(m.snapshot().trampBowl,undefined);
  m.setFocusedBowl(false);
  assert.deepEqual(m.snapshot().trampBowl,[]);
});

test('the spring guard stays pinned and Tidepool stays centred on the moving cloth',()=>{
  const other=videotramp([],7);
  const mat=new Trampoline([],bed);
  mat.press(0,bed.z,-350);
  for (let i=0;i<8;i++) mat.step([],DT);
  const rest=videotramp([],8,bed), cloth=videotramp(mat,8,bed);
  assert.notEqual(cloth,rest);
  assert.equal(videotramp([],7),other);
  assert.ok(cloth[1]<-.1);
  const skin=skinOf(cloth);
  assert.deepEqual([...skin.slice(0,3)],[8,.5,.5]);
  const edge=bed.half-bed.springs;
  for (let i=0;i<cloth.length;i+=6) {
    const x=cloth[i], z=cloth[i+2];
    close(cloth[i+1],trampolineHeight(mat,x+bed.x,z+bed.z));
    assert.ok(Math.hypot(x,z)<=edge+.001);
  }
  const frame=bowlTrampolineMat(mat,12,true,true,bed);
  for (let i=0;i<frame.length;i+=6) {
    if (Math.hypot(frame[i],frame[i+2])>edge+.001) assert.ok(frame[i+1]>=0);
  }
});

test('a short jump falls in the channel and a swimmer cannot walk through the hull',()=>{
  const c=voyage(epoch/1000+90,false,true), mat=new Trampoline([],bed);
  let p={...spawn(0),x:0,z:-WALK.outer-.5,y:WALK.y+CFG.eyeHeight,vy:-1,onGround:false};
  for (let seq=1;seq<=HZ*3;seq++) {
    p=move(p,input(seq,180,p.swimming ? 1 : 0),[],seq/HZ,roof,false,null,STAGE_HALF,null,null,c,mat);
    assert.ok(!p.trampoline && !p.onGround);
    assert.ok(Math.hypot(p.x,p.z-bowl.z)>trampRadius(p.y-trampFloor(c)));
    assert.ok(Number.isFinite(p.y));
  }
  assert.ok(p.seaTicks && p.swimming);
  assert.equal(mat.active,false);
  // Approach the high wall from the channel at speed, before submerging.
  p={...spawn(0),x:0,z:bowl.z+bowl.outer+.5,y:2,vz:-18,onGround:false};
  for (let seq=1;seq<=12;seq++) {
    p=move(p,input(seq,180,1),[],seq/HZ,roof,false,null,STAGE_HALF,null,null,c,mat);
    assert.ok(!p.onGround && !inTrampBowl(p.x,p.z));
  }
});

test('the open bowl keeps the heaving bed dry and above the displaced water mesh',()=>{
  const sea=oceanGrid(), y=[];
  for (const age of [2,8,17,48,98,TIP_PEAK]) {
    const c=voyage(epoch/1000+age,false,true), floor=trampFloor(c);
    y.push(floor);
    assert.equal(waterSurface(c,0,bed.z,floor+CFG.eyeHeight),-Infinity);
    const mesh=sea.update(c,{x:0,y:6,z:bed.z},true,floor);
    let count=0, foam=0;
    for (let i=0;i<mesh.length;i+=6) {
      const r=Math.hypot(mesh[i]-bed.x,mesh[i+2]-bed.z);
      if (r<bed.half) {
        count++;
        assert.ok(mesh[i+1]<floor-bed.dip);
      }
      if (Math.abs(r-bowl.outer)<1.5) foam=Math.max(foam,mesh[i+5]);
    }
    assert.ok(count>0);
    if (age===98) assert.ok(foam>.5);
  }
  const travel=Math.max(...y)-Math.min(...y);
  assert.ok(travel>.1 && travel<=2*bowl.heave);
});

test('rays meet the coping and floor separately and a Rox rebounds on a closed-court tide',()=>{
  const m=room(FULL_AT+1), floor=trampFloor(course(m));
  const owner=m.join(), down={x:0,y:-1,z:0};
  const depth=x=>surfaceHit({x,y:floor+8,z:bowl.z},down,10,[],0,STAGE_HALF,null,m.slab,[],floor)?.t;
  close(depth(0),8);
  close(depth(bowl.half+.2),8-bowl.lip);
  assert.equal(depth(bowl.outer+.5),undefined);
  const edge=bowl.z+bowl.outer+.5;
  const aim=(z,max)=>surfaceHit({x:0,y:floor+1,z:edge},{x:0,y:0,z},max,[],0,STAGE_HALF,null,m.slab,[],floor);
  close(aim(-1,1).t,.5);
  assert.ok(!aim(-1,.2) && !aim(1,1));
  m.rockets.push({x:0,y:floor+.05,z:bowl.z,dir:down,owner,born:m.tick,id:18,rox:true});
  m.stepRockets();
  assert.equal(m.rockets.length,1);
  assert.equal(m.rockets[0].dir.y,1);
  assert.ok(m.trampBowl.active && !m.trampoline.active);
});

test('two first landings a few ticks apart give the rider one A, then both words',async()=>{
  const { trickVoice } = await import('../trick-voice.mjs');
  const heard=[];
  const sfx={ready:true,limiter:{},audio:{currentTime:0},speech({key}){
    const sound={key};
    heard.push(sound);
    return {time:()=>0,at:()=>{},stop(){sound.stopped=true;}};
  }};
  const prepareLetter=key=>({buffer:{key,duration:.3}});
  const voice=trickVoice(sfx,{localSeat:()=>0,prepareLetter});
  const other={seat:1,game:'alphabet',kind:'count',count:1,keys:['abc-A']};
  const land={alive:true,life:1,trampolineBeat:{phase:'compress',letters:0,rebounds:0}};
  const up={...land,trampolineBeat:{phase:'rise',progress:.1,launch:32,letters:1,rebounds:1}};
  voice.hear({...other,count:9,keys:['abc-I']},0);
  voice.bounce(50,land);
  assert.ok(heard[0].stopped);
  voice.hear(other,163);
  for (const ms of [200,550,900]) {
    sfx.audio.currentTime=ms/1000;
    voice.bounce(ms,up);
  }
  assert.deepEqual(heard.map(h=>h.key),['abc-I','abc-A','abc-A-ant','abc-A-ape']);
  voice.bounce(950,null);
  voice.bounce(1000,land);
  voice.bounce(1060,null); // stepped off before launching
  voice.hear(other,1100);
  assert.equal(heard.at(-1).key,'abc-A');
});

test('both rims share the voice switch, while a local letter takes priority over remote math',async()=>{
  const { trampolineSpeaker } = await import('../trampoline-clock.mjs');
  const { trickVoice } = await import('../trick-voice.mjs');
  const heard=[];
  const sfx={ready:true,limiter:{},audio:{currentTime:0},speech({key},at,{refDistance}){
    const line={key,at,refDistance};
    heard.push(line);
    return {time:()=>0,at:()=>{},stop(){line.stopped=true;}};
  }};
  const prepare=key=>({buffer:{key,duration:.3}});
  const speaker=trampolineSpeaker(trickVoice(sfx,{localSeat:()=>0,prepare,prepareLetter:prepare}));
  const rider={alive:true,life:1,x:0,z:bed.z,y:18,
    trampolineBeat:{phase:'rise',progress:.12,launch:32,letters:2,rebounds:2,streak:0}};
  const call={seat:1,game:'bounce',kind:'count',count:1,keys:['n-1']};
  speaker.setMat(main,bed);
  speaker.hear(call,0);
  assert.equal(heard[0].at,speaker.at);
  assert.equal(speaker.near(rider),true);
  for (const ms of [50,400,750]) {
    sfx.audio.currentTime=ms/1000;
    speaker.bounce(ms,rider,null,1);
    speaker.hear(call,ms);
  }
  assert.ok(heard[0].stopped);
  assert.deepEqual(heard.map(x=>x.key),['n-1','abc-B','abc-B-bat','abc-B-bee']);
  assert.deepEqual(heard.map(x=>x.refDistance),[6,18,18,18]);
  assert.ok(heard.slice(1).every(x=>x.at.z<bed.z));
  speaker.toggle();
  assert.ok(heard.at(-1).stopped);
  speaker.setMat(null,bed);
  const other={...call,game:'alphabet',keys:['abc-A']};
  assert.equal(speaker.hear(other,1000),true);
  assert.equal(heard.length,4);
  speaker.toggle();
  speaker.hear(other,1100);
  assert.equal(heard[4].key,'abc-A');
  assert.equal(heard[4].refDistance,6);
  assert.ok(heard[4].at.z<bed.z);
});
