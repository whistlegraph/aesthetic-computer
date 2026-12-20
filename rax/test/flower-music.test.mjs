import test from 'node:test';
import assert from 'node:assert/strict';
import { flowerCry, FlowerMusic } from '../flower-music.mjs';
import { flowerScore, HELLO, syllable, flowerTempo, howlLength } from '../flower-score.mjs';
import { flowerPose } from '../flower-rig.mjs';
import { drawFlower, FLOWER_COUNT, plantFlower, strikeFlower, flowerMouth, flowerTargets } from '../freaky-flower.mjs';
import { protestLines } from '../flower-lines.mjs';
import { flowerDome, flowerLights } from '../flower-dome.mjs';
import { skyDome } from '../sky-dome.mjs';
import { bowlLights, stoneGlow, unlit } from '../bowl-light.mjs';

function orchestra() {
  const samples=[], notes=[];
  const gain=()=>({gain:{setTargetAtTime(v){this.value=v;}},connect(node){return node;}});
  const audio={
    currentTime:42,
    createGain:gain,
    createBuffer(_,count,rate) {
      const data=new Float32Array(count);
      return {duration:count/rate,getChannelData:()=>data};
    },
    createBufferSource:()=>({
      connect:node=>node,playbackRate:{steps:[],setValueAtTime(rate,at){this.steps.push({rate,at});}},
      start(at,offset,length){samples.push({at,offset,length,src:this});},
      stop(at){this.stopped=at;},
    }),
  };
  const sfx={audio,output:gain(),ready:true,
    positionedOutput:(point,distance,bus)=>{assert.equal(point.z,3);return bus;},
    voice:(hz,duration,options)=>notes.push({hz,duration,...options}),
    noise:()=>{},
  };
  const music=new FlowerMusic(sfx);
  music.bank={duration:FLOWER_COUNT};
  return {audio,notes,samples,sfx,music};
}
const mouth=()=>({x:0,y:5,z:3});

test('each live FF sings its own line and moves its jaw without audio',()=>{
  const {audio}=orchestra(), words=new Set(), tunes=new Set();
  let beat=Infinity;
  for(let n=1;n<=FLOWER_COUNT;n++) {
    const f=plantFlower(10,n), score=flowerScore(n);
    if (n<=16) assert.ok(score.beat<beat);
    assert.ok(score.beat>=60/142 && score.beat<=60/112);
    beat=score.beat;
    words.add(score.words);
    tunes.add(score.call.map(note=>score.root+note).join(','));
    assert.equal(score.jaw.length,40);
    const t=HELLO+score.jaw.indexOf(Math.max(...score.jaw))/40;
    assert.ok(flowerPose(f,10+t).talk>.37);
    assert.equal(syllable(score,0),0);
    assert.equal(flowerPose(f,12).talk,0);
    for (const kind of ['windup','yelp','howl','fall','ow','ouch','oof','twang']) {
      const data=flowerCry(audio,n,kind).getChannelData(0);
      const rms=Math.sqrt(data.reduce((s,v)=>s+v*v,0)/data.length);
      assert.ok(rms>(kind==='twang' ? .11 : .13) && rms<.42,n+' '+kind+' '+rms);
      assert.ok(Math.abs(data[0])<.001 && Math.abs(data.at(-1))<.01);
    }
  }
  assert.equal(words.size,FLOWER_COUNT);
  assert.equal(tunes.size,FLOWER_COUNT);
  assert.equal(flowerScore(0),null);
});

test('one spatial voice follows the growing and turning mouth, then the stem plucks at its own position',()=>{
  const {music,sfx}=orchestra(), pans=[], f=plantFlower(0,1);
  sfx.positionedOutput=(point,distance,bus,model)=>{
    assert.equal(model,'HRTF');
    const axis=()=>({cancelScheduledValues(){},setTargetAtTime(value){this.value=value;}});
    const pan={point,positionX:axis(),positionY:axis(),positionZ:axis()};
    pans.push(pan);
    return pan;
  };
  const tick=t=>{
    const frame={}, stem=flowerTargets(f,t,frame).at(-1);
    const point=flowerMouth(f,t,frame);
    music.sync(f,t,()=>point,false,undefined,undefined,stem);
    return {point,stem};
  };
  const start=tick(HELLO);
  const position=()=>({x:pans[0].positionX.value,y:pans[0].positionY.value,z:pans[0].positionZ.value});
  assert.deepEqual(position(),start.point);
  f.gaze={yaw:1,pitch:0,x:5,y:2,z:-2};
  const turn=tick(.9);
  assert.equal(pans.length,1);
  assert.ok(turn.point.y>start.point.y);
  assert.notEqual(turn.point.x,start.point.x);
  assert.deepEqual(position(),turn.point);
  f.hp.fill(0,0,4);
  f.hit.fill(1,0,4);
  f.hit[4]=2;
  const {stem}=tick(2);
  assert.equal(pans.length,2);
  assert.deepEqual(pans[1].point,{x:stem.x,y:stem.y,z:stem.z});
});

test('ordinary hits vary by part and health, repeated snapshots and rapid fire leave room for the break',()=>{
  const {music,samples}=orchestra(), f=plantFlower(0,7);
  const hit=(part,t,hp)=>{
    f.hit[part]=t;
    f.hp[part]=hp;
    music.sync(f,t,mouth);
  };
  music.sync(f,3,mouth);
  hit(0,3.1,4);
  music.sync(f,3.11,mouth);
  hit(0,3.17,3);
  assert.equal(samples.length,1);
  hit(0,3.31,2);
  assert.equal(samples.length,2);
  assert.notEqual(samples[0].src.playbackRate.value,samples[1].src.playbackRate.value);
  hit(0,3.37,0);
  music.sync(f,3.38,mouth);
  assert.equal(samples.length,3);
  f.hp[1]=f.hp[2]=0;
  f.hit[1]=f.hit[2]=2;
  hit(3,4,3);
  hit(3,4.1,0);
  hit(4,4.8,1);
  hit(4,5,0);
  assert.deepEqual(samples.map(s=>s.src.buffer.duration),[.16,.16,.24,.21,.56,.28,.28]);
  assert.ok(samples.at(-1).src.playbackRate.value<samples.at(-2).src.playbackRate.value);
  const late=orchestra();
  late.music.sync(f,7,mouth);
  assert.equal(late.samples.length,0);
});

test('No and Help me alternate on the room clock, each with four pitches and one jaw track',()=>{
  const {music,samples}=orchestra();
  music.protests={duration:protestLines.length};
  let f=plantFlower(0,1);
  for (const [t,word] of [[2,'No!'],[4,'Help me!']]) {
    f=strikeFlower(f,0,t);
    music.sync(f,t,mouth);
    f=strikeFlower(f,0,t+.1);
    music.sync(f,t+.1,mouth);
    const spoken=samples.filter(s=>s.src.buffer===music.protests);
    assert.equal(spoken.length,t/2);
    const {src,offset,length}=spoken.at(-1);
    assert.equal(protestLines[offset][0],word);
    assert.equal(length,.95);
    assert.equal(src.playbackRate.steps.length,4);
    assert.equal(new Set(src.playbackRate.steps.map(p=>p.rate)).size,4);
    const quiet={...f,protest:null};
    assert.ok([.37,.4,.43,.46,.49,.52,.55,.58,.61].some(age=>
      flowerPose(f,t+age).talk>flowerPose(quiet,t+age).talk+.1));
  }
  music.clear();
  music.sync(f,10,mouth);
  assert.equal(samples.filter(s=>s.src.buffer===music.protests).length,2);
});

test('one greeting per sprout, one inhale per throw, one voice per petal',()=>{
  const {music,samples,notes,audio}=orchestra();
  const f=plantFlower(7,9);
  const tick=t=>music.sync(f,7+t,mouth);
  tick(.02);
  tick(HELLO-.1);
  tick(HELLO);
  tick(HELLO-.014);
  assert.equal(samples.length,1);
  assert.equal(samples[0].offset,8);
  assert.ok(Math.abs(samples[0].at-audio.currentTime-.1)<1e-5);
  f.charge={at:8,windup:.7};
  tick(1.2);
  tick(1.4);
  assert.equal(samples.length,2);
  assert.ok(Math.abs(samples[1].src.playbackRate.value*.7-1)<1e-6);
  assert.ok(Math.abs(samples[1].length*.7-.5)<1e-6);
  delete f.charge;
  f.hp[0]=0; f.hit[0]=8.7;
  tick(1.7);
  tick(1.71);
  assert.ok(samples[1].src.stopped);
  assert.equal(samples.length,3);
  assert.equal(samples[2].src.buffer.duration,.24);
  const before=notes.length;
  f.hp.fill(0);f.hit.fill(9);
  tick(2);
  assert.equal(notes.length,before+4);
  tick(2.25);
  tick(5);
  assert.equal(notes.length,before+4);
  music.sync(plantFlower(12,10),12+HELLO,mouth);
  assert.equal(samples.at(-1).offset,9);
  assert.ok(samples[0].src.stopped);
});

test('late join, slow download, mute and resume do not replay earlier bars or speech',()=>{
  const {music,sfx,samples,notes}=orchestra();
  const f=plantFlower(0,16);
  f.hp[0]=0; f.hit[0]=.4;
  music.sync(f,5,mouth);
  const count=notes.length;
  music.sync(f,90,mouth);
  assert.ok(notes.length-count<=4);
  assert.equal(samples.length,0);
  const {mix}=music.run;
  sfx.ready=false;
  music.sync(f,90.3,mouth);
  assert.equal(mix.gain.value,0);
  assert.equal(music.run,null);
  sfx.ready=true;
  const fresh=plantFlower(101,1);
  const bank=music.bank;
  music.bank=null;
  music.prepare=()=>{};
  music.sync(fresh,101+HELLO-.01,mouth);
  music.bank=bank;
  music.sync(fresh,101+HELLO+.4,mouth);
  assert.equal(samples.length,0);
  music.sync(null,102);
  assert.equal(music.run,null);
});

test('techno follows the rig pulse without jumping beats or moving targets',()=>{
  const {music,notes}=orchestra(), f=plantFlower(0,1), score=flowerScore(1);
  assert.equal(flowerTempo(score,NaN),flowerTempo(score,0));
  assert.ok(flowerTempo(score,145)>flowerTempo(score,70));
  assert.ok(flowerTempo(flowerScore(16),220)<=176);
  const seconds=score.beat*4;
  const pose=flowerPose(f,seconds+.25);
  const sync=(t,bpm)=>music.sync(f,t,mouth,false,bpm);
  for(let i=0;i<120;i++) sync(i*seconds/120,72);
  const base=sync(seconds,72);
  assert.ok(Math.abs(base-4)<1e-8);
  assert.equal(notes.filter(n=>n.type==='sine' && n.hz===169).length,5); // four beats and the next downbeat
  const count=notes.length;
  assert.equal(sync(seconds,148),base);
  assert.equal(sync(seconds-.05,70),base);
  assert.equal(notes.length,count);
  const faster=sync(seconds+.25,148);
  assert.ok(faster>base+.25/score.beat && faster<base+.25*flowerTempo(score,148)/60);
  assert.equal(flowerLights(f,seconds+.25,false,faster).beat,faster);
  assert.equal(flowerLights(f,seconds+.25,true,faster).beat,0);
  assert.deepEqual(pose,flowerPose(f,seconds+.25));
});

test('a second pane picks up the beat without repeating the greeting',()=>{
  const {music,samples}=orchestra(), f=plantFlower(0,5);
  const previous=1.21;
  assert.equal(music.sync(f,HELLO,mouth,false,75,previous),previous);
  assert.ok(music.sync(f,HELLO+.03,mouth,false,78,previous)>previous);
  assert.equal(samples.length,0);
});

test('a throw opens the jaw and sustains one cry until the next warning or break',()=>{
  const {music,samples}=orchestra(), f={...plantFlower(0,13),gaze:{seat:0},spit:3};
  const howl=howlLength(flowerScore(f.number));
  const tick=t=>music.sync(f,t,mouth);
  tick(3.01);
  tick(3.08);
  assert.equal(samples.length,1);
  assert.equal(samples[0].src.buffer.duration,.85);
  assert.ok(Math.abs(samples[0].src.playbackRate.value*howl-.85)<1e-6);
  assert.ok(flowerPose(f,3.15).howl>.5);
  f.charge={at:3.3,windup:.5};
  tick(3.31);
  assert.ok(samples[0].src.stopped);
  assert.equal(samples[1].src.buffer.duration,1);
  delete f.charge;
  f.spit=3.8;
  tick(3.8);
  assert.equal(samples[2].src.buffer.duration,.85);
  f.hp[3]=0; f.hit[3]=4;
  tick(4.02);
  assert.ok(samples[2].src.stopped);
  assert.equal(samples[3].src.buffer.duration,.56);
  for(let t=4.1;t<10;t+=.02) tick(t);
  assert.equal(samples.length,4);
});

test('a focused flower keeps calling between long-range shots and stops when abandoned',()=>{
  const {music,samples}=orchestra(), f={...plantFlower(0,8),gaze:{seat:0}};
  for(let t=2;t<6;t+=.02) music.sync(f,t,mouth,false,115);
  assert.ok(samples.length>=3 && samples.length<=6);
  assert.ok(samples.every(s=>s.src.buffer.duration===.24));
  const count=samples.length;
  delete f.gaze;
  for(let t=6;t<8;t+=.02) music.sync(f,t,mouth);
  assert.equal(samples.length,count);
});

test('each flower has its own ceiling geometry and a stable reduced-motion sky',()=>{
  const sky=skyDome(183), layouts=new Set();
  for (let n=1;n<=FLOWER_COUNT;n++) {
    const f=plantFlower(0,n), light=flowerLights(f,4,true);
    const [,arcs]=flowerDome(sky,light);
    assert.ok(arcs.every(Number.isFinite));
    layouts.add([arcs.length,arcs[0],arcs[2],arcs[12]].join());
    assert.deepEqual(flowerDome(sky,flowerLights(f,7,true))[1],arcs);
  }
  assert.equal(layouts.size,FLOWER_COUNT);
});

test('the flower sky fades cleanly and leaves the regular dome and Rax Ball alone',()=>{
  const f=plantFlower(3,1), sky=skyDome(183), copy=sky.map(layer=>layer.slice());
  assert.equal(flowerLights(f,3),null);
  assert.equal(flowerLights({...f,number:undefined},4),null);
  assert.equal(flowerDome(sky,null),sky);
  assert.deepEqual(bowlLights(0,null),unlit);
  f.charge={at:4,windup:1};
  const light=flowerLights(f,4.8), still=flowerLights(f,4.8,true);
  assert.ok(light.heat>.8);
  assert.equal(still.heat,0);
  assert.deepEqual(still,flowerLights(f,5.4,true));
  const live=flowerDome(sky,light);
  assert.equal(live.length,3);
  assert.ok(live.every(a=>a.length%18===0 && a.every(Number.isFinite)));
  assert.notDeepEqual(live[0],copy[0]);
  assert.deepEqual(sky,copy);
  const lights=bowlLights(0,null,light);
  assert.ok(lights[6]<-1);
  const out=[];
  stoneGlow(out,.13,5.73,lights);
  assert.ok(out[0]>out[1] && out.every(Number.isFinite));
  const match={ball:{x:.5,y:1,z:8},power:1,kick:.8};
  assert.deepEqual(bowlLights(.5,match,light),bowlLights(.5,match));
  f.hp.fill(0);f.hit.fill(6);
  assert.ok(flowerLights(f,6.3).wave>0);
  assert.equal(flowerLights(f,6.3,true).wave,0);
  assert.equal(flowerLights(f,9.4),null);
});

test('glaze moves with the camera and never moves a vertex or recolours the source',()=>{
  for(let n=1;n<=FLOWER_COUNT;n++) {
    const f=plantFlower(0,n);
    const paint=eye=>{
      const meshes=[];
      drawFlower(m=>meshes.push(m),f,1.2,eye);
      return meshes;
    };
    const base=paint(), front=paint({x:0,y:1.7,z:-10}), side=paint({x:6,y:3,z:0});
    assert.deepEqual(paint(),base);
    assert.notDeepEqual(front,side);
    for(const [j,mesh] of front.entries()) {
      assert.ok(mesh.every((v,k)=>k%6<3 ? v===base[j][k] : v>=0 && v<1.5));
    }
  }
});
