import test from 'node:test';
import assert from 'node:assert/strict';
import { flowerCry, FlowerMusic } from '../flower-music.mjs';
import { flowerScore, HELLO, syllable } from '../flower-score.mjs';
import { flowerPose } from '../flower-rig.mjs';
import { drawFlower, FLOWER_COUNT, plantFlower } from '../freaky-flower.mjs';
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
      connect:node=>node,playbackRate:{},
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
  const {audio}=orchestra(), words=new Set();
  let beat=Infinity;
  for(let n=1;n<=FLOWER_COUNT;n++) {
    const f=plantFlower(10,n), score=flowerScore(n);
    assert.ok(score.beat<beat);
    beat=score.beat;
    words.add(score.words);
    assert.equal(score.jaw.length,40);
    const t=HELLO+score.jaw.indexOf(Math.max(...score.jaw))/40;
    assert.ok(flowerPose(f,10+t).talk>.37);
    assert.equal(syllable(score,0),0);
    assert.equal(flowerPose(f,12).talk,0);
    for (const kind of ['windup','yelp','fall']) {
      const data=flowerCry(audio,n,kind).getChannelData(0);
      const rms=Math.sqrt(data.reduce((s,v)=>s+v*v,0)/data.length);
      assert.ok(rms>.13 && rms<.42,n+' '+kind+' '+rms);
      assert.ok(Math.abs(data[0])<.001 && Math.abs(data.at(-1))<.01);
    }
  }
  assert.equal(words.size,FLOWER_COUNT);
  assert.equal(flowerScore(0),null);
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
