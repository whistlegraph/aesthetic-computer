import test from 'node:test';
import assert from 'node:assert/strict';
import {runInNewContext} from 'node:vm';
import {frameBootstrap} from '../../public/oskie/runtime.mjs';

function player(files, getGamepads = () => []) {
  const parent={}, events={}, decoded=[], started=[], input=[], timers=new Set();
  let worker;
  const canvas={style:{}, addEventListener(){}, transferControlToOffscreen:()=>({})};
  const frame={
    parent, addEventListener(k,fn){events[k]=fn;},
    innerWidth:640, innerHeight:480, Blob, atob, URL:{createObjectURL:()=>''},
    document:{body:{style:{},append(){}},createElement:()=>canvas},
    navigator:{getGamepads},
    setInterval(fn){timers.add(fn);return fn;}, clearInterval(fn){timers.delete(fn);},
    Worker:class {constructor(){worker=this;} postMessage(d){if(d.type==='input')input.push(d);} terminate(){}},
    AudioContext:class {
      currentTime=6;
      state='running';
      decodeAudioData(bytes) {
        const id=new Uint8Array(bytes)[0];
        decoded.push(id);
        return id===1?Promise.reject(Error('invalid')):Promise.resolve({duration:id});
      }
      createBufferSource() {
        return {connect:gain=>gain, start(...args){started.push({args,source:this});},disconnect(){}};
      }
      createGain(){return {gain:{},connect(){},disconnect(){}};}
      close(){this.state='closed';}
    },
  };
  runInNewContext('('+frameBootstrap+')("worker")',frame);
  events.message({source:parent,ports:[{close(){}}],data:{type:'start',bundle:{files}}});
  return {decoded,started,events,input,timers,close:events.pagehide,
    unlock:()=>events.keydown({code:'Space',preventDefault(){}}),
    send:(opts={})=>worker.onmessage({data:{type:'sample',name:'sound.mp3',volume:.5,offset:2,duration:1,...opts}})};
}

test('the canvas polls only connected pads and clears the final button state', () => {
  let pads=[], reads=0;
  const p=player({},()=>{reads++;return pads;});
  assert.equal(p.timers.size,0);
  p.unlock();
  assert.equal(reads,1, 'key input does not poll a controller');
  pads=[{axes:[],buttons:[{pressed:true}]}];
  p.events.gamepadconnected();
  assert.equal(p.timers.size,1);
  assert.equal(p.input.at(-1).pads[0].down[0],'A');
  pads=[];
  p.events.gamepaddisconnected();
  assert.equal(p.input.at(-1).pads.length,0);
  assert.equal(p.timers.size,0);
});

const clip=id=>({base64:Buffer.from([id]).toString('base64'),type:'audio/mpeg'});
const flush=()=>new Promise(resolve=>setImmediate(resolve));

test('a gesture unlocks audio and only bounded cuts from this package are played',async()=>{
  const p=player({'sound.mp3':clip(19),'bad.mp3':clip(1),'long.mp3':clip(40),
    'big.mp3':{type:'audio/mpeg',base64:'A'.repeat(300004)},'source.mjs':{type:'text/javascript',text:'source'}});
  p.send();
  assert.equal(p.decoded.length,0);
  p.unlock();
  for(const invalid of [{name:'__proto__'},{name:'https://example.com/wave'},{name:'big.mp3'},
    {name:'source.mjs'},{offset:-.1},{volume:2},{duration:2.1},{volume:NaN},{duration:Infinity}]) p.send(invalid);
  assert.equal(p.decoded.length,0);
  p.send({name:'bad.mp3'}); p.send({name:'long.mp3'}); p.send({offset:20}); p.send();
  await flush();
  assert.deepEqual(p.decoded,[1,40,19]);
  assert.equal(p.started.length,1);
  assert.deepEqual(p.started[0].args,[6,2,1]);
  p.close();
});
test('concurrent playback is bounded and a closing game cannot leak delayed samples',async()=>{
  const p=player({'sound.mp3':clip(19)});
  p.unlock();
  for(let i=0;i<24;i++) p.send();
  await flush();
  assert.equal(p.started.length,8);
  p.started[0].source.onended();
  p.send();
  await flush();
  assert.equal(p.started.length,9);
  p.started[1].source.onended();
  p.send();
  p.close();
  await flush();
  assert.equal(p.started.length,9);
  assert.deepEqual(p.decoded,[19]);
});
