import assert from 'node:assert/strict';
import test from 'node:test';
import {MatClock, matStrikeTick, scheduleMatRelease} from '../trampoline-clock.mjs';
import {command} from '../net.mjs';

test('two monotonic clocks with unrelated origins converge through asymmetric packet jitter', t=>{
  const errors=[];
  for(const [epoch,base] of [[91000,41],[5120000,78]]) {
    const clock=new MatClock(), step=1000/60;
    let maxError=0, worstRtt=0;
    for(let n=1;n<=160;n++) {
      const serverMs=n*103.23, out=base+Math.sin(n*2.1)*15, back=base+Math.sin(n*3.5)*19;
      worstRtt=Math.max(worstRtt,out+back);
      const echo=n%9===0, receive=epoch+serverMs+back;
      clock.hear(Math.floor(serverMs/step),receive,echo?out+back:2*base,60,echo);
      if(n<20) continue;
      const input=receive+16.7;
      const error=Math.abs(clock.tick(input)-(input-epoch)/step)*step;
      maxError=Math.max(error,maxError);
      assert(Math.abs(clock.tick(input+.8)-clock.tick(input)-.048)<1e-7);
    }
    errors.push(maxError.toFixed(1));
    t.diagnostic('RTT up to '+worstRtt.toFixed(0)+'ms, maximum input-time error '+maxError.toFixed(1)+'ms');
    assert(maxError<26);
    clock.reset(); assert.equal(clock.tick(550),null);
  }
  assert.equal(errors.length,2);
});

test('only button-up commands carry release stamps and measured delay grants a bounded rewind',()=>{
  const raw={seq:1,fwd:0,right:0,yaw:0,pitch:0,buttons:0,matReleaseTick:92.4};
  assert.equal(command(raw).matReleaseTick,92.4);
  for(const ext of [{buttons:1},{matReleaseTick:Infinity},{matReleaseTick:-1}])
    assert.equal(command({...raw,...ext}).matReleaseTick,undefined);
  assert.equal(matStrikeTick(92.4,100,{rtt:174,jitter:12}),92.4);
  assert.equal(matStrikeTick(10,100,{rtt:2000,jitter:500}),88);
  assert.equal(matStrikeTick(10,100,{rtt:10,jitter:1}),96);
  assert.equal(matStrikeTick(200,100,{rtt:20,jitter:0}),101);
});

test('one audible release cue per contact, aligned with the centre of the green band', () => {
  const calls = [], sfx = {ready:true,audio:{currentTime:0},voice:(f,d,v)=>calls.push(v.at)};
  let cursor = null;
  for (let tick=1; tick<=27; tick++) cursor=scheduleMatRelease(cursor,{origin:100},tick,1000,60,sfx);
  assert.equal(calls.length,1);
  assert(Math.abs(calls[0]-7/60)<.0001);
  assert.equal(scheduleMatRelease(cursor,null,null,1000,60,sfx),null);
});
