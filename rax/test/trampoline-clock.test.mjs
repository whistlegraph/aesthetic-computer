import assert from 'node:assert/strict';
import test from 'node:test';
import {MatClock, matStrikeTick, scheduleMatBeat} from '../trampoline-clock.mjs';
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

test('new jump edges alone carry stamps and measured delay grants a bounded rewind',()=>{
  const raw={seq:1,fwd:0,right:0,yaw:0,pitch:0,buttons:1,jumpPressed:true,matTapTick:92.4};
  assert.equal(command(raw).matTapTick,92.4);
  for(const ext of [{buttons:0},{jumpPressed:false},{matTapTick:Infinity},{matTapTick:-1}])
    assert.equal(command({...raw,...ext}).matTapTick,undefined);
  assert.equal(matStrikeTick(92.4,100,{rtt:174,jitter:12}),92.4);
  assert.equal(matStrikeTick(10,100,{rtt:2000,jitter:500}),88);
  assert.equal(matStrikeTick(10,100,{rtt:10,jitter:1}),96);
  assert.equal(matStrikeTick(200,100,{rtt:20,jitter:0}),101);
});

test('the audio clock schedules one soft tick per beat even across irregular animation frames',t=>{
  const attacks=[], gains=[], leads=[];
  let now=0;
  const audio={get currentTime(){return 7+now/1000;},getOutputTimestamp(){return {contextTime:7+now/1000-.04,performanceTime:now};}};
  const sfx={audio,ready:true,voice(f,d,v){
    attacks.push(now+1000*(v.at+.04)); gains.push(v.volume); leads.push(v.at);
  }};
  let cursor=null, frame=0;
  for(now=120;now<3120;now+=[12,18,61,7,25,32][frame++%6])
    cursor=scheduleMatBeat(cursor,{origin:0},now*.06,now,60,sfx);
  assert.equal(attacks.length,6);
  for(let i=0;i<attacks.length;i++) assert(Math.abs(attacks[i]-(i+1)*500)<.001);
  assert(Math.max(...gains)<=.046 && Math.min(...leads)>.035);
  assert.equal(scheduleMatBeat(cursor,null,null,now,60,sfx),null);
  t.diagnostic('scheduled '+attacks.length+' audible attacks every 500ms, after correcting for 40ms output buffering; minimum scheduling lead '+Math.round(1000*Math.min(...leads))+'ms');
});
