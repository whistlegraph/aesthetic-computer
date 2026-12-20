import assert from 'node:assert/strict';
import test from 'node:test';
import {MatClock, soundMat} from '../trampoline-clock.mjs';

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

test('both strokes sound once even after letting go and bouncing hands-free', () => {
  const calls=[], sfx={ready:true,matLoad:v=>calls.push(['load',v]),matRebound:(v,p)=>calls.push([v,p])};
  let phase=null;
  const frames = (contact,beat) => {
    for(let i=0;i<6;i++) phase=soundMat(phase,contact,beat,sfx);
  };
  frames({held:false,impact:0},{phase:'ready'});
  frames({held:true,impact:0},{phase:'compress'});
  frames({held:false,impact:0},{phase:'compress'});
  frames(null,{phase:'rise',load:.75,launch:19});
  frames(null,{phase:'fall'});
  frames({held:false,impact:18},{phase:'compress'});
  frames(null,{phase:'rise',load:1,launch:26});
  sfx.ready=false;
  frames({held:false,impact:25},{phase:'compress'});
  frames(null,{phase:'rise',load:1,launch:33});
  assert.deepEqual(calls,[['load',0],[19,.75],['load',18],[26,1]]);
});
