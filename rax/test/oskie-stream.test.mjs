import test from 'node:test';
import assert from 'node:assert/strict';
import {packPicture, readPicture, soundCues, oskieRelay, HOLD_MS} from '../oskie-stream.mjs';

const pixels = () => new Uint8ClampedArray(256*256*4);
const picture = packPicture(pixels());
test('flat art keeps one-pixel details, noisy games and cues fit the room packet',()=>{
  const input=pixels(), output=pixels();
  input[4]=255;
  input[input.length-2]=255;
  assert.ok(readPicture(packPicture(input),output));
  assert.deepEqual([...output.slice(0,8)],[0,0,0,255,255,0,0,255]);
  assert.equal(output.at(-2),255);
  for(let i=0;i<input.length;i+=4) input[i]=(i>>2)*47%256;
  const noisy=packPicture(input);
  assert.ok(readPicture(noisy,output));
  assert.equal(output.at(-1),255);
  const sounds=soundCues(Array(32).fill(['drum','glass-shard',.123456789,-.025]));
  assert.ok(JSON.stringify({type:'oskie-frame',picture:noisy,sounds,in:'origin'}).length<8192);
});

test('the panel accepts only complete frames and bounded instrument events',()=>{
  for(const data of [null,'','!!!',picture.slice(8),picture+picture,btoa('\x40\x00\x00\x00'),'A'.repeat(6404)])
    assert.equal(readPicture(data),false);
  assert.deepEqual(soundCues([{},['drum','other'],['tone',NaN],['tone',99999,12],['drum','kick',2,-5],['tone',440]]),
    [['tone',20000,2],['drum','kick',1,-1],['tone',440,.12]]);
  assert.equal(soundCues(Array(50).fill(['tone',220])).length,8);
});

test('one player at a time, fresh frames for late joins, no echo or stale backlog',()=>{
  const a={bufferedAmount:0}, b={bufferedAmount:0}, c={bufferedAmount:20000};
  const room=new Map([[a,0],[b,1],[c,-1]]);
  const seen=[], relay=oskieRelay((to,text)=>seen.push([to,JSON.parse(text)]));
  const msg={type:'oskie-frame',picture,sounds:[['tone',440,.1]]};
  relay.frame(b,{picture:'bad'},room,0);
  relay.frame(a,{...msg,files:'private'},room,1);
  relay.frame(a,msg,room,2);
  relay.leave(b);
  relay.frame(b,msg,room,120);
  assert.deepEqual(seen,[[b,msg]]);
  c.bufferedAmount=0;
  relay.frame(a,msg,room,150);
  assert.deepEqual(seen.slice(1),[[b,msg],[c,msg]]);
  relay.leave(a);
  assert.deepEqual(seen.at(-1),[c,{type:'oskie-end'}]);
  relay.frame(b,msg,room,160);
  assert.deepEqual(seen.slice(-2),[[a,msg],[c,msg]]);
  relay.frame(a,msg,room,161+HOLD_MS);
  assert.deepEqual(seen.slice(-2),[[b,msg],[c,msg]]);
});
