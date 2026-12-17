import test from 'node:test';
import assert from 'node:assert/strict';
import {packPicture, readPicture, soundCues, oskieRelay, pictureClock, HOLD_MS} from '../oskie-stream.mjs';

const pixels = () => new Uint8ClampedArray(256*256*4);
const picture = packPicture(pixels());
test('the upload clock respects both budgets and skips missed pictures after a stall',()=>{
  for (const [fps,bytes,expected] of [[0,6400,10],[10,6400,60],[60,1000,360],[60,6400,246]]) {
    const clock=pictureClock();
    let count=0;
    for (let i=0;i<6*144;i++) {
      const now=i*1000/144;
      if (!clock.ready(now,fps)) continue;
      clock.sent(now,fps,bytes);
      count++;
    }
    assert.ok(Math.abs(count-expected)<=1,`${fps} FPS, ${bytes} bytes, ${count} pictures`);
    assert.ok(clock.ready(30000,fps));
    clock.sent(30000,fps,bytes);
    assert.equal(clock.ready(30000,fps),false);
    assert.ok(clock.ready(30000,fps===60 ? 10 : 60));
  }
});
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

test('flat games can change one colour by one level every frame',()=>{
  const input=pixels(), output=pixels(), grid=new Uint16Array(65536);
  const pictures=new Set();
  for (let red=0;red<8;red++) {
    input[0]=red;
    assert.equal(packPicture(input),picture,'legacy RGB565 rounds these to the same value');
    const frame=packPicture(input,grid);
    assert.ok(readPicture(frame));
    assert.ok(readPicture(frame,output));
    assert.deepEqual([...output.subarray(0,4)],[red,0,0,255]);
    pictures.add(frame);
    const raw=atob(frame);
    assert.equal(readPicture(btoa(raw.slice(0,-1))),false);
    assert.equal(readPicture(btoa(raw[0]+'\x00'+raw.slice(2))),false);
  }
  assert.equal(pictures.size,8);
});

test('full-size indexed pictures preserve thin detail, reject missing rows, literals and palette entries',()=>{
  const input=pixels(), output=pixels(), grid=new Uint16Array(65536);
  // More than 1600 horizontal runs, including a single white score pixel.
  for(let y=0;y<256;y++) for(let x=0;x<256;x++) {
    const i=(y*256+x)*4;
    input[i]=(x&1)*255;
    input[i+1]=(x>>4)*17;
    input[i+3]=255;
  }
  input.set([255,255,255,255],(61*256+75)*4);
  const packed=packPicture(input,grid);
  assert.equal(atob(packed).charCodeAt(0),1);
  assert.ok(readPicture(packed));
  assert.ok(readPicture(packed,output));
  assert.deepEqual(output,input);
  const raw=atob(packed);
  for(const broken of [raw.slice(0,-1),raw+'\x40','\x01\xff','\x01\x3f','\x01\x7f\xff\xff',
    '\x01\x3e\xff'+raw.slice(1),'\x01\x00\xff'+raw.slice(1)])
    assert.equal(readPicture(btoa(broken)),false);
  // Noisy games still have a size-bounded fallback.
  for(let i=0;i<input.length;i+=4) input[i]=(i>>2)*47%256;
  for(let i=0;i<input.length;i+=4) input[i+1]=(i>>10)*41%256;
  const noise=packPicture(input,grid);
  assert.ok(readPicture(noise,output));
  assert.ok(noise.length<=6400);
});

test('nearby viewers request smooth frames, distant viewers keep cues, hidden viewers get no pictures',()=>{
  const [owner,near,far,hidden]=Array.from({length:4},()=>({bufferedAmount:0,seen:[]}));
  const room=new Map([[owner,0],[near,-1],[far,1],[hidden,-1]]);
  const relay=oskieRelay((to,text)=>to.seen.push(JSON.parse(text)));
  relay.watch(owner,60,0);
  relay.watch(near,60,0);
  relay.watch(far,10,0);
  relay.watch(hidden,0,0);
  const music=[['tone',220,.12],['drum','ding',.5,0],['drum','gong',1,0]];
  for(let i=0;i<60;i++) relay.frame(owner,{picture,sounds:i===2?music:[]},room,Math.round(i*1000/60));
  assert.deepEqual(owner.seen,[{type:'oskie-demand',fps:60,indexed:true}]);
  assert.equal(near.seen.length,60);
  assert.equal(far.seen.length,10);
  assert.equal(hidden.seen.length,0);
  for (const client of [near,far]) assert.deepEqual(client.seen.flatMap(p=>p.sounds),music);
  near.bufferedAmount=16384;
  relay.frame(owner,{picture},room,1000);
  assert.equal(near.seen.length,60);
  near.bufferedAmount=0;
  relay.frame(owner,{picture},room,1017);
  assert.equal(near.seen.length,61);
  relay.watch(near,0,1020);
  assert.equal(owner.seen.at(-1).fps,10);
  relay.leave(far);
  room.delete(far);
  assert.equal(owner.seen.at(-1).fps,0);
  relay.watch(hidden,60,1030);
  assert.deepEqual(hidden.seen,[{type:'oskie-frame',picture,sounds:[]}]);
  assert.equal(owner.seen.at(-1).fps,60);
  relay.stop(owner);
  assert.deepEqual(hidden.seen.at(-1),{type:'oskie-end'});
});

test('legacy viewers keep a compatible preview and a late viewer never sees an expired game',()=>{
  const a={bufferedAmount:0},b={bufferedAmount:0},c={bufferedAmount:0};
  const room=new Map([[a,0],[b,-1],[c,-1]]);
  const seen=[], relay=oskieRelay((ws,text)=>seen.push([ws,JSON.parse(text)]));
  relay.watch(a,60,0);
  relay.watch(b,60,0);
  relay.frame(a,{picture},room,0);
  assert.deepEqual(seen[0],[a,{type:'oskie-demand',fps:60,indexed:false}]);
  relay.watch(c,60,HOLD_MS+1);
  assert.deepEqual(seen.at(-1),[c,{type:'oskie-end'}]);
  relay.frame(b,{picture},room,HOLD_MS+2);
  assert.deepEqual(seen.at(-3),[b,{type:'oskie-demand',fps:60,indexed:true}]);
});

test('notes between distant previews stay with the audience that heard them',()=>{
  const [owner,near,far,late,slow]=Array.from({length:5},()=>({bufferedAmount:0,heard:[]}));
  const room=new Map([[owner,0],[near,-1],[far,1],[slow,2]]);
  const relay=oskieRelay((ws,text)=>ws.heard.push(...(JSON.parse(text).sounds || [])));
  for (const ws of room.keys()) relay.watch(ws,ws===near ? 60 : 10,0);
  relay.frame(owner,{picture},room,0);
  relay.frame(owner,{picture,sounds:[['tone',440]]},room,20);
  room.set(late,-1);
  relay.watch(late,10,30);
  slow.bufferedAmount=25000;
  relay.frame(owner,{picture,sounds:[['tone',880]]},room,50);
  slow.bufferedAmount=0;
  relay.frame(owner,{picture},room,100);
  assert.deepEqual(far.heard,[['tone',440,.12],['tone',880,.12]]);
  assert.deepEqual(near.heard,far.heard);
  assert.deepEqual(late.heard,[['tone',880,.12]]);
  assert.deepEqual(slow.heard,[]);
});
