import test from "node:test";
import assert from "node:assert/strict";
import { mixer } from "./live-voice.mjs";

test("timestamped stereo stays on the same samples through network and render bursts", () => {
  const m = mixer(30, .220);
  // The two clocks start independently. Supply 1024 sample Web Audio
  // blocks at uneven intervals, consuming 1600 samples per picture.
  function pcm(start, samples) {
    const data = Buffer.alloc(4*samples);
    for (let i=0;i<samples;i++) {
      data.writeInt16LE((start+i)%20000, i*4);
      data.writeInt16LE(-((start+i)%20000), i*4+2);
    }
    return data;
  }
  let end=0;
  for (let i=0;i<240;i++) {
    const start = 2576 + i*1600;
    const due = start/48 + 220;
    const available = due + (i%30 === 4 ? 420 : i%8 === 0 ? -105 : 0);
    while ((end+1024)/48 <= available) {
      m.game(pcm(end,1024), (end+1024)/48);
      end+=1024;
    }
    assert.deepEqual(m.next(false,0,due),pcm(start,1600));
  }
  assert.equal(m.stats().underruns,0);
});

test("a restarted sample clock never plays the preceding document's tail", () => {
  const m=mixer(30,.2);
  const pcm=(c,ms)=>Buffer.alloc(192*ms,c);
  m.game(pcm(11,360),360);
  assert.equal(m.next(false,0,360)[0],11);
  m.game(pcm(23,100),1300);
  assert.equal(m.next(false,0,1300)[0],0);
  m.game(pcm(23,100),1400);
  assert.equal(m.next(false,0,1400)[0],23);
  assert.equal(m.stats().underruns,1);
});

test("a delayed worklet timestamp preserves consecutive samples, but does not mask a stopped clock",()=>{
  const m=mixer(30,.188);
  const data=Buffer.alloc(4096,17);
  const packet=(n,late=0,epoch=1)=>m.game(data,n*1024/48+late,n*1024,epoch);
  for(let n=1;n<=20;n++) packet(n);
  assert.equal(m.next(false,0,20*1024/48)[0],17);
  for(let n=21;n<=24;n++) packet(n,149);
  packet(25);
  assert.equal(m.stats().underruns,0);
  assert.equal(m.next(false,0,20*1024/48+1000/30)[0],17);
  for(let n=26;n<=30;n++) packet(n,149);
  assert.equal(m.stats().underruns,1);
  assert.equal(m.audioHealth(),"gap");
});

test("a new document or missing worklet block cannot excuse a large timestamp jump",()=>{
  for(const [index,epoch] of [[21,2],[22,1]]) {
    const m=mixer(30,.188);
    for(let n=1;n<=20;n++) m.game(Buffer.alloc(4096,11),n*1024/48,n*1024,1);
    m.next(false,0,20*1024/48);
    m.game(Buffer.alloc(4096,18),index*1024/48+150,index*1024,epoch);
    assert.equal(m.stats().underruns,1);
    assert.equal(m.audioHealth(),"gap");
  }
});

test("the camera waits for a late PCM burst only when needed and times out on a real loss",async()=>{
  const m=mixer(30,.188);
  const frame=Buffer.alloc(6400,13);
  assert.equal(m.waitForFrame(100),undefined);
  for (let i=1;i<=15;i++) m.game(frame,i*1000/30);
  for(let n=0;n<5;n++) {
    assert.equal(m.waitForFrame(100),undefined);
    assert.deepEqual(m.next(false,0,500+n*1000/30),frame);
  }
  const waiting=m.waitForFrame(120);
  assert.ok(waiting instanceof Promise);
  m.game(frame,16*1000/30);
  await waiting;
  assert.deepEqual(m.next(false,0,500+5*1000/30),frame);
  assert.equal(m.stats().underruns,0);
  assert.equal(m.waitForFrame(0),undefined);
  await m.waitForFrame(3);
  assert.deepEqual(m.next(false,0,700),Buffer.alloc(6400));
  assert.equal(m.audioHealth(),"gap");
});

test("a 30 ms clock slip eases away without a zero block or reversed channel", () => {
  for (const fps of [30,60]) for(const slip of [-30,30]) {
    const m=mixer(fps,.23),samples=48000/fps;
    let cursor=0;
    function packet() {
      const data=Buffer.alloc(samples*4);
      for (let i=0;i<samples;i++) {
        const v=2000+Math.round(1000*Math.sin(cursor++/8));
        data.writeInt16LE(v,4*i);
        data.writeInt16LE(-v,4*i+2);
      }
      return data;
    }
    for (let i=0;i<fps/2;i++) m.game(packet(),cursor/48);
    assert.equal(m.next(false,0,500).length,samples*4);
    for (let i=1;i<=fps*6;i++) {
      m.game(packet(),cursor/48+slip);
      const frame=m.next(false,0,500+1000*i/fps);
      assert.equal(frame.length,samples*4);
      for (let j=0;j<frame.length;j+=4) {
        const l=frame.readInt16LE(j),r=frame.readInt16LE(j+2);
        assert.ok(l>=1000 && l<=3000 && Math.abs(l+r)<=1);
      }
    }
    const stats=m.stats();
    assert.equal(stats.underruns,0);
    assert.ok(stats.retimed>0 && stats.retimed<6*fps);
    assert.equal(m.audioHealth(),"ok");
  }
});

test("a 4% clock excursion recovers without a click, a mute or an audible pitch shift",()=>{
  for (const fps of [30,60]) for (const sign of [-1,1]) {
    const m=mixer(fps,.188);
    let sample=0, previous, maxStep=0, crossings=0, elapsed=0;
    // Both channels share a 400 Hz period and have opposite phase.
    // Run the sample clock 4% off-speed for three seconds. The 120 ms
    // accumulated error would force a hard reset with only a rate trim.
    function send() {
      const packet=Buffer.alloc(4096);
      const dt=1000/48000*(elapsed>1000 && elapsed<4000 ? 1+sign*.04 : 1);
      for(let i=0;i<1024;i++) {
        const v=Math.round(6000*Math.sin(2*Math.PI*sample++/120));
        packet.writeInt16LE(v,4*i);
        packet.writeInt16LE(-v,4*i+2);
      }
      elapsed+=dt*1024;
      m.game(packet,elapsed,sample,1);
    }
    for(let n=0;n<6*fps;n++) {
      const due=500+1000*n/fps;
      while(elapsed<due) send();
      const frame=m.next(false,0,due);
      let peak=0;
      for(let i=0;i<frame.length;i+=4) {
        const l=frame.readInt16LE(i),r=frame.readInt16LE(i+2);
        peak=Math.max(peak,Math.abs(l));
        if(previous!==undefined) {
          maxStep=Math.max(maxStep,Math.abs(l-previous));
          if(previous<=0 && l>0) crossings++;
        }
        assert.ok(Math.abs(l+r)<=1);
        previous=l;
      }
      assert.ok(peak>=5900 && peak<=6000);
    }
    assert.ok(maxStep<=320,"Adjacent stereo samples must remain continuous");
    assert.ok(Math.abs(crossings/6-400)<2.1,"Average pitch should stay within 0.5%");
    assert.equal(m.stats().underruns,0);
    assert.equal(m.audioHealth(),"ok");
  }
});

test("audio indicators reset between intervals without hiding underruns",()=>{
  const m=mixer(30);
  assert.equal(m.audioHealth(),"gap");
  m.game(Buffer.alloc(48000*4/10));
  m.next();
  assert.equal(m.audioHealth(),"quiet");
  m.next();
  m.next();
  m.next();
  assert.equal(m.audioHealth(),"gap");
  const loud=Buffer.alloc(48000*4/10);
  loud.writeInt16LE(-32768,0);
  m.game(loud);
  m.next();
  assert.equal(m.stats().underruns,1);
  assert.equal(m.audioHealth(),"peak");
  m.next();
  assert.equal(m.audioHealth(),"quiet");
});

test("the HD camera absorbs a 300 ms PCM delivery gap without losing stereo", () => {
  const m = mixer(30, 0.30);
  const frame = Buffer.alloc(48000 * 4 / 30);
  for (let i = 0; i < frame.length; i += 4) {
    frame.writeInt16LE(-20000, i);
    frame.writeInt16LE(9000, i + 2);
  }
  for (let i = 0; i < 12; i++) m.game(frame);
  for (let i = 0; i < 9; i++) assert.deepEqual(m.next(), frame);
  assert.equal(m.stats().underruns, 0);
  assert.deepEqual(m.next(), Buffer.alloc(frame.length));
  assert.equal(m.stats().underruns, 1);
});

for (const fps of [30, 60]) {
  test(`unchanged stereo PCM, bounded latency and silence on loss at ${fps} fps`, () => {
    const m = mixer(fps),
      frame = Buffer.alloc((48000 * 4) / fps);
    for (let i = 0; i < frame.length; i += 4) {
      frame.writeInt16LE(-4000, i);
      frame.writeInt16LE(20000, i + 2);
    }
    const empty = Buffer.alloc(frame.length);
    assert.deepEqual(m.next(), empty);
    for (let n = 0; n < fps; n++) m.game(frame);
    assert.deepEqual(m.next(), frame);
    const stats = m.stats();
    assert.equal(stats.stereo, 48000);
    assert.equal(stats.seconds, 1);
    assert.equal(stats.peak, 20000);
    assert.deepEqual(m.next(true), empty);
    for (let n = 2; n < Math.floor(0.15 * fps); n++)
      assert.deepEqual(m.next(), frame);
    assert.deepEqual(m.next(), empty);
    assert.equal(m.stats().underruns, 1);
    for (let n = 0; n < fps / 10; n++) m.game(frame);
    assert.deepEqual(m.next(), frame);
  });
}

for (const fps of [30, 60]) {
  test(`a 400 ms encoder stall preserves each stereo block during catch-up at ${fps} fps`, () => {
    const m = mixer(fps);
    const frame = (n) => Buffer.alloc((48000 * 4) / fps, n);
    const reserve = fps / 10,
      lag = 0.4 * fps;
    for (let i = 1; i <= reserve; i++) m.game(frame(i));
    assert.deepEqual(m.next(), frame(1));
    for (let i = 1; i <= lag; i++) m.game(frame(reserve + i));
    for (let i = 1; i <= lag; i++)
      assert.deepEqual(m.next(false, (1000 * (lag - i)) / fps), frame(i + 1));
    assert.equal(m.stats().underruns, 0);
  });
}
