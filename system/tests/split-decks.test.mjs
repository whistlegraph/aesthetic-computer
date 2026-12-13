import test from "node:test";
import assert from "node:assert/strict";
import {readFile} from "node:fs/promises";
import Synth from "../public/aesthetic.computer/lib/sound/synth.mjs";
import {renderSlice, sliceScore} from "../public/aesthetic.computer/lib/synth-slices.mjs";
import {boot, leave} from "../public/aesthetic.computer/disks/split.mjs";

const hz = 48000;
globalThis.sampleRate = hz;

function player(data, sourceHz = hz) {
  const sound = new Synth({id:"deck", type:"sample", duration:Infinity, attack:0, decay:0, volume:1,
    options:{buffer:{channels:[data], length:data.length, sampleRate:sourceHz},
      startSample:0, endSample:data.length-1, speed:1, loop:true, deckPitch:1}});
  return sound;
}

test("three direct tapes share the network-clock reading across their panes", async () => {
  let html, message;
  const clock = {resync:async () => true, networkTime:() => Date.now() + 3200};
  const previous = globalThis.location;
  globalThis.location = new URL("https://aesthetic.computer/split?density=2");
  try {
    boot({params:["horizontal","video","scrub","lark","|","video","scrub","silt","|","video","scrub","thud"],
      clock, send:m=>{message=m;}, dom:{html:(parts,...values)=>{html=String.raw({raw:parts},...values);}}});
    await Promise.resolve();
    assert.equal(message.type, "split:deck-clock");
    assert.ok(Math.abs(message.content.offset-3200)<5);
    assert.equal(html.split("splitmix="+message.content.id).length-1,3);
    assert.equal(html.split("deck=1").length-1,3);
  } finally {leave(); if (previous) globalThis.location=previous; else delete globalThis.location;}
});

test("speed and pitch can be performed independently in the rendered waveform", () => {
  const sourceHz = 44100;
  const tone = Float32Array.from({length:sourceHz}, (_,i) => Math.sin(2*Math.PI*220*i/sourceHz));
  for (const [speed, pitch] of [[0.5,1],[2,1],[-1.5,1],[1,1.5],[0.5,0.75]]) {
    const deck = player(tone,sourceHz);
    deck.update({sampleSpeed:speed, pitch});
    const samples = Float32Array.from({length:hz}, (_,i) => deck.next(i % 128));
    const crossings = [];
    for (let i=hz/8;i<samples.length;i++) if (samples[i-1]<=0 && samples[i]>0) crossings.push(i);
    assert.ok(crossings.length>100, "audible signal");
    const frequency=(crossings.length-1)*hz/(crossings.at(-1)-crossings[0]);
    assert.ok(Math.abs(frequency-220*pitch)<2, "speed "+speed+" pitch "+pitch+" measured "+frequency);
    const phase=deck.progress(), expected=speed-Math.floor(speed);
    const error=phase-expected;
    assert.ok(Math.abs(error-Math.round(error))<2/sourceHz);
  }
});

test("Lark and Silt return to the drum loop's exact PCM after a reverse throw and a half-beat slip", () => {
  const names=["lark","silt","thud"];
  const tapes=names.map(name=>{
    const pcm=new Int16Array(hz);
    renderSlice(sliceScore[name],pcm,hz);
    return Float32Array.from(pcm,n=>n/32768);
  });
  const players=tapes.map(p=>player(p));
  const zero=-15360; // Network and device clocks have different origins.
  for(let f=0;f<6*hz;f+=128) {
    if(f===0) for(const deck of players) deck.deckZeroFrame=zero;
    if(f===hz*2) {
      players[0].deckZeroFrame=players[1].deckZeroFrame=null;
      players[0].update({samplePosition:0.82,sampleSpeed:-1.5,pitch:1.5});
      players[1].update({samplePosition:0.57,sampleSpeed:0.5});
    }
    if(f===hz*2+128*125) for(const deck of players) {deck.deckZeroFrame=zero;deck.update({pitch:1});}
    for(const deck of players) if(deck.deckZeroFrame!=null) deck.followDeckGrid(f,128);
    for(let j=0;j<128;j++) for(const [i,deck] of players.entries()) {
      const output=deck.next(j);
      if(f>=5*hz) assert.equal(output,tapes[i][(f+j-zero)%hz],names[i]+" at "+(f+j));
    }
  }
});

test("Ground Glass has four synchronized eight-bar parts and an independent kick", async () => {
  const {synthSpec} = await import("../public/aesthetic.computer/lib/synth-tape-format.mjs");
  const names = ["quill", "reedrim", "root", "heel"];
  // Render the complete score at a smaller rate. Compare actual PCM and
  // the kick's empty subdivisions, including the pickup before the repeat.
  const rate = 8000, bar = 2 * rate;
  for (const name of names) {
    assert.equal(synthSpec([name]).duration, 16);
    const pcm = new Int16Array(bar * 8);
    renderSlice(sliceScore[name], pcm, rate);
    for (let b = 0; b < 8; b++) {
      assert.ok(pcm.subarray(b * bar, (b + 1) * bar).some(v => v !== 0), name+" bar "+(b+1));
    }
    assert.notDeepEqual(pcm.subarray(0, 4 * bar), pcm.subarray(4 * bar), name+" varies on return");
    if (name === "heel") {
      const hasHit = (b, step) => pcm.subarray(b*bar+step*bar/16, b*bar+(step+1)*bar/16).some(v=>v!==0);
      assert.equal(hasHit(0, 0), true);
      assert.equal(hasHit(0, 4), false);
      assert.equal(hasHit(4, 4), true);
      assert.equal(hasHit(3, 15), true);
    }
  }
  // An already-running performance can be several bars in when a pane opens.
  const tape = player(new Float32Array(16 * hz));
  tape.deckZeroFrame = -10 * hz;
  tape.followDeckGrid(0, 128);
  assert.ok(Math.abs(tape.progress() - 10/16) < 1/hz);
  assert.equal(tape.deckState().errorMs, 0);
});

test("a released deck locks to the reversed network sample and can throw forward again", () => {
  const pcm = Float32Array.from({length:hz}, (_, i) => ((i * 73) % 827) / 1000);
  const deck = player(pcm);
  deck.deckZeroFrame = -hz / 4;
  for (let frame = 0; frame < 9 * hz; frame += 128) {
    if (frame === 2 * hz) deck.deckDirection = -1;
    if (frame === 6 * hz) deck.deckDirection = 1;
    deck.followDeckGrid(frame, 128);
    for (let j = 0; j < 128; j++) {
      const value = deck.next(j);
      if ((frame >= 5 * hz && frame < 6 * hz) || frame >= 8.5 * hz) {
        const index = deck.deckDirection * (frame + j - deck.deckZeroFrame);
        assert.equal(value, pcm[((index % hz) + hz) % hz]);
      }
    }
  }
});

test("a posted frame tape uses its last exposure when the final frame has a longer hold", async () => {
  const {attachSoundtrackToFrames, frameIndexForSoundtrackProgress} =
    await import("../public/aesthetic.computer/lib/sound-on-film.mjs");
  const frames = [[0], [125], [250]];
  attachSoundtrackToFrames(frames, hz, 1000);
  assert.equal(frameIndexForSoundtrackProgress(frames, .124), 0);
  assert.equal(frameIndexForSoundtrackProgress(frames, .125), 1);
  assert.equal(frameIndexForSoundtrackProgress(frames, .25), 2);
  assert.equal(frameIndexForSoundtrackProgress(frames, .999), 2);
});

test("Butterfly opens four posted tape addresses on the shared deck clock", async () => {
  let html;
  const previous = globalThis.location;
  const {bags} = JSON.parse(await readFile(new URL("../public/aesthetic.computer/bags.json", import.meta.url), "utf8"));
  const address = bags.splits.items.find(item => item.name === "Butterfly").code;
  globalThis.location = new URL("https://aesthetic.computer/" + address);
  const [command, ...params] = address.split("~");
  try {
    boot({params, colon:command.split(":").slice(1), clock:{resync:async () => true, networkTime:Date.now},
      send:()=>{}, dom:{html:(parts,...values)=>{html=String.raw({raw:parts},...values);}}});
    await Promise.resolve();
    const paths = [...html.matchAll(/src="([^"]+)"/g)].map(m=>new URL(m[1].replaceAll("&amp;", "&"), location));
    assert.match(html, /display:grid/);
    assert.doesNotMatch(html, /<div class="split-edge"/);
    assert.equal(paths.length, 4);
    assert.deepEqual(paths.map(u=>u.pathname), bags.butterfly.items.map(tape => "/!" + tape.code));
    assert.ok(paths.every(u=>u.searchParams.get("deck") === "1"));
    assert.ok(paths[0].searchParams.get("splitmix"));
    assert.equal(new Set(paths.map(u=>u.searchParams.get("splitmix"))).size, 1);
  } finally {leave(); if (previous) globalThis.location=previous; else delete globalThis.location;}
});

test("a held record slows in pitch and speed, then holds one sample in silence", () => {
  const tone = Float32Array.from({length:hz}, (_,i) => Math.sin(2*Math.PI*440*i/hz));
  const deck = player(tone);
  deck.update({recordBrake:true});
  let previous = 0, lastRate = 1;
  const crossings = [0,0,0];
  for (let i=0; i<.6*hz; i++) {
    const output = deck.next(i%128);
    const rate = deck.deckState().rate;
    assert.ok(rate <= lastRate && lastRate-rate < .0001);
    lastRate = rate;
    const window = Math.floor(i / (.1*hz));
    if (window < 3 && previous <= 0 && output > 0) crossings[window]++;
    previous = output;
  }
  assert.ok(crossings[0] > crossings[1] && crossings[1] > crossings[2]);
  assert.equal(lastRate, 0);
  const stopped = deck.progress();
  for (let i=0; i<1024; i++) assert.ok(Math.abs(deck.next(i%128)) < 1e-7);
  assert.equal(deck.progress(), stopped);
  deck.deckZeroFrame = 0;
  for (let f=0; f<4*hz; f+=128) {
    deck.followDeckGrid(f,128);
    for (let i=0; i<128; i++) deck.next(i);
  }
  assert.equal(deck.deckState().rate, 1);
  assert.equal(deck.deckState().errorMs, 0);
});

test("new horizontal scrub rates interpolate from the current speed through a reversal", () => {
  const deck = player(new Float32Array(hz));
  deck.update({scrubRate:.17});
  assert.equal(deck.deckState().rate, 1);
  let previous = 1;
  for (let i=0; i<1024; i++) {
    deck.next(i%128);
    const rate=deck.deckState().rate;
    assert.ok(rate <= previous && previous-rate < .002);
    previous=rate;
  }
  assert.equal(previous, .17);
  deck.update({scrubRate:-1.25});
  let negative = false;
  for (let i=0; i<900; i++) {
    deck.next(i%128);
    const rate=deck.deckState().rate;
    assert.ok(rate <= previous && previous-rate < .003);
    if (rate < 0) negative = true;
    previous=rate;
  }
  assert.ok(negative);
  assert.equal(previous,-1.25);
});

test("the pitch meter follows the audible bend and record brake independently of transport speed", () => {
  const deck = player(new Float32Array(hz));
  deck.update({scrubPitch:2});
  for (let i=0; i<432; i++) deck.next(i%128);
  assert.ok(Math.abs(deck.deckState().audiblePitch-1.5)<1e-6);
  for (let i=0; i<432; i++) deck.next(i%128);
  assert.equal(deck.deckState().audiblePitch, 2);
  deck.update({scrubRate:-.5});
  for (let i=0; i<1000; i++) deck.next(i%128);
  assert.equal(deck.deckState().audiblePitch, 2);
  deck.update({recordBrake:true});
  for (let i=0; i<.275*hz; i++) deck.next(i%128);
  assert.ok(Math.abs(deck.deckState().audiblePitch - .5)<.001);
  for (let i=0; i<.28*hz; i++) deck.next(i%128);
  assert.equal(deck.deckState().audiblePitch,0);
});

test("a released pitch rings past unison and settles on the same sample timeline at any device rate", t => {
  t.after(() => { globalThis.sampleRate = hz; });
  for (const sampleRate of [44100, 48000, 96000]) {
    globalThis.sampleRate = sampleRate;
    for (const bend of [.5, 2]) {
      const deck = player(new Float32Array(sampleRate), sampleRate);
      deck.update({scrubPitch:bend});
      for (let i=0; i<sampleRate*.02; i++) deck.next(i % 128);
      deck.update({releasePitch:true});
      let crossed = false;
      for (let i=0; i<sampleRate; i++) {
        deck.next(i % 128);
        const pitch = deck.deckState().audiblePitch;
        if ((pitch-1)*(bend-1)<0) crossed = true;
        assert.equal(deck.deckState().rate, 1);
      }
      assert.ok(crossed);
      assert.equal(deck.deckState().audiblePitch, 1);
      assert.ok(Math.abs(deck.progress()-.02) < 2/sampleRate);
    }
  }
});

test("a needle displaced by bars crossfades onto the shared sample in one quantum", () => {
  const pcm = Float32Array.from({length:4*hz}, (_, i) => Math.sin(2*Math.PI*139*i/hz));
  for (const direction of [1, -1]) {
    const deck = player(pcm);
    deck.deckZeroFrame = 0;
    deck.followDeckGrid(0,128);
    for (let i=0; i<hz; i++) deck.next(i%128);
    deck.deckZeroFrame = null;
    deck.update({sampleSpeed:.5, samplePosition:.8});
    for (let i=0; i<2048; i++) deck.next(i%128);
    const prior = deck.next(0);
    deck.deckDirection = direction;
    deck.deckZeroFrame = -hz;
    deck.followDeckGrid(hz,128);
    assert.equal(deck.deckState().errorMs, 0);
    assert.ok(Math.abs(deck.next(1)-prior)<.05, "continuous outgoing grain");
    for (let i=1; i<hz*.1; i++) {
      const sample = deck.next(i%128);
      if (i>hz*.02) assert.equal(sample, pcm[2*hz+direction*i]);
    }
  }
});

test("a held scrub follows its position through the loop seam, stops there, and releases to the sample grid", () => {
  const sourceRate = 44100;
  const data = Float32Array.from({length:sourceRate}, (_, i) => Math.sin(2*Math.PI*220*i/sourceRate));
  const deck = player(data, sourceRate);
  deck.update({samplePosition:.96, sampleSpeed:0});
  for (const [target, direction] of [[.04, 1], [.95, -1]]) {
    deck.update({scrubPosition:target});
    let energy = 0;
    for (let i=0; i<hz/4; i++) {
      energy += deck.next(i%128)**2;
      if (i===480) assert.equal(Math.sign(deck.deckState().rate), direction);
    }
    assert.ok(energy > 1);
    assert.ok(Math.abs(deck.progress()-target) < 2/sourceRate);
    assert.equal(deck.deckState().rate, 0);
    assert.equal(deck.next(0), 0);
  }
  deck.deckZeroFrame=0;
  deck.followDeckGrid(hz/2, 128);
  for (let i=0; i<hz/4; i++) deck.next(i%128);
  assert.equal(deck.deckState().rate, 1);
  assert.ok(Math.abs(deck.progress()-.75) < 2/sourceRate);
});

test("scratching and releasing a sustained tone keeps every audio quantum continuous", () => {
  const data = Float32Array.from({length:hz}, (_, i) => .8 * Math.sin(2*Math.PI*220*i/hz));
  const deck = player(data);
  deck.deckZeroFrame = 0;
  let previous = 0;
  for (let frame=0; frame<hz; frame+=128) {
    if (frame===4096) deck.deckZeroFrame=null;
    if (frame>=4096 && frame<24576 && frame%512===0) {
      const beat = (frame-4096)/hz;
      const point = .09 + .08*Math.sin(beat*20);
      deck.update({scrubPosition:point});
    }
    if (frame===24576) deck.deckZeroFrame=0;
    if (deck.deckZeroFrame!==null) deck.followDeckGrid(frame,128);
    let peak=0;
    for (let i=0; i<128; i++) {
      const sample=deck.next(i);
      assert.ok(Number.isFinite(sample));
      assert.ok(Math.abs(sample-previous)<.13, 'sample discontinuity at '+(frame+i));
      peak=Math.max(peak,Math.abs(sample));
      previous=sample;
    }
    assert.ok(peak>.001, 'empty quantum at '+frame);
  }
});

test("a plain tape rail holds silently on its selected sample and resumes normal playback", () => {
  const sourceRate=44100;
  const data=Float32Array.from({length:sourceRate}, (_,i) => .5*Math.cos(2*Math.PI*125*i/sourceRate));
  const tape=new Synth({id:"tape",type:"sample",duration:Infinity,attack:0,decay:0,volume:1,
    options:{buffer:{channels:[data],length:data.length,sampleRate:sourceRate},startSample:0,endSample:data.length-1,loop:true}});
  tape.update({samplePosition:.1,sampleSpeed:0,scrubPosition:.1});
  tape.update({scrubPosition:.25});
  let energy=0;
  for (let i=0;i<hz*.4;i++) energy+=tape.next(i%128)**2;
  assert.ok(energy>1);
  assert.ok(Math.abs(tape.progress()-.25)<2/sourceRate);
  assert.equal(tape.next(0),0);
  tape.update({sampleSpeed:1});
  for (let i=0;i<sourceRate*.25;i++) tape.next(i%128);
  assert.ok(Math.abs(tape.progress()-.5)<2/sourceRate);
});

test("every paper instrument touches on its PCM attack and lifts over rests and ties", async () => {
  const {discPose,discPoses} = await import("../public/aesthetic.computer/lib/instrument-disc.mjs");
  const {pitchedStepTime} = await import("../public/aesthetic.computer/lib/synth-slices.mjs");
  const rate=48000;
  for (const [name,score] of Object.entries(sliceScore).filter(([,s])=>s.figure)) {
    const length=score.percussion ? 128 : score.notes.length;
    const seconds=length/(score.stepRate || 8), pcm=new Int16Array(seconds*rate);
    renderSlice(score,pcm,rate);
    for (let step=0; step<length; step++) {
      const onset=score.stepRate ? step/score.stepRate : score.percussion ? step/8 : pitchedStepTime(step);
      const sample=Math.round(onset*rate);
      const head=(sample+.5)/rate;
      const pose=discPose(head,name);
      const transient=score.percussion ? pcm.subarray(sample,sample+256).some(n=>n!==0) : score.notes[step]>0;
      assert.equal(pose===0,transient,name+" step "+step);
      if (transient) {
        assert.ok(pcm.subarray(sample,sample+256).some(n=>Math.abs(n)>8));
        assert.notEqual(discPose(head+.04,name),0);
      }
      // Identical frames when revisiting the same samples on reverse or repeat.
      assert.equal(discPose(head-seconds,name),pose);
      assert.equal(discPose(head+seconds,name),pose);
      assert.ok(pose>=0 && pose<discPoses);
    }
  }
});

test("time release returns a displaced deck continuously to its signed network sample", () => {
  for (const [speed,direction] of [[.35,1],[-3,1],[-2.5,-1],[2,-1],[2,1]]) {
    const source = Float32Array.from({length:hz*4}, (_,i)=>.6*Math.sin(2*Math.PI*196*i/hz));
    const deck = player(source);
    const zero=-32000, block=128;
    deck.deckZeroFrame=zero;
    deck.followDeckGrid(0,block);
    deck.deckZeroFrame=null;
    deck.update({samplePosition:.75, sampleSpeed:speed, pitch:1.25});
    deck.update({releaseTime:true});
    deck.deckZeroFrame=zero;
    deck.deckDirection=direction;
    for (let frame=0;frame<hz*3;frame+=block) {
      const before=deck.progress();
      const oldRate=deck.deckState().rate;
      deck.followDeckGrid(frame,block);
      const now=deck.deckState();
      assert.ok(Math.abs(deck.progress()-before)<2/source.length, 'phase jumped at '+frame);
      assert.ok(Math.abs(now.rate-oldRate)<.4, 'rate jumped at '+frame);
      if (speed * direction > 0) assert.ok(now.rate * direction > 0, 'unexpected reverse at '+frame);
      if (frame===0) assert.ok(Math.abs(now.errorMs)>40);
      let previous=0;
      for (let i=0;i<block;i++) {
        const sample=deck.next(i);
        if (i) assert.ok(Math.abs(sample-previous)<.15);
        previous=sample;
      }
    }
    assert.equal(deck.deckState().rate,direction);
    assert.ok(Math.abs(deck.deckState().errorMs)<1/hz);
    assert.equal(deck.deckState().pitch,1.25);
  }
});

test("a fast reverse solo bend releases to forward cruise from the currently sounding sample", () => {
  const deck = player(new Float32Array(8*hz));
  const length=8*hz-1;
  deck.update({samplePosition:.83});
  let head=deck.progress();
  for (const [edit,frames] of [[{scrubRate:-3},hz/4],[{soloCruise:1},hz*.6]]) {
    deck.update(edit);
    assert.equal(deck.progress(),head);
    for (let i=0;i<frames;i++) {
      deck.next(i%128);
      const next=deck.progress();
      const delta=(next-head-Math.round(next-head))*length;
      assert.ok(Math.abs(delta-deck.deckState().rate)<.00001, "head moves by the current rate to within 1/100,000 of a sample");
      head=next;
    }
  }
  assert.equal(deck.deckState().rate,1);
  assert.equal(deck.deckState().pitch,1);
});

test("a split section swaps PCM at the sounding sample and leaves the live gesture intact", () => {
  const a=Float32Array.from({length:hz},(_,i)=>.3*Math.sin(2*Math.PI*137*i/hz));
  const b=Float32Array.from({length:hz},(_,i)=>.4*Math.sin(2*Math.PI*191*i/hz));
  const live=player(a), reference=player(b);
  for (const deck of [live,reference]) deck.update({scrubRate:.63,scrubPitch:1.15});
  const block=0;
  let previous;
  for(let i=0;i<18033;i++){previous=live.next(block);reference.next(block);}
  live.replaceDeckScore({length:b.length,sampleRate:hz,channels:[b]});
  for(let i=0;i<hz*.1;i++){
    const out=live.next(block); reference.next(block);
    assert.ok(Number.isFinite(out));
    assert.ok(Math.abs(out-previous)<.1);
    if(i%128===0) { assert.equal(live.progress(),reference.progress()); assert.deepEqual(live.deckState(),reference.deckState()); }
    previous=out;
  }
});

test("an unbent score cut plays the matching new source sample after its eight millisecond fade", () => {
  const b=Float32Array.from({length:hz},(_,i)=>.34*Math.sin(2*Math.PI*183*i/hz));
  const live=player(new Float32Array(hz));
  for(let i=0;i<18201;i++) live.next(0);
  live.replaceDeckScore({length:b.length,sampleRate:hz,channels:[b]});
  for(let i=0;i<1000;i++){
    const sample=live.next(0);
    if(i>=384) assert.equal(sample,b[18201+i]);
  }
});

test("instrument shots preserve square pixels in both wide and portrait panes", async () => {
  const {discGeometry}=await import("../public/aesthetic.computer/lib/instrument-disc.mjs");
  for(const aspect of [.6,1,2.8]) for(const time of [0,2,4,6]){
    const g=new Float32Array(11);
    discGeometry(320,180,aspect,"bassist",g,time);
    assert.ok(Math.abs(g[2]*aspect*180/320-g[3])<.0001);
    assert.ok(g[4]>=0 && g[4]<320 && g[5]>=0 && g[5]<180);
    assert.equal(g[6],time/2);
    assert.ok(Math.abs(g[9]/g[10]-aspect)<.0001);
  }
});

test("a bird retraces its stride, scenery and red PCM column on reverse and repeat", async () => {
  const {drawInstrument,discGeometry,stridePose,headRadius}=await import("../public/aesthetic.computer/lib/instrument-disc.mjs");
  const width=320, height=180, duration=8, count=width*duration/2;
  const score={figure:"wren",style:"wren",duration,discImage:{height:320},scenery:{},
    waveMin:new Float32Array(count),waveMax:new Float32Array(count)};
  function frame(t) {
    const draws=[],red=[];
    const ctx={canvas:{},save(){},restore(){},translate(){},scale(){},
      drawImage(...args){draws.push(args);},
      fillRect(...args){if(this.fillStyle==="red") red.push(args);}};
    const geometry=new Float32Array(11);
    drawInstrument(ctx,score,t,width,height,geometry);
    return {geometry,draws,red};
  }
  // Put one transient in the exact source bucket at this fractional time.
  const t=3.4375, col=Math.floor(t*count/duration);
  score.waveMin[col]=-.85; score.waveMax[col]=.95;
  const live=frame(t), head=Math.floor(live.geometry[4]);
  assert.deepEqual(live.red.slice(1).map(r=>r[0]),Array.from({length:headRadius+1},(_,i)=>head+i));
  assert.ok(live.red[1][3]>height*.05,"the live PCM peak is red");
  const shifted=frame(t+1/(count/duration));
  assert.equal(shifted.red[1][3],1);
  assert.ok(shifted.red[2][3]>height*.05,"emitted PCM travels away from the mouth");
  assert.equal(live.draws.at(-2)[1],stridePose(t)*160);
  assert.equal(live.draws.at(-2)[2],160);
  const next=frame(t+.0625);
  assert.notEqual(live.draws.at(-2)[1],next.draws.at(-2)[1]);
  assert.equal(next.geometry[7]-live.geometry[7],5);
  assert.deepEqual(frame(t),live);
  assert.deepEqual(frame(t-duration),live);
  assert.deepEqual(frame(t+duration),live);
  score.waveMin.fill(0); score.waveMax.fill(0);
  assert.ok(frame(t).red.some(r=>r[0]===head && r[3]>1),"needle survives rests");
  const rest=new Float32Array(11);
  discGeometry(width,height,width/height,"bassist",rest,t);
  assert.ok(rest[7]<live.geometry[7],"stationary instruments keep their framing");
});

test("the emitted wave follows the wren's moving bill and tint follows audible pitch", async () => {
  const {discGeometry,pitchTint}=await import("../public/aesthetic.computer/lib/instrument-disc.mjs");
  for (const aspect of [.5,1,2.8]) for(let pose=0;pose<12;pose++) {
    const g=new Float32Array(11);
    discGeometry(320,180,aspect,"wren",g,3,true,pose);
    const upperTip=39, lowerTip=45+7*Math.cos(pose*Math.PI/6);
    assert.ok(Math.abs((g[5]-g[1])*160/g[3]-(upperTip+lowerTip)/2)<.0001);
    assert.ok(g[4]<=320*.65+.001);
  }
  assert.equal(pitchTint(1),0);
  assert.equal(pitchTint(2),-pitchTint(.5));
  assert.ok(pitchTint(1.01)>0 && pitchTint(1.01)<pitchTint(1.25));
  assert.equal(pitchTint(NaN),0);
});

test("the played trail retains the audible pane across cuts and long device latency", async () => {
  const {connectWaveTrail,trailHz,trailSize,trailStorage}=await import("../public/aesthetic.computer/lib/wave-trail.mjs");
  let bin=0,reads=0,detached=false;
  const rate=48000;
  const analyser={getFloatTimeDomainData(out){
    reads++;
    // Only the first stem sounds. The second starts silent at bin 90.
    for(let i=0;i<out.length;i++){
      const frame=Math.round(context.currentTime*rate)-out.length+i;
      out[i]=frame>=0 && frame<89*rate/trailHz ? (i%2 ? -.25 : 1) : 0;
    }
  },disconnect(){}};
  const context={sampleRate:rate,get currentTime(){return bin/trailHz;},createAnalyser:()=>analyser};
  const trail=connectWaveTrail({context,connect(){},disconnect(node){assert.equal(node,analyser);detached=true;}});
  const read=()=>trail.read((bin-20)/trailHz); // Device is 250ms behind rendering.
  for(;bin<=100;bin++)read();
  assert.equal(trail.pixels[trail.head*4+1],255);
  assert.equal(trail.pixels[trail.head*4],128);
  for(;bin<=120;bin++)read();
  assert.equal(trail.pixels[trail.head*4+1],0);
  assert.equal(trail.pixels[((trail.head-14+trailStorage)%trailStorage)*4+1],255);
  bin--;const before=reads;read();assert.equal(reads,before);
  bin+=1000;read();
  assert.ok(trail.pixels.every(v=>v===0));
  assert.equal(trail.length,trailSize);
  trail.close();assert.ok(detached);
});

test("Bandstand trades the lead, sings in canon, then closes together", async () => {
  const {bags}=JSON.parse(await readFile(new URL("../public/aesthetic.computer/bags.json",import.meta.url)));
  const pieces=bags.duet.items.map(i=>Array.from(i.code.matchAll(/!s-([a-z]+)-8-60/g),m=>sliceScore[m[1]]));
  for(const [shot,stems] of pieces.entries()){
    assert.deepEqual(stems.map(s=>s.figure),["mina","remy","drummer"]);
    assert.ok(stems.every(s=>s.shot===shot && s.notes.length===64 && s.scenery==="bandstand"));
    const tracks=stems.map(stem=>{
      const pcm=new Int16Array(8*hz);
      renderSlice(stem,pcm,hz);
      return pcm;
    });
    let peak=0;
    for(let i=0;i<tracks[0].length;i++) {
      const sum=tracks[0][i]+tracks[1][i]+tracks[2][i];
      peak=Math.max(peak,Math.abs(sum)/(32768*Math.sqrt(3)));
    }
    assert.ok(peak<.90,"keep headroom for the three-pane mix");
  }
  const [girl,boy]=pieces[0];
  assert.ok(girl.notes[0]>0 && boy.notes.slice(0,16).every(n=>n===0));
  assert.ok(boy.notes[16]>0 && girl.notes.slice(16,32).every(n=>n===0));
  assert.equal(pieces[2][0].notes[0]-pieces[2][1].notes[8],12);
  const [lead,harmony]=pieces.at(-1);
  assert.equal(lead.notes[48]-harmony.notes[48],12);
});

test("the inlet follows signed travel and the outlet keeps previously played audio", async () => {
  const {drawInstrument}=await import("../public/aesthetic.computer/lib/instrument-disc.mjs");
  const {trailSize,trailStorage}=await import("../public/aesthetic.computer/lib/wave-trail.mjs");
  const g=new Float32Array(11),width=320,height=180;
  const tape={style:"hello",figure:"mina",discImage:{height:160},scenery:{},duration:8,
    waveMin:new Float32Array(1280),waveMax:new Float32Array(1280)};
  const trail={length:trailSize,head:0,pixels:new Uint8Array(trailStorage*4)};
  trail.pixels.fill(192);
  const dots=new Map();
  const ctx={canvas:{},save(){},restore(){},translate(){},scale(){},drawImage(){},
    fillRect(x,y,w,h){dots.set(x,h);}};
  function render(rate){
    dots.clear();drawInstrument(ctx,tape,3,width,height,g,1,trail,rate);
    return Math.floor(g[4]);
  }
  const head=render(1);
  tape.waveMax[3*160+18]=1;
  render(1);
  assert.ok(dots.get(head-18)>4);
  assert.ok(dots.get(head+30)>4);
  render(-1);
  assert.equal(dots.get(head-18),1);
  assert.ok(dots.get(head+30)>4);
  trail.pixels.fill(0);render(1);
  assert.equal(dots.get(head+30),1);
});

test("Silver Room contains four independent vocal parts and finished frames in every section",async()=>{
  const {openBakedTape}=await import("../public/aesthetic.computer/lib/baked-tape.mjs");
  const {gunzipSync}=await import("node:zlib");
  const root=new URL("../public/aesthetic.computer/",import.meta.url);
  const {bags}=JSON.parse(await readFile(new URL("bags.json",root)));
  const colors=(rgba)=>{
    let cyan=0,amber=0,red=0;
    for(let i=0;i<rgba.length;i+=4){
      const r=rgba[i],g=rgba[i+1],b=rgba[i+2];
      if(r<125 && g>190 && b>200)cyan++;
      if(r>210 && g>130 && g<205 && b<106)amber++;
      if(r===255 && g===0 && b===0)red++;
    }
    return {cyan,amber,red};
  };
  for(const [shot,section] of bags.quartet.items.entries()) {
    assert.ok(section.code.startsWith("split:quad:edge~"));
    const styles=Array.from(section.code.matchAll(/!s-([a-z]+)-8-60/g),m=>m[1]);
    const stems=styles.map(style=>sliceScore[style]);
    assert.deepEqual(stems.map(s=>s.figure),["ada","june","ruth","bea"]);
    const sum=new Float32Array(8*hz);
    for (const [i,stem] of stems.entries()) {
      assert.ok(stem.baked && stem.timbre==="singer" && stem.shot===shot);
      const pcm=new Int16Array(sum.length);renderSlice(stem,pcm,hz);
      assert.ok(pcm.some(sample=>sample>1000));
      for(let j=0;j<sum.length;j++)sum[j]+=pcm[j]/65536;
      const compressed=await readFile(new URL("media/silver-room/"+styles[i]+".frames.gz",root));
      const raw=gunzipSync(compressed);
      const clip=openBakedTape(raw.buffer.slice(raw.byteOffset,raw.byteOffset+raw.length));
      assert.deepEqual([clip.width,clip.height,clip.frames,clip.fps],[320,180,480,60]);
      const pixels=new Uint8Array(clip.width*clip.height*4);
      clip.decode(clip.indexAt(2.125),pixels);
      const ink=colors(pixels);
      assert.ok(ink.red && ink.cyan && ink.amber,styles[i]);
      const reference=pixels.slice();
      clip.decode(clip.indexAt(3.5),pixels);
      assert.notDeepEqual(pixels,reference);
      clip.decode(clip.indexAt(2.125-8),pixels);
      assert.deepEqual(pixels,reference);
    }
    let peak=0;for(const v of sum)peak=Math.max(peak,Math.abs(v));
    assert.ok(peak<.90);
  }
});

test("the time string follows the sounding spring across signed cruises, split grids and device rates", async t => {
  const {releasedTimeString} = await import("../public/aesthetic.computer/lib/pitch-string.mjs");
  t.after(() => { globalThis.sampleRate = hz; });
  for (const deviceRate of [44100, 48000, 96000]) {
    globalThis.sampleRate = deviceRate;
    const sourceRate = 48000, source = new Float32Array(sourceRate * 3);
    for (const split of [true,false]) for (const direction of [-1,1]) {
      const deck = player(source,sourceRate);
      const block = 128, start = -.65 * direction;
      deck.deckDirection = direction;
      if (split) { deck.deckZeroFrame = -8192; deck.followDeckGrid(0,block); }
      deck.deckZeroFrame = null;
      deck.update({sampleSpeed:start, pitch:1.25});
      const head = deck.progress();
      deck.update(split ? {releaseTime:true} : {soloCruise:direction});
      assert.equal(deck.progress(),head);
      if (split) deck.deckZeroFrame = -8192;
      let firstCrossing, trough=0, prior=head, settled, phaseSteering=false;
      for (let i=0; i<deviceRate*.60; i++) {
        if (split && i%block===0) deck.followDeckGrid(i,block);
        deck.next(i%block);
        const {rate,pitch,timeSpring} = deck.deckState();
        assert.equal(pitch,1.25);
        if (timeSpring !== 0) {
          const freeRate = direction + (start-direction)*timeSpring;
          if (!split || i < deviceRate*.12) assert.ok(Math.abs(rate-freeRate) < 1e-12);
          else if (Math.abs(rate-freeRate) > .005) phaseSteering=true;
          const t=(i+1)/deviceRate;
          assert.ok(Math.abs(timeSpring-releasedTimeString({at:0},1000*t,undefined)) < .001);
          assert.equal(releasedTimeString({at:0},1000*t,timeSpring),timeSpring);
        } else if (settled === undefined) settled=i/deviceRate;
        if (timeSpring < 0 && firstCrossing===undefined) firstCrossing=i/deviceRate;
        trough=Math.min(trough,timeSpring);
        const position=deck.progress(), delta=(position-prior)*(source.length-1);
        const traveled=delta-Math.round(delta/source.length)*source.length;
        assert.ok(Math.abs(traveled - rate*sourceRate/deviceRate) < .00001, [deviceRate,split,direction,i,traveled,rate]);
        prior=position;
      }
      assert.ok(firstCrossing>.08 && firstCrossing<.10);
      assert.ok(trough < -.11 && trough > -.13);
      assert.ok(settled > .38 && settled < .6);
      if (split) assert.ok(phaseSteering, "net phase starts recovering while the string still rings");
      if (!split) assert.ok(Math.abs(deck.deckState().rate-direction) < 1e-12);
    }
  }
});

test("regrabbing a ringing time string cancels its return from the current sample", () => {
  const deck = player(new Float32Array(hz));
  deck.update({sampleSpeed:3});
  deck.update({soloCruise:1});
  for (let i=0; i<.1*hz; i++) deck.next(i%128);
  const state=deck.deckState(), head=deck.progress();
  assert.ok(state.timeSpring<0);
  deck.update({scrubRate:-.625});
  assert.equal(deck.progress(),head);
  assert.equal(deck.deckState().rate,state.rate);
  assert.equal(deck.deckState().timeSpring,undefined);
  for (let i=0; i<.2*hz; i++) deck.next(i%128);
  assert.equal(deck.deckState().rate,-.625);
});

test("spatial tape motion brakes through zero, slips on turns and accelerates from rest", t => {
  t.after(() => {globalThis.sampleRate=hz;});
  for (const deviceRate of [44100, 48000, 96000]) {
    globalThis.sampleRate=deviceRate;
    const deck=player(new Float32Array(hz*2));
    const run=seconds => {
      const samples=[];
      for (let i=0;i<Math.round(seconds*deviceRate);i++) {
        deck.next(i%128); samples.push(deck.deckState().rate);
      }
      return samples;
    };
    deck.update({sampleSpeed:0});
    deck.update({spatialRate:2});
    const forward=run(.9);
    const halfAcceleration=forward.findIndex(r=>r>=1)/deviceRate;
    assert.ok(halfAcceleration>.08 && halfAcceleration<.11);
    deck.update({spatialRate:-2});
    const reverse=run(.95);
    const stop=reverse.findIndex(r=>r<=0)/deviceRate;
    assert.ok(stop>.05 && stop<.075 && stop<halfAcceleration);
    assert.ok(reverse.every((r,i)=>!i || Math.abs(r-reverse[i-1])<.002));
    assert.ok(Math.abs(reverse.at(-1)+2)<1e-6);
    deck.update({spatialRate:0});
    const braked=run(.95);
    assert.equal(braked.at(-1),0);
    assert.ok(braked.every(r=>r<=0));

    deck.update({spatialRate:3});
    const moving=run(.08).at(-1);
    deck.update({spatialRate:-3});
    const turned=run(.002).at(-1);
    assert.ok(turned>moving, "momentum carries the sounding head briefly past a target reversal");
    assert.ok(run(.20).at(-1)<0);
  }
});

test("releasing a moving positional pull carries momentum into its damped time spring", () => {
  const deck=player(new Float32Array(2*hz));
  deck.update({spatialRate:3});
  for (let i=0;i<.055*hz;i++) deck.next(i%128);
  const before=deck.deckState().rate, head=deck.progress();
  deck.update({soloCruise:1});
  assert.equal(deck.progress(),head);
  let peak=before, rebound=1;
  for(let i=0;i<hz;i++){
    deck.next(i%128);
    const {rate}=deck.deckState();
    if(i<.03*hz) peak=Math.max(peak,rate);
    rebound=Math.min(rebound,rate);
  }
  assert.ok(peak>before+.01);
  assert.ok(rebound<.98);
  assert.equal(deck.deckState().rate,1);
});
