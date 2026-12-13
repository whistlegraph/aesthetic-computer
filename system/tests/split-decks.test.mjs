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
