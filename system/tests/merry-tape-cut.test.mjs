import test from "node:test";
import assert from "node:assert/strict";

test("a queued tape starts on its output sample, including inside a worklet block", async () => {
  let Processor;
  globalThis.AudioWorkletProcessor = class { port = {postMessage() {},close() {}}; };
  globalThis.registerProcessor = (_, ctor) => { Processor = ctor; };
  globalThis.currentFrame = 0;
  globalThis.currentTime = 0;
  globalThis.sampleRate = 48000;
  await import("../public/aesthetic.computer/lib/speaker.mjs");
  const processor = new Processor({processorOptions: {bpm: 120}});
  const send = data => processor.port.onmessage({data});
  const makeBuffer = values => ({channels: [Float32Array.from(values)], length: values.length, sampleRate});
  const id = "tape:audio_test";
  send({type: "sound", data: {id, type: "sample", volume: 1, attack: 0, decay: 0, options: {
    label: "tape:audio", buffer: makeBuffer([0.125, 0.25]), loop: true, tapeStartFrame: 0,
  }}});
  const cut = (frame, token, values) => send({type: "tape:queue-cut", id, frame, token, buffer: makeBuffer(values)});
  cut(161, 1, [0.5, 0.75, 1]);
  cut(165, 1, [0.5, 0.75, 1]); // Tempo edit replaces the outstanding boundary.
  const render = frame => {
    globalThis.currentFrame = frame;
    globalThis.currentTime = frame / sampleRate;
    const block = [new Float32Array(128), new Float32Array(128)];
    processor.process([], [block]);
    return block[0];
  };
  render(0);
  const block = render(128);
  const gain = block[0] / 0.125;
  assert.ok(gain > 0);
  for (let i = 0; i < block.length; i++) {
    const expected = i < 37 ? [0.125, 0.25][i % 2] : [0.5, 0.75, 1][(i - 37) % 3];
    assert.ok(Math.abs(block[i] - gain * expected) < 1e-6, "sample " + (i + 128));
  }
  cut(257, 2, [0]);
  send({type: "tape:cancel-cuts", id});
  assert.ok(render(256).every(x => x > 0));

  // Drag the tempo between samples of the current loop. The old boundary moves,
  // the read head continues from the same sample, and the new tape inherits 0.5x.
  cut(425, 3, [0.25, 0.5]);
  send({type: "tape:tempo", id, token: 3, frame: 401, nextFrame: 449, rate: 0.5});
  const edited = render(384);
  const old = [0.5, 0.75, 1], next = [0.25, 0.5];
  for (let i = 0; i < edited.length; i++) {
    const frame = i + 384;
    const position = frame < 401 ? frame - 165 : frame < 449
      ? 401 - 165 + (frame - 401) / 2 : (frame - 449) / 2;
    const samples = frame < 449 ? old : next;
    const index = Math.floor(position) % samples.length;
    const value = samples[index] + (position % 1) * (samples[(index + 1) % samples.length] - samples[index]);
    assert.ok(Math.abs(edited[i] - gain * value) < 1e-6, "live tempo at sample " + frame);
  }
  // A rejoining lane accelerates continuously through a quantum boundary.
  // Verify every output sample and the precise onset shared with other lanes.
  const ramp = Array.from({length:128}, (_, index) => index / 128);
  cut(512, 4, ramp);
  send({type:"tape:glide", id, frame:551, endFrame:667, rate:1.75});
  cut(667, 5, [0.875, 0.625]);
  const samples = [...render(512), ...render(640)];
  let head = 0;
  for (let i = 0; i < samples.length; i++) {
    const frame = i + 512;
    const index = Math.floor(head) % ramp.length;
    const expected = frame >= 667 ? [0.875, 0.625][(frame - 667) % 2]
      : ramp[index] + (head % 1) * (ramp[(index + 1) % ramp.length] - ramp[index]);
    assert.ok(Math.abs(samples[i] - gain * expected) < 1e-6, "glide at output sample " + frame);
    const u = Math.max(0, Math.min(1, (frame + 0.5 - 551) / 116));
    head += 1 + 0.75 * u * u * (3 - 2 * u);
  }
  let waveforms;
  processor.port.postMessage = message => { if (message.type === "waveforms") waveforms=message.content; };
  send({type:"get-waveforms"});
  assert.equal(waveforms.left.length, Math.round(sampleRate / 200));
  assert.deepEqual(waveforms.left, samples.slice(-waveforms.left.length));
  send({type:"split:dispose"});
  assert.equal(processor.process([], [[new Float32Array(128),new Float32Array(128)]]), false);

});

test("a held two-axis merry cuts PCM at the scheduled sample with continuous tempo and pitch", async () => {
  const {default:Synth} = await import("../public/aesthetic.computer/lib/sound/synth.mjs");
  const hz = globalThis.sampleRate = 48000;
  const buffer = value => ({length:hz, sampleRate:hz, channels:[new Float32Array(hz).fill(value)]});
  const outgoing=buffer(-.4), incoming=buffer(.7);
  for (const speed of [-2.5, .6]) {
    const deck=new Synth({id:"performed", type:"sample", volume:1, duration:Infinity, attack:0, decay:0,
      options:{buffer:outgoing,loop:true,speed:1,startSample:0,endSample:hz-1,deckPitch:1}});
    deck.update({spatialRate:speed,scrubPitch:1.4});
    for(let i=0; i<hz; i++) deck.next(i%128);
    const before=deck.deckState();
    assert.equal(before.rate,speed);
    assert.equal(before.audiblePitch,1.4);
    deck.setTapeRate(.75);
    const cut=73, pcm=[];
    for(let i=0;i<128;i++) {
      if(i===cut) { deck.cutTape(incoming,0,.75); assert.equal(deck.progress(),0); }
      pcm.push(deck.next(i));
      assert.equal(deck.deckState().rate,speed);
      assert.equal(deck.deckState().audiblePitch,1.4);
      if (i>=cut) {
        const head=((i-cut+1)*speed%hz+hz)%hz;
        assert.ok(Math.abs(deck.progress()*(hz-1)-head)<1e-7);
      }
    }
    for(let i=0;i<pcm.length;i++) assert.ok(Math.abs(pcm[i] - (i<cut?-.4:.7))<1e-6);
    const progress=deck.progress();
    deck.update({soloCruise:.75,releasePitch:true});
    assert.equal(deck.progress(),progress);
    for(let i=0;i<hz;i++) deck.next(i%128);
    assert.equal(deck.deckState().rate,.75);
    assert.equal(deck.deckState().audiblePitch,1);
    deck.cutTape(outgoing,0,.75);
    assert.equal(deck.progress(),0);
    assert.equal(deck.deckState().rate,.75);
  }
});

test("mo8* solos keeps its prepared cut when both performance axes are held", async t => {
  const {boot,act,leave}=await import("../public/aesthetic.computer/disks/video.mjs");
  const {bags}=JSON.parse(await (await import("node:fs/promises")).readFile(
    new URL("../public/aesthetic.computer/bags.json",import.meta.url)));
  const {generatedTapeRecipe}=await import("../public/aesthetic.computer/lib/bag-address.mjs");
  const pipeline=bags.solos.items.map(({code})=>({piece:generatedTapeRecipe("!"+code), duration:8}));
  const merry={running:true,loop:true,pipeline,currentIndex:0,currentPieceStart:3000,
    timeRate:1,wallTimeForScore:t=>t};
  const messages=[], send=m=>messages.push(m);
  const api={system:{merry},rec:{presenting:true,playing:true,presentProgress:.6},sound:{},
    gizmo:{EllipsisTicker:class{}},params:pipeline[0].piece.split("~").slice(1),wipe(){},send};
  globalThis.location=new URL("https://aesthetic.computer/mo8*~%5Esolos");
  t.after(()=>{leave(api);delete globalThis.location;});
  boot(api);
  assert.equal(messages.find(m=>m.type==="tape:play-synth").content.soloDeck,true);
  act({...api,event:{is:type=>type==="split:stick",content:{x:-.8,y:-.6}}});
  assert.ok(messages.find(m=>m.type==="tape:audio-rate").content.spatialRate < -1);
  assert.ok(messages.find(m=>m.type==="tape:audio-pitch").content > 1);
  merry.currentIndex=1; merry.currentPieceStart+=8000;
  assert.ok(merry.cutSynth(pipeline[1].piece));
  const cut=messages.filter(m=>m.type==="tape:play-synth").at(-1).content;
  assert.equal(cut.replace,true);
  assert.equal(cut.cutAt,11000);
  assert.equal(cut.span,8);
});
