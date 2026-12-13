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
