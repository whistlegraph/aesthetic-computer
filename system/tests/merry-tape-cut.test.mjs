import test from "node:test";
import assert from "node:assert/strict";

test("a queued tape starts on its output sample, including inside a worklet block", async () => {
  let Processor;
  globalThis.AudioWorkletProcessor = class { port = {postMessage() {}}; };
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
});
