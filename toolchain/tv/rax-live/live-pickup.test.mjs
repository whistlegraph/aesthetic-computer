import test from "node:test";
import assert from "node:assert/strict";
import { runInNewContext } from "node:vm";
import { readFileSync } from "node:fs";
import {
  installPickup,
  patchHostVoice,
  patchMovingPickup,
  patchPickup,
} from "./live-pickup.mjs";

const read = (name) =>
  readFileSync(
    new URL("../../../rax/" + name + ".mjs", import.meta.url),
    "utf8",
  );
test("the film gate, direction and rack focus steer a bounded receiver with smooth cuts", () => {
  const ctx = { raxLens: { focalLength: 60, focus: 10 } };
  runInNewContext("(" + installPickup + ")()", ctx);
  const param = (value) => ({
    value,
    setTargetAtTime(v, t, tau) {
      this.value = v;
      this.tau = tau;
    },
  });
  const listener = {
    positionX: param(2),
    positionY: param(1),
    positionZ: param(2),
    forwardX: param(0),
    forwardY: param(0),
    forwardZ: param(-1),
  };
  const node = () => ({
    connect(next) {
      this.out = next;
      return next;
    },
    frequency: param(0),
    Q: param(0),
    gain: param(1),
  });
  const pan = {
    context: {
      listener,
      currentTime: 0,
      createGain: node,
      createBiquadFilter: node,
    },
  };
  const at = { x: 2, y: 1, z: -8 },
    bus = node();
  const high = ctx.livePickup(pan, bus, at),
    low = high.out,
    level = low.out;
  assert.equal(level.out, bus);
  assert.equal(level.gain.value, 6);
  assert.ok(high.frequency.value > 250 && low.frequency.value < 4100);
  ctx.raxLens.focalLength = 22;
  ctx.liveAim(pan, at);
  assert.ok(level.gain.value > 1 && level.gain.value < 3);
  ctx.raxLens.focalLength = 60;
  ctx.raxLens.focus = 3;
  ctx.liveAim(pan, at);
  assert.ok(level.gain.value < 1);
  ctx.raxLens.focus = 10;
  listener.forwardZ.value = 0;
  listener.forwardY.value = 1;
  ctx.liveAim(pan, at);
  assert.ok(Math.abs(level.gain.value - 0.55) < 0.008);
  assert.equal(level.gain.tau, 0.085);
  ctx.liveAim(pan, { x: 2, y: 11, z: 2 });
  assert.equal(level.gain.value, 6);
  ctx.livePOV = true;
  ctx.liveAim(pan, at);
  assert.equal(level.gain.value, 1);
  ctx.livePOV = false;
  ctx.liveAim(pan, { x: NaN, y: 0, z: 0 });
  assert.equal(level.gain.value, 1);
});

test("host is centered across camera cuts while guest speech retains its position", () => {
  const cmd =
    "my.voice = sfx.speech(buffer, voxMouth(my.seat), { volume: quiet ? .56 : 1 });";
  const ctx = {
    my: { seat: 2 },
    quiet: true,
    voxMouth: (seat) => seat,
    sfx: {
      audio: { createBuffer: () => ({ getChannelData: () => mono }) },
      speech: (...args) => args,
    },
    buffer: {
      numberOfChannels: 2,
      length: 2,
      getChannelData: (i) => (i ? [1, 0] : [0, -1]),
    },
  };
  const mono = new Float32Array(2);
  runInNewContext("(" + installPickup + ")()", ctx);
  runInNewContext(patchHostVoice(cmd), ctx);
  assert.deepEqual([...mono], [0.5, -0.5]);
  assert.equal(ctx.my.voice[1], null);
  assert.equal(ctx.my.voice[2].spatial, false);
  assert.equal(ctx.my.voice[2].volume, 0.56);
  ctx.quiet = false;
  runInNewContext(patchHostVoice(cmd), ctx);
  assert.equal(ctx.my.voice[0], ctx.buffer);
  assert.equal(ctx.my.voice[1], 2);
  assert.equal(ctx.liveAudioZoom.centered, 1);
});

test("world sounds, radios, held tones, skate wheels and drones use their own pickup", () => {
  const sfx = patchPickup(read("sfx"));
  assert.equal(sfx.match(/globalThis.livePickup\(/g).length, 4);
  for (const kind of ["skate", "drone"]) {
    const source = read(kind + "-sfx");
    const body = patchMovingPickup(source, kind);
    assert.equal(body.match(/globalThis.livePickup\(/g).length, 2);
    assert.match(body, /globalThis.liveAim/);
  }
  assert.throws(() => patchPickup(""), /hook/);
  assert.throws(() => patchHostVoice(""), /hook/);
});

test("spatial speech keeps the game's choice of live or scheduled output", () => {
  const old = "gain.connect(pan).connect(this.output);";
  const current = "gain.connect(pan).connect(out);";
  const source = read("sfx").replace(old, current);
  const patched = patchPickup(source);
  assert.ok(patched.includes("gain.connect(pan).connect(globalThis.livePickup(pan, out, at));"));
  const legacy = source.replace(current, old);
  assert.ok(patchPickup(legacy).includes("globalThis.livePickup(pan, this.output, at)"));
  assert.throws(() => patchPickup(source + old), /hook/);
  assert.throws(() => patchPickup(source.replace(current, "")), /hook/);
});
