import test from "node:test";
import assert from "node:assert/strict";
import { runInNewContext } from "node:vm";
import { readFileSync } from "node:fs";
import {
  patchFootfalls,
  patchHostAudio,
  installGameAudio,
  installMotionSource,
} from "./live-audio.mjs";
import { mixer } from "./live-voice.mjs";

test("each replacement document wakes game audio only in spectator mode", async () => {
  let init;
  await installGameAudio(
    {
      exposeBinding() {},
      route() {},
      addInitScript(fn) {
        init = fn;
      },
    },
    mixer(30),
  );
  for (let i = 0; i < 2; i++) {
    let wake,
      calls = 0,
      state;
    const browser = {
      station: {},
      AC: {
        startAudio() {
          calls++;
          state = "running";
        },
      },
      setInterval(fn) {
        wake = fn;
      },
    };
    runInNewContext(`(${init})()`, browser);
    wake();
    assert.equal(calls, 0);
    browser.raxDebug = () => ({ watchOnly: true });
    wake();
    assert.equal(calls, 1);
    browser.raxAudio = () => ({ state });
    wake();
    assert.equal(calls, 1);
    state = "suspended";
    wake();
    assert.equal(calls, 2);
  }
});

test("motion keeps both game buses and bypasses HRTF inside the player's head", () => {
  const ctx = { station: { subject: 0 } };
  runInNewContext(`(${installMotionSource})()`, ctx);
  const param = () => ({
    value: 1,
    cancelScheduledValues() {},
    setValueAtTime(v) {
      this.value = v;
    },
    setTargetAtTime(v, t, tau) {
      this.value = v;
      this.tau = tau;
    },
  });
  const node = () => ({
    gain: param(),
    outputs: [],
    connect(out) {
      this.outputs.push(out);
      return out;
    },
  });
  const listener = { positionX: { value: 8 } },
    output = node(),
    env = node();
  const audio = {
    listener,
    currentTime: 1,
    createGain: node,
    createPanner: () => ({
      ...node(),
      positionX: param(),
      positionY: param(),
      positionZ: param(),
    }),
  };
  const game = {
    ready: true,
    output,
    audio,
    environmentOutput: () => env,
    ear: { x: 8, y: 0, z: 0 },
  };
  const move = (x) => ctx.liveMotion(game, { x, y: 0, z: 0 });
  const actor = move(1);
  for (const [source, bus] of [
    [actor.output, output],
    [actor.environment, env],
  ]) {
    const [direct, pan] = source.outputs;
    assert.equal(pan.panningModel, "HRTF");
    assert.equal(direct.outputs[0], bus);
    assert.equal(pan.outputs[0].outputs[0], bus);
    assert.equal(direct.gain.value, 0);
    assert.equal(pan.outputs[0].gain.value, 1);
  }
  const [direct, pan] = actor.output.outputs;
  assert.equal(move(2), actor);
  assert.equal(pan.positionX.tau, 0.018);
  ctx.livePOV = true;
  move(3);
  assert.equal(direct.gain.value, 1);
  assert.equal(pan.outputs[0].gain.value, 0);
  ctx.livePOV = false;
  move(8);
  assert.equal(direct.gain.value, 1);
  move(4);
  assert.equal(direct.gain.value, 0);
  assert.equal(pan.positionX.value, 4);
  assert.equal(listener.positionX.value, 8);
  assert.equal(game.output, output);
});

const readRax = (name) =>
  readFileSync(
    new URL("../../../rax/" + name + ".mjs", import.meta.url),
    "utf8",
  );

test("camera motion leaves later audio and renderer state in the outer frame",()=>{
  const signature="sfx.flutter(false);\n  }";
  const client=readRax("client").replace(signature,signature+"\n  let frameState=42;");
  const source=patchHostAudio(client);
  const begin=source.indexOf("const liveSeat = window.station");
  const end=source.indexOf("\n  {\n    const at = view.aimOrigin()",begin);
  assert.ok(begin>=0 && end>begin);
  const step="(()=>{"+source.slice(begin,end)+"\nreturn frameState;})()";
  const ctx={window:{liveMotion:()=>({})},snapshot:{},connected:false,freecam:null,lastMotionLook:null};
  assert.equal(runInNewContext(step,ctx),42);
});

test("the LIVE skips drain gulps and trims only the breaking wave", async () => {
  const src = patchHostAudio(readRax("client"));
  assert.doesNotMatch(src, /sfx\.drain\(/);
  assert.match(src, /window\.liveBreaker\(sfx, ocean.wash\)/);
  const ctx = {};
  runInNewContext(`(${installMotionSource})()`, ctx);
  const env = {}, levels = [];
  const game = {
    ready: true, environment: env,
    audio: { currentTime: 0, createGain: () => ({
      gain: {}, connect: out => assert.equal(out, env),
    }) },
    environmentOutput() { return this.environment; },
    breaker(wash) { levels.push([this.environmentOutput().gain.value, wash.cycle]); },
  };
  for (const cycle of [1, 1, 2]) ctx.liveBreaker(game, { age: 3, cycle });
  assert.deepEqual(levels, [[.25, 1], [.25, 1], [.25, 2]]);
  assert.equal(game.environment, env);
});

test("the broadcast hears only the subject's paint and motion without taking a seat", () => {
  const src = patchHostAudio(readRax("client"));
  const start = src.indexOf("const liveSeat = window.station");
  const listener = "\n  {\n    const at = view.aimOrigin()";
  const end = src.indexOf(listener, start);
  assert.ok(start >= 0 && end > start);
  const effects = [];
  const host = {
    alive: true,
    yaw: 30,
    pitch: 20,
    onGround: true,
    vx: 5,
    vz: 1,
  };
  const can = { kind: "spraypaint", holder: 0, sprayTip: { pressure: 0.67 } };
  const ctx = {
    seat: -1,
    player: null,
    window: { station: { host: 0, subject: 1 } },
    snapshot: { players: [{ alive: true }, host], items: [can] },
    connected: true,
    down: false,
    sheetOpen: true,
    document: { hidden: false },
    typing: () => false,
    radial: {},
    dock: false,
    nearing: false,
    touring: false,
    warp: false,
    held: false,
    joining: () => false,
    deckOut: () => false,
    replay: false,
    beatAt: () => 0,
    worldClock: 0,
    gamepad: {},
    pad: {},
    keys: new Set(),
    lastMotionLook: null,
    clamp: (v, min, max) => Math.min(max, Math.max(min, v)),
    platformSlab: () => null,
    ocean: null,
    feetWet: () => false,
    contactLevelAt: () => 0,
    flutterLevel: () => 0,
    room: "origin",
    elapsed: 1 / 60,
    lockOn: false,
    performance,
    sfx: new Proxy(
      {},
      {
        get:
          (_, k) =>
          (...args) =>
            effects.push([k, ...args]),
      },
    ),
  };
  ctx.window.raxSfx = ctx.sfx;
  ctx.window.liveMotion = (sfx) => sfx;
  const listenerBlock = (source) => {
    const first = source.indexOf(listener);
    const last = source.indexOf("// (Everyone but this page", first);
    assert.ok(first >= 0 && last > first);
    return source.slice(first, last);
  };
  const spatial = (source) =>
    listenerBlock(source)
      .split("\n")
      .filter((line) =>
        /const at =|tones.update|sfx\.waterAt|liveRadios\(/.test(line),
      );
  assert.equal(spatial(src).length, 4);
  assert.deepEqual(spatial(src), spatial(readRax("client")));
  const step = () => runInNewContext("{" + src.slice(start, end) + "}", ctx);
  step();
  assert.ok(
    effects.some(
      ([name, speed, , foot]) => name === "motion" && speed > 0 && foot,
    ),
  );
  assert.equal(
    effects.some(([name]) => name === "spray"),
    false,
  );
  can.holder = 1;
  step();
  assert.deepEqual(
    effects.filter(([name]) => name === "spray"),
    [["spray", 0.335]],
  );
  delete can.sprayTip;
  step();
  assert.equal(effects.filter(([name]) => name === "spray").length, 1);
  assert.equal(ctx.seat, -1);
  assert.equal(ctx.player, null);
  assert.equal(ctx.lastMotionLook.seat, 1);
  assert.throws(() => patchHostAudio(""), /motion/);
});
test("only the subject's actual gait strikes trigger steps, once per frame", () => {
  const src = patchFootfalls(readRax("view"));
  const start = src.indexOf("if (!far && !asleep && p.alive && rig.gait.strike");
  const end = src.indexOf("\n        }\n", start) + 11;
  assert.ok(start >= 0 && end > start + 11);
  let count = 0;
  const ctx = {
    station: { host: 1, subject: 0 },
    i: 1,
    far: false,
    asleep: false,
    p: { alive: true },
    rig: { gait: { strike: { travel: 0.7, side: 0 }, feet: [{}] } },
    waterMotion: { foot: () => false },
    now: 4,
    focusedBowl: null,
    onFootfall: () => count++,
  };
  const step = () => runInNewContext(src.slice(start, end), ctx);
  step();
  assert.equal(count, 0);
  ctx.i = 0;
  ctx.rig.gait.heardAt = null;
  step();
  step();
  assert.equal(count, 1);
  assert.throws(() => patchFootfalls(""), /footfalls/);
});

test("wet footsteps keep the water flag and follow the featured player", () => {
  const source = readRax("client")
    .replace(/const playFootfall = (?:strike|\([^)]*\)) => \{/, "const playFootfall = (strike,wetStep) => {")
    .replace(/  \/\/ The listener is wherever[^\n]*\n  \{\n(?:    const body = [^\n]+\n)?    const at = [^\n]+/, "  {\n    const at = view.aimOrigin();");
  const audio = patchHostAudio(source);
  assert.match(audio, /const playFootfall = \(strike,wetStep\) => \{ const player = snapshot/);
  assert.ok(audio.indexOf("const at = view.aimOrigin()", audio.indexOf("const liveSeat =")) > 0);
  // (And the holiday bowl's snow, a third word of the same call.)
  assert.match(patchHostAudio(source.replace("(strike,wetStep) => {", "(strike,wetStep,snow) => {")), /\(strike,wetStep,snow\) => \{ const player = snapshot/);
  const trigger = patchFootfalls("if (i===seat) onFootfall?.(strike,wetStep);");
  const heard = [];
  for (const i of [1, 2])
    runInNewContext(trigger, {
      i, station: { subject: 2 }, seat: -1, strike: i, wetStep: true,
      onFootfall: (...args) => heard.push(args),
    });
  assert.deepEqual(heard, [[2, true]]);
});

test("the LIVE suppresses the separate outage sound and room distortion", () => {
  const source = readRax("client");
  const client = source.includes("sfx.down(decayOf(now));") ? source : source
    .replace("silence: lostOf(now),", "silence: roomDistortion(loss, now, reducedMotion.matches),")
    .replace("decay: (() => { const g = decayOf(now); sfx.down(g); return g; })(),", "")
    .replace("sfx.shoddy(radio);", "sfx.shoddy(radio);\n  sfx.down(decayOf(now));");
  const body = patchHostAudio(client);
  assert.doesNotMatch(body, /sfx\.down\(|silence: roomDistortion/);
  assert.match(body, /silence: 0,/);
});

test("the LIVE omits link noise and picture breakup while keeping the room mix", () => {
  const client = readRax("client");
  const body = patchHostAudio(client);
  assert.doesNotMatch(body, /sfx\.(shoddy|down)\(/);
  for (const hook of [
    "radio: null,",
    "silence: 0,",
    ...(client.includes("decay: (() =>") ? ["decay: 0,"] : []),
    "offline: false,",
    "speakerPressure: towerSamples",
    "sfx.motion(",
  ])
    assert.ok(body.includes(hook), hook);
});

test("the camera controls immersion and surf, with body rush in first person", async () => {
  const { surfAt, waterSurface, voyage } = await import(
    "../../../rax/bowl-ship.mjs"
  );
  const { immersion } = await import("../../../rax/dive.mjs");
  const src = patchHostAudio(readRax("client"));
  const section = (start, end) => {
    const i = src.indexOf(start),
      j = src.indexOf(end, i);
    assert.ok(i >= 0 && j > i);
    return src.slice(i, j);
  };
  const ambient = section("function ambientState(", "const rotorFrequency");
  const wet = section("sfx.waterAt(at &&", "const listening = at");
  const call = section("sfx.ambient(ambientState(", "; // 🌫");
  const ocean = voyage(Date.UTC(2026, 11, 13) / 1000 + 16);
  const camera = { x: 10, y: 5, z: 2, vx: 0, vz: 0 };
  const player = { x: 0, y: 1.7, z: 0, vx: 6, vz: 8, vy: -4 };
  const f = { x: 0, y: 0, z: 1 };
  const measure = (at, liveBody, livePOV = false) => {
    let immersionValue, state;
    runInNewContext(ambient + wet + call, {
      at,
      liveBody,
      ocean,
      f,
      immersion,
      surfAt,
      waterSurface,
      seat: -1,
      freecam: camera,
      room: "origin",
      placeOf: () => null,
      skyPhase: () => 0,
      sun: () => 1,
      weather: null,
      platformSlab: () => null,
      PLAIN_ROOF: true,
      snapshot: { players: [liveBody] },
      livePOV,
      station: { subject: 0 },
      performance,
      listeningToWorld: () => true,
      sfx: {
        waterAt: (value) => (immersionValue = value),
        ambient: (s) => (state = s),
      },
    });
    return [immersionValue, state.surf, state.speed, state.fall];
  };
  assert.equal(immersion(waterSurface(ocean, 0, 0), player.y), 1);
  assert.deepEqual(measure(camera, player), [0, surfAt(ocean, camera), 0, 0]);
  assert.deepEqual(measure(player, camera), [1, surfAt(ocean, player), 0, 0]);
  assert.deepEqual(measure(player, player, true), [
    1,
    surfAt(ocean, player),
    10,
    4,
  ]);
  for (const vacant of [null, { ...player, y: NaN }])
    assert.deepEqual(measure(camera, vacant), [0, surfAt(ocean, camera), 0, 0]);
});
