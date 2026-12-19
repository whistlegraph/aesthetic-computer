import { installPickup, patchPickup, patchMovingPickup } from "./live-pickup.mjs";
import { cameraRoute } from "./live-recovery.mjs";
// Mute radio receivers in the broadcast camera alone. Both renderers
// keep the game's SFX, synths and player voices.
export function studioSound(body) {
  const receiver = /^(\s*)roomRadio\(speaker,[^\n{]+\{/m;
  if (!receiver.test(body)) throw Error("Rax radio mixer changed");
  return body.replace(receiver, "$& return;");
}
// Tap only the dedicated Rax client's protected output. Never open a capture device.
export async function installGameAudio(page, mix, prepare = source => source) {
  await page.exposeBinding("raxPCM", ({ frame }, encoded, endTime, sampleEnd, epoch) => {
    if (
      frame === page.mainFrame() &&
      typeof encoded === "string" &&
      encoded.length === 5464 &&
      Number.isFinite(endTime)
    ) {
      const endMs = endTime - performance.timeOrigin;
      if (Math.abs(endMs - performance.now()) < 2000)
        mix.game(Buffer.from(encoded, "base64"), endMs, sampleEnd, epoch);
    }
  });
  await cameraRoute(page, "**/sfx.mjs*", async (route) => {
    const response = await route.fetch();
    const source = prepare(await response.text());
    const speaker = "volume.connect(audio.destination);";
    if (
      !source.includes(speaker) ||
      !source.includes("this.audio = new AudioContext()")
    )
      throw Error("Rax speaker path changed");
    const body = patchPickup(source)
      .replace(
        "this.audio = new AudioContext()",
        "this.audio = new AudioContext({sampleRate:48000})",
      )
      .replace(speaker, "await globalThis.routeGameSound(audio,volume);");
    await route.fulfill({ response, body });
  });
  for (const kind of ["skate", "drone"]) {
    await cameraRoute(page, `**/${kind}-sfx.mjs*`, async route => {
      const response = await route.fetch();
      const body = patchMovingPickup(await response.text(), kind);
      await route.fulfill({ response, body });
    });
  }
  await page.addInitScript(installPickup);
  await page.addInitScript(installMotionSource);
  await page.addInitScript(() => {
    // Rax can replace the entire document on a release. Each one needs
    // its own AudioContext, even though the encoder stays connected.
    const wake = () => {
      if (!globalThis.station || !globalThis.raxDebug?.().watchOnly) return;
      if (globalThis.raxAudio?.().state !== "running")
        globalThis.AC?.startAudio?.();
    };
    setInterval(wake, 750);
    globalThis.routeGameSound = async (audio, volume) => {
      if (audio.sampleRate !== 48000) throw Error("Unexpected Rax sample rate");
      const code = `
        registerProcessor('rax-feed', class extends AudioWorkletProcessor {
          constructor() {
            super();
            this.buf = new Int16Array(2048);
            this.i = 0;
          }
          process([channels]) {
            if (!channels.length) return true;
            const left = channels[0], right = channels[1] || left;
            for(let j=0; j<left.length; j++){
              this.buf[this.i++] = Math.round(Math.max(-1,Math.min(1,left[j]))*32767);
              this.buf[this.i++] = Math.round(Math.max(-1,Math.min(1,right[j]))*32767);
              if(this.i===this.buf.length) {
                this.port.postMessage({pcm:this.buf,end:(currentFrame+j+1)/sampleRate});
                this.i=0;
              }
            }
            return true;
          }
        });`;
      const url = URL.createObjectURL(
        new Blob([code], { type: "text/javascript" }),
      );
      try {
        await audio.audioWorklet.addModule(url);
      } finally {
        URL.revokeObjectURL(url);
      }
      function attach() {
        const tap = new AudioWorkletNode(audio, "rax-feed", {
          channelCount: 2,
          channelCountMode: "explicit",
        });
        let lastBlock = performance.now();
        tap.port.onmessage = ({ data }) => {
          lastBlock = performance.now();
          // Pair the sample clock with the same monotonic epoch as the
          // screencast. Correct for time spent waiting on the render thread.
          const endTime = performance.timeOrigin + lastBlock - (audio.currentTime - data.end)*1000;
          const encoded = btoa(
            String.fromCharCode(...new Uint8Array(data.pcm.buffer)),
          );
          globalThis.raxPCM(encoded, endTime, Math.round(data.end * 48000), performance.timeOrigin).catch(() => {});
        };
        // A silent output keeps Chrome pulling the graph without local playback.
        volume.connect(tap).connect(audio.destination);
        // Rebuild just the tap if the worklet stops delivering PCM.
        const timer = setInterval(() => {
          if (audio.state !== "running" || performance.now() - lastBlock < 2400)
            return;
          volume.disconnect(tap);
          tap.disconnect();
          tap.port.close();
          clearInterval(timer);
          attach();
        }, 1000);
      }
      attach();
    };
  });
}

// Keep the game's real listener at the rendered eye. The one body whose
// motion we synthesize on this seatless client is a source in that world.
export function installMotionSource() {
  // Keep the two long wave tails on the game's environmental bus. Give
  // just the crash its own trim, never the voices or continuous surf.
  let sea;
  globalThis.liveBreaker = (game, wash) => {
    if (!game.ready) return;
    if (!sea || sea.context !== game.audio) {
      const bus = game.audio.createGain();
      bus.gain.value = 0.25;
      bus.connect(game.environmentOutput());
      sea = Object.create(game);
      sea.context = game.audio;
      sea.environment = bus;
    }
    sea.breaker(wash);
  };
  let effects, context, paths, previous, close;
  // A first-person player's own steps and motion go straight to the
  // game buses. In third person the same sources belong at their body.
  function path(output) {
    const input = context.createGain(),
      direct = context.createGain();
    const spatial = context.createGain(),
      pan = context.createPanner();
    Object.assign(pan, {
      panningModel: "HRTF",
      distanceModel: "inverse",
      refDistance: 2,
      maxDistance: 60,
      rolloffFactor: 1.4,
    });
    input.connect(direct).connect(output);
    input.connect(pan).connect(globalThis.livePickup?.(pan, spatial) ?? spatial);
    spatial.connect(output);
    return { input, direct, spatial, pan };
  }
  globalThis.liveMotion = (game, actor) => {
    if (!game.ready) return game;
    if (context !== game.audio) {
      context = game.audio;
      paths = [path(game.output), path(game.environmentOutput())];
      effects = Object.create(game);
      effects.output = paths[0].input;
      effects.environment = paths[1].input;
      previous = close = undefined;
    }
    if (!actor || ![actor.x, actor.y, actor.z].every(Number.isFinite))
      return effects;
    const t = context.currentTime,
      ear = game.ear;
    const near =
      !!globalThis.livePOV ||
      (!!ear &&
        Math.hypot(actor.x - ear.x, actor.y - ear.y, actor.z - ear.z) <
          (close ? 0.25 : 0.05));
    const jump =
      !previous ||
      t - previous.t > 0.2 ||
      previous.seat !== globalThis.station?.subject ||
      Math.hypot(
        actor.x - previous.x,
        actor.y - previous.y,
        actor.z - previous.z,
      ) > 3;
    for (const { direct, spatial, pan } of paths) {
      globalThis.liveAim?.(pan, actor);
      if (near !== close) {
        for (const [param, value] of [
          [direct.gain, +near],
          [spatial.gain, +!near],
        ]) {
          if (close === undefined) param.value = value;
          else param.setTargetAtTime(value, t, 0.012);
        }
      }
      for (const axis of ["x", "y", "z"]) {
        const param = pan["position" + axis.toUpperCase()];
        if (jump) {
          param.cancelScheduledValues(t);
          param.setValueAtTime(actor[axis], t);
        } else if (previous[axis] !== actor[axis])
          param.setTargetAtTime(actor[axis], t, 0.018);
      }
    }
    close = near;
    previous = {
      x: actor.x,
      y: actor.y,
      z: actor.z,
      t,
      seat: globalThis.station?.subject,
    };
    return effects;
  };
}

// The watch connection has no player. Reuse the client's motion synthesis
// with the subject's public pose, scoped strictly to the sound block.
export function patchHostAudio(source) {
  const start = source.indexOf("const movingBody = seat < 0 ? freecam");
  // End at the motion reset itself. Later locals (e.g. the flower beat)
  // also feed the renderer and must stay in the enclosing step function.
  const reset = "sfx.flutter(false);\n  }";
  const stop = source.indexOf(reset, start);
  const end = stop + reset.length;
  if (start < 0 || stop < 0 || !source.slice(start, end).includes("sfx.motion("))
    throw Error("Rax motion sound changed");
  const motion = source
    .slice(start, end)
    .replace("document.hasFocus()", "true")
    .replace("canSpray()", "liveCan");
  let body =
    source.slice(0, start) +
    `
    const liveSeat = window.station?.subject ?? -1;
    const liveBody = liveSeat >= 0 && snapshot?.players?.[liveSeat]?.alive
      ? snapshot.players[liveSeat] : null;
    {
      const seat = liveSeat, player = liveBody;
      const sfx = window.liveMotion(window.raxSfx, player);
      const yaw = player?.yaw ?? 0, pitch = player?.pitch ?? 0;
      const liveCan = player && snapshot.items?.find(it =>
        it.kind === 'spraypaint' && it.holder === seat);
      if (connected && !down && liveCan?.sprayTip) {
        sfx.spray((liveCan.sprayTip.pressure ?? 1) * 0.5);
      }
      ${motion}
    }
  ` +
    source.slice(end);
  // Connection warnings belong to the local player. Keep the stage mix
  // and speaker pressure, even when the dedicated camera misses packets.
  const hooks = [
    // The drain can share its listening block with meteor sounds.
    [/(?:if \(listening && ocean\) )?sfx\.drain\(ocean\.wash\);/, ""],
    ["sfx.breaker(ocean.wash);", "window.liveBreaker(sfx, ocean.wash);"],
    // Leave immersion, surf, wind exposure and direction at the actual
    // camera ear. Only the first-person shot gets the rider's body rush.
    [
      "const body = seat >= 0 ? (player?.alive !== false ? player : null) : freecam;",
      "const body = seat >= 0 ? (player?.alive !== false ? player : null) : (globalThis.livePOV ? snapshot?.players?.[globalThis.station?.subject] : freecam);",
    ],
    [
      "const body = seat >= 0 && player?.alive !== false ? player : null;\n        sfx.air(",
      "const body = globalThis.livePOV ? liveBody : null;\n        sfx.air(",
    ],
    ["sfx.shoddy(radio);", ""],
    ["\n    radio,\n", "\n    radio: null,\n"],
    ["offline: sheetOpen && down,", "offline: false,"],
    ...(body.includes("sfx.down(decayOf(now));")
      ? [
          ["silence: roomDistortion(loss, now, reducedMotion.matches),", "silence: 0,"],
          ["sfx.down(decayOf(now));", ""],
        ]
      : [
          ["silence: lostOf(now),", "silence: 0,"],
          ["decay: (() => { const g = decayOf(now); sfx.down(g); return g; })(),", "decay: 0,"],
        ]),
    ["noSignal: signal.shown ?", "noSignal: false ?"],
    ["signalCut(signal, now) !== null &&", "false &&"],
    [
      /const playFootfall = (?:strike|\(strike,\s*wetStep\)) => \{/,
      "$& const player = snapshot?.players?.[window.station?.subject]; if (!player?.alive) return; const sfx = window.liveMotion(window.raxSfx,player);",
    ],
    [
      "if (canSpray()) sfx.canRattle(strike.travel);",
      "if (snapshot.items?.some(it => it.kind === 'spraypaint' && it.holder === window.station.subject)) sfx.canRattle(strike.travel);",
    ],
    [
      "onFootfall: sheetOpen && sheetShown && !resting && !prompt.open && !plan.replaying && !film && !document.hidden ? playFootfall : null",
      "onFootfall: connected && !down && !document.hidden ? playFootfall : null",
    ],
  ];
  for (const [from, to] of hooks) {
    if (!(from instanceof RegExp ? from.test(body) : body.includes(from)))
      throw Error("Rax sound hook changed: " + String(from).slice(0, 44));
    body = body.replace(from, to);
  }
  return body;
}

export function patchFootfalls(source) {
  const gate = source.includes("if (i===seat) onFootfall?.(")
    ? "if (i===seat) onFootfall?.("
    : "i===seat && !far && !asleep && p.alive && rig.gait.strike";
  if (!source.includes(gate)) throw Error("Rax footfalls changed");
  return source.replace(
    gate,
    gate.replace("i===seat", "i===globalThis.station?.subject"),
  );
}
