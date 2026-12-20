// Only installed in the broadcast document. The listener and each HRTF
// stay where Rax put them. Use the same optical axis and depth as the film.
export function installPickup() {
  const taps = new WeakMap();
  const unit = (x) => Math.max(0, Math.min(1, x));
  const state = (globalThis.liveAudioZoom = {
    samples: 0,
    strongest: 1,
    centered: 0,
  });
  function pickup(L, at) {
    const lens = globalThis.raxLens;
    const focus = lens?.focus,
      mm = lens?.focalLength;
    if (
      !at ||
      globalThis.livePOV ||
      globalThis.liveStandby ||
      !(focus > 0 && mm > 0) ||
      !Number.isFinite(focus + mm)
    )
      return { gain: 1, radio: 0 };
    const x = at.x - L.positionX.value,
      y = at.y - L.positionY.value,
      z = at.z - L.positionZ.value;
    const d = Math.hypot(x, y, z);
    const depth =
      x * L.forwardX.value + y * L.forwardY.value + z * L.forwardZ.value;
    if (!Number.isFinite(depth + d) || d < 0.5) return { gain: 1, radio: 0 };
    // The portrait gate is 24 mm wide. Leave some room for a shoulder
    // in the foreground and for feet below the point the lens tracks.
    const zoom = unit((mm - 20) / 40);
    const strength = (0.3 + 0.7 * zoom) * unit((focus - 0.6) / 1.8);
    const radius = 0.85 + (focus * 16) / mm;
    const along = (depth - focus) / (1.2 + focus * (0.5 - 0.25 * zoom));
    const across2 = Math.max(0, d * d - depth * depth) / (radius * radius);
    const beam = depth <= 0 ? 0 : Math.exp(-across2 - along * along);
    const lock = strength * beam;
    // Restore part of the panner's distance loss, bounded even for
    // horizon shots. Only a distant lock acquires receiver coloration.
    return {
      gain:
        1 -
        0.45 * strength * (1 - beam) +
        lock * Math.min(5, Math.max(0, d - 1.7) * 0.72),
      radio: Math.sqrt(lock) * unit((d - 1.8) / 4),
    };
  }
  globalThis.liveAim = (pan, at) => {
    const tap = taps.get(pan);
    if (!tap) return;
    const a = pan.context,
      t = a.currentTime;
    const { gain, radio } = pickup(a.listener, at);
    if (
      tap.last &&
      Math.abs(tap.last.gain - gain) < 0.008 &&
      Math.abs(tap.last.radio - radio) < 0.004
    )
      return;
    const set = (p, value) => {
      if (tap.last) p.setTargetAtTime(value, t, 0.085);
      else p.value = value;
    };
    set(tap.level.gain, gain);
    set(tap.high.frequency, 14 + radio * 296);
    set(tap.low.frequency, 20500 * (3900 / 20500) ** radio);
    set(tap.low.Q, 3.5 * radio);
    tap.last = { gain, radio };
    state.samples++;
    state.strongest = Math.max(state.strongest, gain);
  };
  // One graph per positioned source. No timer or reference to ended nodes.
  globalThis.livePickup = (pan, out, at) => {
    const a = pan.context;
    const high = a.createBiquadFilter(),
      low = a.createBiquadFilter(),
      level = a.createGain();
    high.type = "highpass";
    low.type = "lowpass";
    high.Q.value = -3;
    high.connect(low).connect(level).connect(out);
    taps.set(pan, { high, low, level });
    globalThis.liveAim(pan, at);
    return high;
  };
  // Keep even a stereo TTS asset dead centre without changing cached samples.
  globalThis.liveCenter = (audio, buffer) => {
    state.centered++;
    if (buffer.numberOfChannels === 1) return buffer;
    const mono = audio.createBuffer(1, buffer.length, buffer.sampleRate);
    const dst = mono.getChannelData(0);
    for (let c = 0; c < buffer.numberOfChannels; c++) {
      const src = buffer.getChannelData(c);
      for (let i = 0; i < dst.length; i++)
        dst[i] += src[i] / buffer.numberOfChannels;
    }
    return mono;
  };
}

export function patchPickup(source) {
  // Rax selects the bus for scheduled speech. Keep that selection, even
  // when a release switches between the direct and scheduled paths.
  const speech = /\bgain\.connect\(pan\)\.connect\((this\.output|out)\);/g;
  if (source.match(speech)?.length !== 1)
    throw Error("Rax pickup hook changed: spatial speech");
  source = source.replace(
    speech,
    "gain.connect(pan).connect(globalThis.livePickup(pan, $1, at));",
  );
  const hooks = [
    ["p.connect(output);", "p.connect(globalThis.livePickup(p, output, at));"],
    [
      "pan.connect(destination || sightBus(a, 'radio:' + speaker, this.pulseMusic));",
      "pan.connect(globalThis.livePickup(pan, destination || sightBus(a, 'radio:' + speaker, this.pulseMusic), at));",
    ],
    // (The spatial build of 2026-12-20 moved each source with position().)
    [
      ["existing.pan.setPosition(at.x, at.y, at.z);", "position(existing.pan, at);"],
      "$& globalThis.liveAim(existing.pan, at);",
    ],
    [
      ["else pan.setPosition?.(p.x, p.y, p.z);", "position(pan, p);"],
      "$& globalThis.liveAim(pan, p);",
    ],
    [
      "osc.connect(gain).connect(pan).connect(this.out);",
      "osc.connect(gain).connect(pan).connect(globalThis.livePickup(pan, this.out, s));",
    ],
    ["if (v.pan.positionX) {", "globalThis.liveAim(v.pan, s); $&"],
  ];
  for (const [forms, to] of hooks) {
    // Each known form of a line counts, and the one used appears exactly once.
    const from = [forms].flat().find((form) => source.split(form).length === 2);
    if (!from) throw Error("Rax pickup hook changed: " + [forms].flat()[0]);
    source = source.replace(from, to);
  }
  return source;
}

// Use the screen speech bus, which bypasses both HRTF and underwater
// muffling but keeps the limiter. Other players still speak from their mouths.
export function patchHostVoice(source) {
  // (The singing build of 2026-12-20 renamed quiet to jeffrey and added a
  // stress option. Both forms are accepted, and the option is kept.)
  const voice = /my\.voice = sfx\.speech\(buffer, (voxMouth\((?:line|my\.seat)\)), \{ volume: (quiet|jeffrey) \? \.56 : 1((?:, [a-z]+: [^}]+?)?) \}\);/g;
  if (source.match(voice)?.length !== 1)
    throw Error("Rax host voice hook changed");
  return source.replace(
    voice,
    `my.voice = $2
    ? sfx.speech(globalThis.liveCenter(sfx.audio, buffer), null, { spatial: false, volume: .56$3 })
    : sfx.speech(buffer, $1, { volume: 1$3 });`,
  );
}

// These loops have their own panners instead of using positionedOutput.
export function patchMovingPickup(source, kind) {
  const hooks =
    kind === "skate"
      ? [
          [
            ".connect(pan).connect(out);",
            ".connect(pan).connect(globalThis.livePickup(pan, out));",
          ],
          [
            ".connect(deck.pan).connect(out);",
            ".connect(deck.pan).connect(globalThis.livePickup(deck.pan, out));",
          ],
          ["set(w.pan.positionZ, s.z, t);", "$& globalThis.liveAim(w.pan, s);"],
          [
            "set(b.deck.pan.positionZ, mid.z, t);",
            "$& globalThis.liveAim(b.deck.pan, mid);",
          ],
        ]
      : [
          [
            "pan.connect(sightBus(a, key, sfx.environmentOutput()));",
            "pan.connect(globalThis.livePickup(pan, sightBus(a, key, sfx.environmentOutput())));",
          ],
          [
            "src.connect(gain).connect(pan).connect(sfx.output);",
            "src.connect(gain).connect(pan).connect(globalThis.livePickup(pan, sfx.output, at));",
          ],
          [
            "else v.pan.setPosition?.(d.x, d.y, d.z);",
            "$& globalThis.liveAim(v.pan, d);",
          ],
        ];
  // A changed optional effect should still play through its ordinary bus.
  if (hooks.some(([from]) => source.split(from).length !== 2)) return source;
  for (const [from, to] of hooks) source = source.replace(from, to);
  return source;
}
