// AesthetiVox holds the vowel at the note. Leave the consonants at
// speaking speed, including the little ch that ends the line.
export async function wristNote(e, rate, step) {
  const { sing, SPOKEN } = await import("../../raxsfx/sing.mjs");
  const word = await sing(e.phones, e.midi, Math.round(e.len * step * 1000));
  if (!word.length || !word.every(Number.isFinite)) throw new Error("bad wrist note " + e.line);
  const speed = SPOKEN / rate, y = new Float32Array(Math.floor((word.length - 1) / speed));
  function at(p) {
    const i = Math.floor(p);
    return i < 0 || i + 1 >= word.length ? 0 : word[i] + (word[i + 1] - word[i]) * (p - i);
  }
  // chamber 04-pop-strategies R3. Wait for the mouth to open before
  // the two little copies join the long ah. Leave the d by itself.
  const a = speed * 2 ** (6 / 1200), b = speed * 2 ** (-7 / 1200);
  for (let i = 0; i < y.length; i++) {
    const t = i / rate;
    const halo = e.line === "ahhh" ? .12 * Math.min(1, Math.max(0, (t - .15) / .28), (y.length - i) / (.15 * rate)) : 0;
    y[i] = (at(i * speed) + halo * (at((i - rate * .028) * a) + at((i - rate * .041) * b))) * Math.min(1, t / .003);
  }
  return y;
}

// The Rax score. Bar numbers here start at one in each section.
// Keep the players and their hands. Change what they play before anyone takes a sample.
export function arrangeRax({ events, movements, HOOK, BAR, BELL_STROKES, can, STEP, STOPS, ramp, canFirst, push, peep, flow, vox, scatter }) {
  const band = events.splice(0);
  const part = (title) => movements.find((m) => m.title === title);
  const opening = part("i · bell"), walk = part("ii · walk"), verse = part("iii · verse");
  const rise = part("iv · rise"), lift = part("v · lift"), split = part("vi · break");
  const turn = part("viii · turn"), hush = part("ix · hush"), last = part("x · gunrun"), home = part("xi · home");
  const at = (m, b, t = 0) => m.start + (b - 1) * BAR + t;
  function write(m, b, v, t, midi, len, vel, form, more) {
    events.push({ mvt: m.title, voice: v, step: at(m, b, t), midi, len, vel, form, ...more });
  }
  function describe(m, device, cross, ...entries) {
    m.device = device;
    m.cross = cross;
    m.entries = [...m.entries.filter((e) => e.form === "stamp"),
      ...entries.map(([bar, voice, form, on]) => ({ bar, voice, form, on }))];
  }
  const box = (m, b, t, key, v, pan = 0) => write(m, b, "bell", t, key, 2, v, "chime", { kind: "chime", pan });
  const sing = (m, b, t, key, len, vel, line) => write(m, b, "hi", t, key, len, vel, "call", { line });
  const bass = (m, b, t, key, len, vel = 1) => write(m, b, "sub", t, key, len, vel, "bass");
  const player = canFirst ? "pluck" : "keys";
  function hands(m, b, t, notes, len, v, line = "shell") {
    if (!canFirst) return notes.forEach((n, i) =>
      write(m, b, "keys", t, n, len, v * (i ? .93 : 1), "keys", { line, late: 1.9 * i }));
    // bach 04-thoroughbass. The bass already has the root. Take the
    // two moving notes. Where the bass rests, strike its note first.
    // rhythm 04-syncopation. The answering stroke just before four
    // gets the top note alone.
    const low = m === rise || m === hush || (m === home && b === 2);
    const pair = notes.slice(t === 8 ? -1 : -2);
    const chord = low ? [notes[0], ...pair] : pair;
    chord.forEach((n, i) => write(m, b, player, t, n + (n < 60 || notes.length > 1 ? 12 : 0),
      Math.min(3.5, len), v * (low && !i ? .63 : 1), "pluck",
      { line, late: 9 * i, pan: (i % 2 ? .24 : -.24) * (b % 2 ? 1 : -1) }));
  }
  const holes = Array.from({ length: BAR }, (_, i) => i).filter((i) => !BELL_STROKES.includes(i));

  // The raised watch had lost its first triplet to the left edge of the file.
  // Let hello finish the thought first. Then fill in the hook, 2, 3, 5, 8 notes.
  // chamber 03-process-and-envelopes §2, bach 05-fugue (episodes on a fragment).
  describe(opening, "Two notes after hello. The box finds the rest of the tune in three tries.",
    "First the two sides of the bell, then all seven strokes.",
    [1, "orn", "rax", "wrist up, hello"], [1, "bell", "chime", "G C · G C E · E A C E C · the head in full"]);
  [2, 3, 5, 8].forEach((n, k) => {
    if (ramp && !k) return;
    HOOK[k === 2 ? 2 : 0].slice(0, n).forEach(([t, key], i) =>
      box(opening, k + 1, t + [8, 3, 0, 0][k], key + 12, 1.42 + .075 * k - .06 * i, i % 2 ? .3 : -.3));
  });

  // rhythm 06-complements-canons. In the call's rests the answer gets just
  // the five steps the bell leaves it. The two players make one even line.
  describe(verse, "The sine calls twice. " + (canFirst ? "The lid" : "The grand") + " answers in the gaps. " +
    (flow ? "The synth sings through eight bars." : "The hook passes from synth to box."),
    "Seven bell strokes against five answers.",
    [1, "hi", "call", "E G A G · D G B G"], [3, player, "answer", "the complement"],
    [7, "S", "answer", "the lead drum takes it"], [8.75, "—", "stop", "one beat"],
    [9, "mid", "hook", "whole"], flow ? [13, "mid", "hook", "up to A, back down to C"] :
      [13, "bell", "hook", "the box takes the second half of each bar"]);
  for (const [b, notes] of [[3, [64, 69, 72, 71, 69]], [4, [65, 69, 72, 69, 67]]])
    holes.forEach((t, i) => hands(verse, b, t, [notes[i]], 1.6, [.8, .72, .88, .66, .76][i], "answer"));

  if (flow) {
    // @jeffrey wanted the synth to keep singing at 0:24. One breath from
    // the pickup to the rise. The G over F used to fall away and the
    // box took every other half bar. Walk it down E D C into the repeat.
    // bach 02-voice-leading, steps in the top line. bach 05-fugue,
    // sequence on the head, the intervals bent to fit each chord.
    const tune = [
      ...HOOK.slice(0, 3),
      [[0, 77], [2, 76], [3, 77], [5, 81], [6, 79], [9, 76], [11, 74]],
      [[0, 72], [2, 76], [3, 79], [5, 81], [6, 79], [8, 76], [9, 74], [11, 72]],
      [[0, 71], [2, 74], [3, 76], [5, 74], [6, 71], [9, 69], [11, 67]],
      [[0, 69], [2, 72], [3, 76], [5, 79], [6, 81], [9, 79], [11, 76]],
      [[0, 77], [2, 76], [3, 74], [5, 72], [6, 69], [8, 72], [9, 74], [11, 72]],
    ];
    tune.forEach((bar, i) => bar.forEach(([t, n], k) => {
      const next = bar[k + 1]?.[0] ?? BAR + (tune[i + 1]?.[0][0] ?? 0);
      write(verse, 9 + i, "mid", t, n, next - t, [.92, .94, .96, .98, 1, .97, 1.04, .95][i] * (t % 3 ? .86 : 1), "hook");
    }));
    // chamber 02-spatial-antiphony R5. Only the tips of the answer
    // stay in the box, alternating sides. The synth never lets go.
    for (const [b, t, n] of [[13, 8, 91], [13, 11, 88], [15, 8, 88], [15, 11, 84]])
      box(verse, b, t, n, .54, b === 13 ? .32 : -.32);
  }

  // @jeffrey's can. In his hand the two loud clicks came 462 ms apart,
  // 22 ms shy of a beat. Keep the whole gesture the first time. Only
  // later do the pieces answer each other in time (rhythm 07-perception-groove).
  const clips = { open: [0, peep ? .927 : .465, 1.18], crack: [.4, .465, .63], lid: [.86, .927, 1.17], fizz: [.155, .24, .38] };
  function tin(m, b, t, line, v, pan) {
    const clip = clips[line], hold = clip[2] - clip[0];
    write(m, b, "drink", t, 60, hold / STEP, v, "can", { line, raw: can, pan, hold, clip });
  }
  STOPS.push({ from: verse.start - 3, to: verse.start });
  walk.entries.push({ bar: 8.75, voice: "drink", form: "can", on: "the can opens into the verse" });
  tin(verse, 1, 0, "open", canFirst ? 1.22 : 1, canFirst ? 0 : .12);
  tin(verse, 9, 0, "lid", .73, -.25);
  tin(lift, 1, 0, "crack", .82, .25);
  tin(lift, 9, 1, "fizz", .52, -.28);
  tin(turn, 1, 0, "lid", .76, .24);
  tin(last, 1, 0, "crack", .84, -.28);
  tin(last, 1, 3, "lid", .71, .28);
  tin(last, 9, 1, "fizz", .47, .23);

  if (canFirst) {
    // rhythm 07-perception-groove. One beat for the tab in v4. In v7
    // keep the hand's own time and wait till the lid for the kick.
    verse.entries.unshift({ bar: peep ? .5 : .75, voice: "drink", form: "can", on: "tab, crack, lid" });
    // chamber 02-spatial-antiphony R5. Leave the watch one reply at the
    // end of the first eight. C E over F, then the hook comes in on G.
    write(verse, 8, "orn", 6, 60, 6, .71, "rax",
      { gun: "sung-hello", pan: 0, hold: 1, keep: true, lock: true });
    verse.entries.push({ bar: 8.5, voice: "orn", form: "rax", on: "hello" });
  }
  if (peep) {
    // @jeffrey, "a littttttle cuter". The watch sings C E. Let the
    // lid and the box say it first, a player to each syllable. D F♯
    // the last time, just before goodbye (chamber 03 §5, bach 06).
    const peepAt = (m, b, t, a, z, v, side) => {
      write(m, b, "pluck", t, a, 1.25, .62 * v, "pluck", { line: "hello", late: 0, pan: -.2 * side });
      box(m, b, t + 1.5, z, .97 * v, .2 * side);
    };
    peepAt(verse, 1, 9, 84, 88, 1, 1);
    peepAt(verse, 2, 9, 86, 83, .9, -1);
    peepAt(home, 3, .5, 86, 90, .74, -1);
    verse.entries.push({ bar: 1.75, voice: "pluck", form: "hello", on: "C E, D B" });
  }

  if (ramp) {
    // @jeffrey wanted the wrist voice first. The two
    // notes of hello are C5 E5 (rax/drone-sfx.mjs). The box answers them
    // up the octave, then finds the G either side of them (bach 05).
    describe(opening, "Hello alone. The box answers C E and grows the hook.",
      "One more bell stroke in each bar.", [1, "orn", "rax", "the voice of the watch"],
      [1.67, "bell", "chime", "C E"], [2, "bell", "bell", "one stroke"]);
    box(opening, 1, 8, 84, 1.26, -.16);
    box(opening, 1, 10, 88, 1.38, .16);
    write(opening, 2, "bell", 0, 48, 10, .62, "bell", { kind: "toll", pan: -.08 });
    // rhythm 03, shelling read backwards. With k strokes the counts of
    // the used distances round the circle are 1 through k−1 at every turn.
    const shell = [0, 7, 2, 9, 4, 11, 5];
    for (let b = 2; b <= 8; b++) {
      const m = b <= 4 ? opening : walk;
      for (const t of shell.slice(0, b - 1)) {
        const low = !t || t === 7;
        write(m, b <= 4 ? b : b - 4, "bell", t, low ? 52 : 57, 2, (.47 + .061 * b) * (low ? 1 : .8),
          "bell", { kind: "agogo", pan: low ? -.4 : .4 });
      }
    }
    // chamber 04-pop-strategies, form. One climb. The giant takes two
    // steps to a bar before he takes four. The shaker fills the holes.
    describe(walk, "Half time to four. C D E F G A B in the bass, then the can opens on C.",
      "The shaker divides each beat in two, then three, then six.",
      [1, "kick", "drums", "one and three"], [3, "hat", "drums", "the offbeats"],
      [4, "kick", "drums", "all four"], [5, "sub", "bass", "up the octave"],
      [7, "hat", "run", "a stroke a triplet"], [8.75, "drink", "can", "the band leaves a beat for the tab"]);
    // bach 04-thoroughbass, rule of the octave. Climb in the bass and
    // come down G F E C B A G in the grand. Give B its six and five
    // (G and F), let the F down to E when the can cracks on C.
    const stair = [
      [24, [52, 60, 67]], [26, [53, 60, 65]], [28, [55, 60, 64]], [29, [53, 57, 60]],
      [31, [50, 55, 59]], [33, [48, 52, 57]], [35, [50, 53, 55]],
    ];
    stair.forEach(([root, chord], i) => {
      const b = 5 + (i >> 1), t = (i % 2) * 6;
      bass(walk, b, t + 1, root, i === 6 ? 6.2 : 3.7, .68 + .05 * i);
      hands(walk, b, t, chord, i === 6 ? 7 : 4, .66 + .04 * i, "stair");
      box(walk, b, t + 2, root + 48, .69 + .056 * i, i % 2 ? .35 : -.35);
    });
    // chamber 03-process-and-envelopes §2. First the lifted foot between
    // kicks. Then fill the other triplet, then its halves. Keep the clock.
    for (let b = 5; b <= 8; b++) {
      const gap = b === 8 ? .5 : 1, end = b === 8 ? 9 : 12;
      for (let t = 0; t < end; t += gap) {
        if (b < 7 && t % 3 === 1) continue;
        const x = ((b - 5) * BAR + t) / 45;
        const v = (.49 + .57 * x) * (t % 3 === 2 ? 1 : t % 3 === 0 ? .78 : .61);
        write(walk, b, "hat", t, 57 + Math.round(15 * x), gap, v, "run",
          { gun: t % 1 ? "pistol-9mm-mag-detach-01" : "pistol-heavy-slide-release-01" });
      }
    }
  }
  if (ramp || canFirst) {
    if (ramp) hands(verse, 1, 0, [48, 52, 55], 4.7, .87, "arrival");
    bass(verse, 1, 0, 36, 4, 1.02);
  }

  // bach 04-thoroughbass. The tune stays put. Try the bass under it two ways
  // before filling the middle. In the first verse the bass falls C G E under
  // the climb E G A. In the next it waits, then walks back up to the answer.
  // bach 02-voice-leading counts 44% oblique, 33% contrary in the outer pair.
  // A zero here is a rest. Eleven is the early change (rhythm 04-syncopation).
  const first = [[36, 31, 28, 35], [31, 26, 31, 33], [33, 28, 36, 29], [29, 36, 33, 36]];
  const second = [[36, 0, 28, 31], [31, 35, 26, 33], [33, 36, 28, 29], [29, 0, 31, 35]];
  const up = [[29, 36, 33, 31], [31, 26, 35, 36], [36, 31, 28, 36], [36, 0, 28, 29],
              [29, 33, 36, 31], [31, 35, 26, 33], [33, 28, 36, 31], [31, 26, 31, 29]];
  const down = [[26, 33, 30, 33], [33, 28, 25, 35], [35, 30, 26, 31], [31, 26, 35, 26]];
  function roll(m, b, row, v = 1) {
    row.forEach((key, i) => {
      if (key) bass(m, b, 2 + 3 * i, key, row[i + 1] === 0 ? 3.6 : 1.65, v * [.97, .78, .88, 1][i]);
    });
  }
  // bass 01-dub-bass R1, R3. One low note at a time. Let the kick have
  // the one. Save the two together for the landings after the builds.
  if (!ramp && !canFirst) {
    bass(walk, 6, 8, 31, 2.4, .76);
    roll(walk, 7, [33, 0, 28, 29], .82);
    roll(walk, 8, [29, 36, 0, 0], .86);
  }
  const openingBass = peep ? [0, 0, 28, 35] : [0, 31, 28, 35];
  for (let b = 1; b <= 16; b++) {
    const i = (b - 1) % 4;
    roll(verse, b, (ramp || canFirst) && b === 1 ? openingBass : b === 16 ? [29, 36, 29, 0] : (b - 1) % 8 < 4 ? first[i] : second[i], b <= 8 ? .9 : 1);
    if (b === 1) bass(lift, b, 0, 29, 4.5);
    roll(lift, b, b === 1 ? [0, 36, 33, 31] : b === 16 ? [31, 26, 31, 0] : up[(b - 1) % 8]);
    if (b === 1) bass(last, b, 0, 26, 4.5, 1.09);
    if (b < 16) roll(last, b, b === 1 ? [0, 33, 30, 33] : b === 15 ? [35, 30, 28, 0] : down[i], 1.05);
  }

  // chamber 01-tonal-forms R4. As the chords go from a bar to half a bar
  // the box goes from eight attacks to four. The bass of the grand falls
  // F E D against C D E. Save the sub for F on the other side of the join.
  describe(rise, "Fmaj7 · Em7 · Dm7 Gm/B♭ · C7sus C7", "The chords double and the box halves.",
    [3, "hi", "call", "E up to F"], [4, player, "cadence", "F to E over C, then E back to F"]);
  const riseChords = [
    [1, 0, [41, 53, 57, 60, 64], 72], [2, 0, [40, 52, 55, 59, 62], 74],
    [3, 0, [38, 53, 57, 60], 76], [3, 6, [34, 55, 58, 62], 77],
    [4, 0, [36, 55, 58, 65], 77], [4, 6, [36, 55, 58, 64], 76],
  ];
  riseChords.forEach(([b, t, chord, top]) => {
    const n = b < 3 ? 11.4 : t && b === 4 ? 3 : 5.7;
    hands(rise, b, t, chord, n, .73 + .035 * b, "cadence");
    sing(rise, b, t, top, n, .85, "rise");
  });
  const climb = [[72, 77, 81, 84, 81, 79, 77, 79], [71, 76, 79, 83, 79, 77, 76, 77],
                 [74, 77, 79, 82], [79, 82, 84, 88]];
  climb.forEach((keys, k) => keys.forEach((n, i) =>
    box(rise, k + 1, (keys.length === 8 ? HOOK[0][i][0] : [0, 3, 6, 8][i]), n, .52 + .035 * i, i % 2 ? .45 : -.45)));

  // bach 03-cadence counts 435 V–I moves in major. The first one is local:
  // C7 means F for a moment. B♭ falls to A, E rises to F. Keep those two
  // notes clear of the grand's low doubles until the long tune has landed.
  describe(lift, "F G C C · F G Am G, twice. The long line first, then the head climbing under it.",
    "The first eight bars leave the running hand out. The answer grows a beat at a time.",
    [1, "hi", "cadence", "F to A"], [8.5, "—", "stop", "two beats"],
    [9, "mid", "hook", "three, five, eight notes"], [16.5, "smg", "run", "first arpeggio"]);
  const shells = [[41, 53, 57, 65], [43, 55, 59, 62], [48, 55, 60, 64], [40, 55, 60, 64],
                  [41, 53, 57, 60], [43, 55, 59, 62], [45, 57, 60, 64], [43, 55, 59, 62]];
  shells.forEach((chord, i) => {
    hands(lift, i + 1, 0, chord, i === 7 ? 4 : 6.3, i ? .72 : .9);
    if (i !== 7) hands(lift, i + 1, 8, chord.slice(1), 1.4, .65);
  });
  sing(lift, 1, 0, 77, 3, .98, "rise");
  sing(lift, 1, 3, 81, 9, .88, "rise");


  // bass 01-dub-bass R4. Two bars of the rhythm section, two of what it
  // left ringing. The box takes twice as long over the tune (bach 06).
  describe(split, "Bass and the broken beat for two bars. Just the box for two.",
    "The Am answer at half speed.", [3, "bell", "augmentation", "E A C E · C B A C"]);
  bass(split, 1, 2, 36, 3.7, .91);
  bass(split, 1, 7, 31, 2);
  bass(split, 1, 10, 28, 1.6, .8);
  bass(split, 2, 2, 26, 2.6, .8);
  bass(split, 2, 6, 31, 3.9, .91);
  if (!push) {
    HOOK[2].forEach(([t, n], i) => box(split, 3, 2 * t, n + 12, 2.35 - .067 * i, .45 - .12 * i));
  } else {
    // @jeffrey on 1:16, "it should be more energetic". Keep all four
    // kicks going. The broken beat gets the first two bars. The top
    // of the tune comes back a little at a time (bach 05-fugue).
    describe(split, "C G Am E7. Two kicks close together, then four straight.",
      "Three notes, five, all eight. The lid fills the rests.",
      [1, "A", "hook", "G C E"], [2, "A", "hook", "B B D B G"],
      [3, "mid", "hook", "E A C E C B A C"], [4, "sub", "cadence", "E B E G♯ to A"]);
    for (const [i, n] of [3, 5].entries()) {
      for (const [t, note, len] of HOOK[i].slice(0, n))
        write(split, i + 1, "A", t, note - 12, len, 1.12, "tumbao");
      hands(split, i + 1, 8, [i ? 71 : 76], 1.5, .85, "answer");
      hands(split, i + 1, 11, [i ? 74 : 72], 1, .72, "answer");
    }
    // rhythm 06-complements-canons. Two players, twelve attacks. Keep
    // the same holes when the eight notes change under E7.
    const full = HOOK[2], answer = [64, 68, 71, 76, 74, 71, 68, 71];
    const attacks = full.map(([t]) => t);
    for (const b of [3, 4]) {
      const lead = b === 3 ? full.map(([, n]) => n) : answer;
      full.forEach(([t, , len], i) => write(split, b, "mid", t, lead[i], len, .96, "hook"));
      const lid = b === 3 ? [72, 76, 69, 64] : [71, 74, 71, 68];
      let j = 0;
      for (let t = 0; t < BAR; t++) if (!attacks.includes(t))
        hands(split, b, t, [lid[j++]], 1.2, .82, "answer");
      for (const t of [0, 3, 6, 9]) write(split, b, "kick", t, 48, 2, t ? .97 : 1.1, "drums");
      for (const t of [3, 9]) write(split, b, "snare", t, 67, 1.5, 1, "drums");
    }
    // bass 01-dub-bass R1, bach 03-cadence. Give E7 a beat to turn
    // round. G♯ takes the last triplet and goes up to A under the E.
    roll(split, 3, [33, 28, 36, 35], 1.02);
    roll(split, 4, [28, 35, 28, 32], 1.03);
    // chamber 03-process-and-envelopes §2. Two shaker strokes a beat,
    // then three and finally six. The last one is the lid on A.
    for (let t = 0; t < 11.5; t += t < 6 ? 1 : .5)
      write(split, 4, "hat", t, 58 + Math.round(t * 1.25), .5, (.55 + t * .045) * (t % 1 ? .66 : 1),
        "run", { gun: t % 1 ? "pistol-9mm-mag-detach-01" : "pistol-heavy-slide-release-01" });
    // bach 02-voice-leading. The lower sine rises to C while E stays
    // put, falls to A against the F, then holds B under G and D.
    for (const [b, t, key, n] of [[1, 0, 69, 6], [1, 6, 72, 5], [2, 0, 69, 9], [3, 0, 71, 11], [4, 0, 72, 7]])
      sing(turn, b, t, key, n, .46, "reply");
  }

  // bach 02-voice-leading. A D G C F, down a fifth or up a fourth
  // (3,211 against 1,218 the other way). The sine takes the small steps.
  describe(turn, "A D G C F in the bass against E F G E A in the sine. Then D G and a held G.",
    "The bass gets the first half of the bar. The lead drum gets the reply.",
    [1, "sub", "bass", "round the fifths"], [5, player, "answer", canFirst ? "the lid turns the call upside down" : "the grand opens out"]);
  // bach 06-contrivance, inversion. E G A G becomes A F E F. Answer
  // from the other side of the bar as the bass turns round the fifths.
  if (canFirst) [69, 65, 64, 65].forEach((n, i) => {
    hands(turn, 5, 6 + [0, 2, 3, 5][i], [n], 1.4, .84, "answer");
    hands(turn, 7, 6 + [0, 2, 3, 5][i], [[71, 67, 65, 67][i]], 1.4, .91, "answer");
  });
  [33, 26, 31, 36, 29, 26, 31, 31].forEach((key, i) => {
    bass(turn, i + 1, 1, key, i % 2 ? 4.3 : 3.4);
    if (!(i % 2)) bass(turn, i + 1, 7, [28, 26, 33, 26][i / 2], 2.6, .82);
  });

  // chamber 03 §3. No pulse or bass here. E minor belongs to C and to D.
  // Hold E and G across the change of function. Let D lean down to C♯,
  // then wait a beat to put the pulse, tune and new tonic back together.
  describe(hush, "Fmaj7 · Em7 · Em7/G · A7sus A7. E minor turns from iii in C to ii in D.",
    "The rail climbs and cuts off a beat early.",
    vox ? [1, "vox", "hook", "stan key · bood ahhh · bizzz natch"] : [2, "orn", "rax", "resupply"],
    [4, "hi", "cadence", "D C♯ … D"]);
  if (vox) {
    // @jeffrey, “stan key bood ahhh bizzz natch”. bach 06-contrivance,
    // augmentation. The six opening notes of the A minor bar take three
    // bars to sing. Keep the d on bood. Give the long high E to ahhh.
    // bach 04-thoroughbass. On G, the C of bizzz leans down to B.
    const words = [
      // step, syllable, phones, length in steps, weight, pan
      [1, "stan", "s t ae ae n", 4.2, 1.29, -.08],
      [4, "key", "k iy iy", 4.15, .81, -.04],
      [9, "bood", "b uw d", 3.08, 1.05, .04],
      [12, "ahhh", "aa", 8.5, .89, 0],
      [23, "bizzz", "b ih z z", 4.96, 1, .075],
      [28, "natch", "n ae ch", 3.8, 1.04, .02],
    ];
    function syllable(m, bar, i, t, length, weight, side) {
      const [step, line, phones, len, vel, pan] = words[i];
      const on = t ?? step;
      write(m, bar, "vox", on, HOOK[2][i][1] + (m === last ? 2 : 0),
        length ?? len, vel * weight, "hook", { line, phones, pan: side ?? pan, keep: true });
    }
    if (!scatter) words.forEach((_, i) => syllable(hush, 1, i, null, null, 1));
    else {
      // @jeffrey, “scattered around”. bach 05-fugue, episodes on a
      // fragment. Two syllables travel at a time. The whole tune only
      // comes out when the drums leave, two notes to each bar.
      // chamber 02-spatial-antiphony R5. The other ear finishes the word.
      const pairs = [
        [verse, 3, 0, 1, 6, 4.9, 4.6, 1.04, -.23],
        [rise, 1, 2, 1, 5, 3.7, 6.4, .93, .21],
        [lift, 6, 4, 1, 7, 5.3, 4.2, 1.14, -.24],
        [split, 1, 2, 1, 5, 3.7, 6.5, 1.12, -.2],
        [split, 2, 4, 1, 7, 5.1, 3.8, 1.1, .2],
        [hush, 1, 0, .5, 6, 5.5, 4.3, .87, -.17],
        [hush, 2, 2, -.75, 3.5, 4.05, 8.8, .85, .15],
        [hush, 3, 4, 1.5, 7.5, 5.1, 4, .86, -.14],
        [last, 2, 4, 1, 7, 5.4, 4, 1.08, .19],
        [last, 7, 0, 1, 6, 4.9, 4.6, 1.08, -.19],
      ];
      for (const [m, b, i, a, z, l, r, v, pan] of pairs) {
        syllable(m, b, i, a, l, v, pan);
        syllable(m, b, i + 1, z, r, v, -pan);
        if (m !== hush && m !== last) m.entries.push({ bar: b, voice: "vox", form: "hook", on: words[i][1] + " " + words[i + 1][1] });
      }
    }
  }
  for (const [b, t, keys, n, top] of [
    [1, 0, [41, 53, 57, 60, 64], 10, 76], [2, 0, [40, 52, 55, 59, 62], 10, 71],
    [3, 0, [43, 52, 55, 59, 62], 11, 74], [4, 0, [45, 52, 55, 62], 4.8, 74],
    [4, 5, [45, 52, 55, 61], 3.6, 73],
  ]) {
    hands(hush, b, t, keys, n, .72 + .04 * b, "cadence");
    if (!vox || b === 4) sing(hush, b, t, top, n, .84, "pivot");
  }
  [0, 3, 6, 7.5].forEach((t, i) =>
    write(hush, 4, "orn", t, [60, 64, 67, 72][i], 1.4, .54 + .11 * i, "rax",
      { gun: "rax-rail", pan: i % 2 ? .42 : -.42, hold: [.55, .48, .32, .21][i], keep: true }));

  // The last drop. The seventh G falls to F♯ in the same hand that played
  // B♭ to A the first time. Let the arpeggio chase the tune, then catch it.
  // bach 05-fugue and 06-contrivance, the same head at a shrinking delay.
  describe(last, "D A Bm G. The head lands on D, the call comes back and both tunes meet.",
    scatter ? "The arpeggio follows a beat late, answers on the triplets, then meets the hook." :
      "The arpeggio follows a beat late, then half a beat late, then on the note.",
    [1, player, "cadence", "C♯ to D, G to F♯"], [8.5, "orn", "rax", "gun run"],
    [9, "smg", "canon", "a beat behind the hook"], [13, "smg", "hook", "together"],
    [16, "mid", "cadence", "the seven strokes on A7"]);
  hands(last, 1, 0, [38, 50, 54, 62], 6, .94, "cadence");
  sing(last, 1, 0, 74, 3, 1.12, "pivot");
  for (const [t, key, len] of HOOK[0].slice(2)) sing(last, 1, t, key + 2, len, .98, "pivot");
  for (let b = 9; b <= 15; b++) {
    if (scatter && (b === 11 || b === 12)) continue;
    const wait = b < 11 ? 3 : b < 13 ? 1.5 : 0;
    const until = [12, 14].includes(b) ? 6 : BAR;
    for (const [t, key, len] of HOOK[(b - 1) % 4]) {
      if (t + wait >= until) continue;
      write(last, b, "smg", t + wait, key + 2 - 12, len, wait ? .54 : .7, "smg",
        { gun: "rax-smg-pipe", hold: .19, pan: wait ? -.33 : .16 });
    }
  }
  if (scatter) {
    // @jeffrey at 2:02. The kick took the bell's seven strokes while
    // the pipes answered halfway between them. Then 26 shaker hits
    // over a twelve-note roll. rhythm 06-complements-canons, one
    // triplet shared by three players. First the foot, then the pipe,
    // then the shaker. Leave two answers out the first time round.
    // chamber 02-spatial-antiphony R5. B minor on the left, G on the right.
    last.entries.push({ bar: 2, voice: "vox", form: "hook", on: "bizzz natch" },
      { bar: 7, voice: "vox", form: "hook", on: "stan key" },
      { bar: 11, voice: "kick", form: "answer", on: "four beats, two answers, then four" });
    for (const b of [11, 12]) {
      for (const [k, t] of [0, 3, 6, 9].entries()) {
        write(last, b, "kick", t, 48, 2, t ? .98 : 1.08, "drums");
        if (k % 2) write(last, b, "snare", t, 67, 1.5, .94, "drums");
        if (b === 11 && k % 2) continue;
        const key = (b === 11 ? [54, 0, 62, 0] : [55, 59, 62, 67])[k];
        write(last, b, "smg", t + 1, key, 1, .53 + k * .032, "smg",
          { gun: "rax-smg-pipe", hold: .14, pan: b === 11 ? -.4 : .4, lock: true });
      }
    }
  }

  // chamber 03 §5. Pass the line across the players. Stacking the full kit
  // seven times hid the C♯ that ought to bring us home.
  bass(last, 16, 0, 33, 4.1);
  bass(last, 16, 5, 28, 2.6, .86);
  bass(last, 16, 9, 33, 2.5);
  hands(last, 16, 0, [45, 52, 55, 61], 9, .84, "cadence");
  BELL_STROKES.forEach((t, i) => {
    const n = [57, 61, 64, 67, 69, 71, 73][i];
    write(last, 16, "mid", t, n, i === 6 ? 1 : 1.4, .85 + .035 * i, "cadence");
    write(last, 16, i % 2 ? "S" : "A", t, n, 1, .8 + .04 * i, "close");
    if ([0, 5, 9].includes(t)) write(last, 16, "kick", t, 48, 1.5, 1, "drums");
  });

  // chamber 01-tonal-forms R12. The opening phrase, eight notes in two
  // bars this time. The last D has no ninth or passing neighbour left in it.
  // bach 03-cadence, all 184 major endings on the tonic triad.
  describe(home, "D · A7 · D. The box gets the head back. Goodbye and the watch shuts.",
    "Eight notes in two bars.", [1, "bell", "augmentation", "A D F♯ A F♯ E D C♯"],
    [3, player, "cadence", "D F♯ A"], [3.25, "orn", "rax", "goodbye"]);
  if (peep) home.entries.push({ bar: 3.04, voice: "pluck", form: "hello", on: "D F♯" });
  write(home, 1, "kick", 0, 48, 2, 1, "drums");
  write(home, 1, "mid", 0, 74, 3.5, 1, "cadence");
  bass(home, 1, 0, 26, 7.2);
  hands(home, 1, 0, [38, 50, 54, 62], 7, .88, "cadence");
  hands(home, 2, 0, [45, 52, 55, 61], 10, .69, "cadence");
  HOOK[0].forEach(([t, n], i) => box(home, 1, 2 * t, i === 7 ? 85 : n + 14, .87 - .026 * i, i % 2 ? .24 : -.24));
  hands(home, 3, 0, canFirst ? [54, 57] : [38, 50, 54, 57, 62], 18, .81, "cadence");
  bass(home, 3, 0, 26, 10, .72);
  box(home, 3, 0, 86, .82);
  write(home, 3, "bell", 0, 50, 20, .77, "bell", { kind: "toll", pan: -.1 });
  // chamber 04-pop-strategies §11. One event after the voice lets go.
  write(home, 3, "orn", 14, 60, 3, .88, "rax", { gun: "rax-wrist-down", hold: 1, pan: -.17, keep: true });


  // The players we keep from the first take. A long piano doubling the sub
  // makes the new bass sound like two tunes. Keep the flicker for phrase ends.
  const sections = new Map(movements.map((m) => [m.title, m]));
  const pitched = new Set(["keys", "mid", "hi", "pad", "bell", "pop", "S", "A", "smg"]);
  const slaps = new Set(band.filter((e) => e.voice === "snare").map((e) => e.step));
  for (const e of band) {
    const m = sections.get(e.mvt), st = e.step - m.start;
    const b = 1 + Math.floor(st / BAR), t = st % BAR, v = e.voice;
    const drone = v === "pad" && e.line.startsWith("drone");
    if (canFirst && v === "keys") continue;
    if (v === "stamp") { events.push(e); continue; }
    if (v === "drink" && /^(can-open|can-crack|cork-pop)/.test(e.line)) continue;
    if (v === "sub" || (v === "keys" && e.line === "lh" && e.midi < 40)) continue;
    // rhythm 06. On two and four the little sine answers the slap in
    // its first empty triplet. Leave the top of the drum to the drum.
    if (slaps.has(e.step) && v === "pop") continue;
    if (slaps.has(e.step) && v === "bite" && t < 11) e.step++;
    if (ramp && m === opening) {
      if (e.gun === "sung-hello") {
        e.step = .22; e.pan = 0; e.vel = .46; e.lock = true;
      } else if (e.kind !== "toll" || b !== 3) continue;
    } else if (ramp && m === walk) {
      if (e.kind === "agogo" && (b <= 4 || b === 8 && t >= 9)) continue;
      if (v === "kick") {
        if ((b <= 2 && t % 6) || (b === 3 && t === 3)) continue;
        e.vel *= [.71, .75, .76, .8, .82, .86, .89, .91][b - 1];
      }
      if (v === "hat" && (b === 1 || b >= 5 || t % 3 !== 2)) continue;
      if (b >= 5 && (["keys", "pad", "A", "pop"].includes(v) || e.kind === "chime" || e.kind === "toll")) continue;
      if (b === 8 && v !== "kick" && v !== "bell" && v !== "snare") continue;
    } else if (m === opening) {
      if (e.gun === "rax-wrist-up") { e.step = .04; e.vel = .88; }
      else if (e.gun === "sung-hello") e.vel = .91;
      else if (e.kind === "agogo") {
        if ((b <= 2 && ![5, 11].includes(t)) || (b === 3 && ![0, 4, 7, 11].includes(t))) continue;
        e.vel *= .7;
      } else if (!(e.kind === "toll" && b === 3)) continue;
    } else if (m === walk) {
      if (e.kind === "chime" && b < 5) continue;
    } else if (m === verse) {
      if (flow && v === "mid") continue;
      // chamber 04-pop-strategies, form. Two kicks, three, four.
      // Give the end of each call to the two little notes.
      if (peep && b <= 2) {
        if (v === "hi") {
          if (t === 6) e.len = 2.2;
          e.vel *= b === 1 ? .83 : .91;
        } else if (v === "kick") {
          if (t === 3 || b === 1 && t === 9) continue;
          e.vel *= b === 1 ? .74 : .89;
        } else {
          const offbeat = v === "hat" && t % 3 === 2;
          if (b === 1 || !((e.kind === "agogo" || offbeat) && t < 9 || v === "snare" && t === 3)) continue;
        }
      }
      if (canFirst && b === 1 && t < 4 && !["kick", "hi"].includes(v)) continue;
      if (canFirst && b === 8 && t >= 6 && v !== "kick") continue;
      if (b <= 4 && (v === "keys" || v === "A" || e.kind === "chime")) continue;
      if (v === "keys" && (e.line === "flicker" && b !== 16 || b > 12 && e.line === "rh")) continue;
      if (b > 12 && e.kind === "chime") continue;
      // chamber 03 §5. One tune, passed on the third beat.
      if (b > 12 && v === "mid" && t >= 6) {
        box(verse, b, t, e.midi + 12, .77, b % 2 ? .33 : -.33);
        continue;
      }
    } else if (m === rise || m === hush) {
      if (vox && e.gun === "sung-resupply") continue;
      if (scatter && m === hush && e.gun === "rax-wrist-up") { e.step += 2.65; e.vel *= .65; }
      if (e.form !== "rax" || e.gun === "rax-rail") continue;
      if (e.gun === "rax-jump") { e.step -= 1; e.hold = .2; }
    } else if (m === lift) {
      if (b <= 8 && (v === "keys" || e.kind === "chime" || v === "pop" || v === "A" && b <= 4)) continue;
      if (b === 1 && (v === "hi" || v === "pad")) continue;
      if (v === "mid" && ((b === 9 && t > 3) || (b === 10 && t > 6))) continue;
      if (v === "hi" && e.midi > 88) continue;
      if (v === "keys" && e.line === "flicker" && b !== 16) continue;
      if (v === "hat" && b <= 4 && t % 3 !== 2) continue;
    } else if (m === split) {
      if (b > 2 ? !(push && b === 3 && v === "hat") : !["kick", "snare", "hat"].includes(v)) continue;
    } else if (m === turn) {
      if ((v === "hi" && e.midi > 83) || (v === "keys" && b <= 4 && e.line !== "keys")) continue;
      if (v === "S" && t < 6) continue;
    } else if (m === last) {
      if (scatter && (b === 11 || b === 12)) {
        if (v === "hat" && e.form === "drums" && t % 3 === 2) { e.vel *= .77; e.lock = true; }
        else if (e.kind !== "toll" && !["mid", "hi", "pad"].includes(v)) continue;
      }
      // chamber 03-process-and-envelopes §1. As the arpeggio catches
      // the hook, take out the sustained fifth, then the ninth.
      if (canFirst && v === "pad" && (drone || e.line === "pad2" || b > 8 && e.line === "pad3")) continue;
      if (b === 16 && !(e.kind === "agogo" || e.gun === "rax-jump")) continue;
      if (b === 1 && (v === "hi" || v === "keys" && t < 6 || v === "S" || e.kind === "chime")) continue;
      if ((e.line === "flicker" && ![12, 15].includes(b)) || (b > 8 && v === "S" && e.form === "run")) continue;
      if (v === "smg" && !e.lock) continue;
      // chamber 04-pop-strategies §10. Transpose the band. The kick and
      // the watch keep their tuning and the spoken lines keep their voices.
      if (pitched.has(v)) e.midi += 2;
    } else if (m === home && e.gun !== "sung-goodbye") continue;
    if (drone) e.vel *= .68;
    if (v === "keys" && (m === last || m === lift || m === turn))
      e.vel *= e.line === "flicker" ? .78 : .91;
    events.push(e);
  }
}

