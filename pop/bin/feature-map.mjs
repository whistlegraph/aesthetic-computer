#!/usr/bin/env node
// Build the offline listening map. README.md owns the directory and AC indexes.
// Rendered audio stays in out/. Only allowlisted, project-synthesized clips enter the page.
import assert from "node:assert/strict";
import { existsSync, mkdirSync, readFileSync, readdirSync, writeFileSync } from "node:fs";
import { resolve, relative, extname } from "node:path";
import { fileURLToPath } from "node:url";
import { createHash } from "node:crypto";
import { once } from "node:events";
import { Worker } from "node:worker_threads";
import { MENU, loadInstrument, loadFx } from "../lib/menu.mjs";
import { encodeSampleToBitmap, decodeBitmapToSample } from "../../system/public/aesthetic.computer/lib/pixel-sample.mjs";
import { renderLine } from "../../rax/drone-sfx.mjs";
import { clockScore } from "../radio/clock.mjs";
import Synth from "../../system/public/aesthetic.computer/lib/sound/synth.mjs";
import { UiHrtf } from "../../system/public/aesthetic.computer/lib/sound/ui-hrtf.mjs";
import { perform, readWhistlegraph } from "../../aesel/media/whistlegraph/format.mjs";
import { SCORE } from "../../system/public/aesthetic.computer/disks/marimbagraph.mjs";

const pop = fileURLToPath(new URL("../", import.meta.url));
const out = resolve(pop, "out/ac-sound");
const load = name => readFileSync(resolve(pop, name), "utf8");
const json = name => JSON.parse(load(name));
const evidence = json("../papers/arxiv-ac-sound/measurements.json");
const opening = json("../papers/arxiv-ac-sound/opening.json");
const digest = bytes => createHash("sha256").update(bytes).digest("hex");
// Studio homes from RELEASES.md and the renderers. Titles often change
// between the development directory, the song and the public slug.
const studio = {
  "butterfly-cosplayer-pop": "imab", "wada-jetter-qd-ur": "wattajetta",
  gundrumbasic: "gundrum", "sailor-song": "sailor-song", wannadash: "cult",
  "amazing-grace": "big-pictures", "femrag-plusplus": "maytrax",
  "wattajetta-stone-club": "wattajetta", americomputadora: "americomputadora",
  fluttabap360: "marimba", momabobasheep: "momboba", amaythingra: "big-pictures",
  hellsine: "hellsine", marimbaba: "marimba", helpabeach: "chillwave",
  trancepenta: "dance", trancenwaltz: "dance",
};
// These sources were local work in progress at the date of the survey.
const local = ["raxsfx/", "blaabaand/", "stem-to-score-mapper/", "gundrum/c/",
  "gundrum/bin/gunrunmicro-rax.mjs", "gundrum/bin/gunrunmicro-js.mjs", "lib/c/spatial.c"];
const esc = value => String(value).replaceAll("&", "&amp;").replaceAll("<", "&lt;").replaceAll(">", "&gt;").replaceAll('"', "&quot;");
const link = name => {
  if (name.startsWith("https://")) return name;
  const file = resolve(pop, name);
  assert(!relative(resolve(pop, ".."), file).startsWith(".."), name);
  if (!existsSync(file) && local.some(prefix => name.startsWith(prefix)) && !process.argv.includes("--strict")) return null;
  assert(existsSync(file), "Missing source " + name);
  return relative(out, file) + (name.endsWith("/") ? "/" : "");
};
function inline(markdown) {
  return esc(markdown).replace(/`([^`]+)`/g, "<code>$1</code>")
    .replace(/\[([^\]]+)\]\(([^)]+)\)/g, (_, text, path) => {
      const href = link(path);
      return href ? ' <a href="' + esc(href) + '">' + text + '</a>' : ' ' + text + ' (local source unavailable)';
    }).trim();
}
function index() {
  let group;
  const groups = {}, ac = [];
  for (const line of load("README.md").split("\n")) {
    if (line.startsWith("## ")) group = line === "## Across AC" ? "AC" : null;
    if (line.startsWith("### ")) group = line.slice(4);
    if (!group || !line.startsWith("| [")) continue;
    const fields = line.slice(1,-1).split("|").map(x => x.trim());
    assert.equal(fields.length, 3, line);
    if (group === "AC") ac.push(fields.map(inline));
    else {
      const [, id, path] = fields[0].match(/^\[([^\]]+)\]\(([^)]+)\)$/);
      assert.equal(path, id + "/");
      (groups[group] ??= []).push({ id, cells: fields.map(inline) });
    }
  }
  const ids = Object.values(groups).flat().map(row => row.id);
  const folders = readdirSync(pop, { withFileTypes: true }).filter(d => d.isDirectory() && !d.name.startsWith(".")).map(d => d.name);
  assert.deepEqual(ids.filter(id => link(id + "/")).sort(), folders.sort(), "Update the README directory index");
  for (const folder of Object.values(studio)) assert(ids.includes(folder), folder);
  assert(ac.length);
  return { groups, ac, size: ids.length };
}

const traces = [
  { id: "wrist", color: "#a13470", nodes: ["Rax wrist", "AesthetiVox", "raxsfx", "gunrunmicro"],
    title: "A watch sings on beat two",
    detail: "Play “hel” and “lo” as far apart as you like. Joined, they start 280 ms apart. Compare four bars at 124 BPM. The new music box enters after “hello” and grows from two notes to eight. A marimba plays both bell parts here.",
    clips: ["Spoken", "Sung", "Let go", "Hel", "Lo", "Hold on", "Goodbye", "First score", "Rewrite"], refs: [["Drone", "../rax/drone-sfx.mjs"], ["Baker", "raxsfx/bin/bake.mjs"], ["Score", "gundrum/bin/gunrunmicro.mjs"], ["Rewrite", "gundrum/bin/gunrunmicro-rax.mjs"], ["C renderer", "gundrum/c/render.mjs"]] },
  { id: "pixels", color: "#165e76", nodes: ["Mic or image", "stample", "RGB pixels", "notepat"],
    title: "Three samples fit in a pixel",
    detail: "The picture holds “hello.” Compare the original with the eight-bit return. Add a stripe one pixel wide to change three samples every 16 ms. Each version stops at the original length, before 386 unused channels.",
    clips: ["Sung", "RGB return", "Stripe"], refs: [["Encoder", "../system/public/aesthetic.computer/lib/pixel-sample.mjs"], ["Play stample", "https://aesthetic.computer/stample"], ["Play notepat", "https://aesthetic.computer/notepat"]] },
  { id: "play", color: "#165e76", nodes: ["Keys or code", "Piece API", "Speaker", "Tape + replay"],
    title: "A tap can move between your ears",
    detail: "A piece asks for a sound. The speaker plays it, and Tape can keep the result with the frames. Try these six taps on headphones. The second version uses the browser’s KEMAR filters to move from left to right. The studio uses the same measurements for the six laptops.",
    clips: ["Dry taps", "Left to right"],
    refs: [["Ear filters", "../system/public/aesthetic.computer/lib/sound/ui-hrtf.mjs"], ["KidLisp", "../system/public/aesthetic.computer/lib/kidlisp.mjs"], ["Speaker", "../system/public/aesthetic.computer/lib/speaker.mjs"], ["Sound on film", "../system/public/aesthetic.computer/lib/sound-on-film.mjs"]] },
  { id: "drawing", color: "#a13470", nodes: ["Whistlegraph", "Pen turns", "Syllable plan", "Sung line"],
    title: "The pen gives a vowel a bend",
    detail: "The pen spends 1.8 seconds on one “ah.” A straight mark holds A. Three turns of 30° or more bend the same vowel through A, C, A, C. The Whistlegraph reader sets the notes here and AC’s vowel synth plays them.",
    clips: ["Straight", "Three turns"],
    refs: [["Gestures", "../aesel/media/whistlegraph/format.mjs"], ["Vowel", "../system/public/aesthetic.computer/lib/sound/formant.mjs"], ["Plan", "bin/whistlegraph-plan.mjs"], ["Studio singer", "bin/whistlegraph-sing.py"]] },
  { id: "take", color: "#14634e", nodes: ["Menu Band", "MIDI + stems", "Beat grid", "Arrangement"],
    title: "Move the room with the band",
    detail: "The chord player’s MIDI sets the beat grid. Listen to a model of eight uneven strikes and a quieter copy made 12 ms later. Move only the band to 120 BPM and you’ll hear the old beat in the room. Move both to put them back together.",
    clips: ["Loose", "Move band", "Move both"],
    refs: [["Menu Band", "../slab/menuband/"], ["Quantize", "menuband/bin/take-quantize.py"], ["Arrange", "menuband/bin/take-arrange.py"]] },
  { id: "lead", color: "#14634e", nodes: ["Marimbaba", "50 cells", "Strudel", "56 or 84 BPM"],
    title: "Keep the notes, change the pace",
    detail: "The two Strudel patterns and the drawing share all 72 beats. Play the first four bars on one marimba. Seven notes draw seven strokes. The drawing usually runs at 56 BPM. Here you can speed it up with the music.",
    clips: ["56 BPM", "84 BPM"], refs: [["Lead", "marimba/marimbaba.np"], ["Drawing", "https://aesthetic.computer/marimbagraph"], ["Translator", "../ac-strudel/build-tracks.mjs"], ["Play Orbit", "https://pat.aesthetic.computer/marimbaba-orbit"]] },
  { id: "room", color: "#674b99", nodes: ["11 chapters", "Seat positions", "Room model", "Headphones"],
    title: "A seat in an imagined room",
    detail: "Five laptops surround a listener. A sixth is held in the middle. The headphone edit changes four transitions. These clicks isolate the last 2.7 seconds before chapter V. The lower tone marks its downbeat.",
    clips: ["Original taps", "Edited taps"],
    refs: [["Six seats", "../fedac/native/pieces/spatial-rehearsal.mjs"], ["Edit list", "notespatial/bin/release-score.mjs"], ["Print", "notespatial/bin/release.sh"]] },
  { id: "release", color: "#824b18", nodes: ["Studio mix", "Master + audit", "Catalogue", "music · juke"],
    title: "Why check a mix in mono?",
    detail: "Listen on headphones. In this test mix the mallets are in the center. The voice has opposite polarity in the two ears. The studio check averages left and right. “Hello” disappears. Only approved tracks go into the public catalogue.",
    clips: ["Stereo mix", "Mono sum"],
    refs: [["Audit", "bin/master-audit.mjs"], ["Master", "bin/spatial-master.mjs"], ["Ledger", "RELEASES.md"], ["Site builder", "bin/publish-release-records.mjs"], ["Listen", "https://aesthetic.computer/music"]] },
  { id: "radio", color: "#824b18", nodes: ["Clock", "24 s excerpt", "Rax Radio", "Rax world"],
    title: "The music returns to Rax",
    detail: "Radio and the Apple Watch reader agree on the three notes in 4c4e4g. Ask for harp and only the radio accepts it. Hear one cycle of each on AC’s synth. The station repeats the pattern to fill a 24-second slot.",
    clips: ["Sine", "Harp"],
    refs: [["Scheduler", "teknull/bin/clock-offline-scheduler.mjs"], ["Excerpt", "radio/clock.mjs"], ["Station", "radio/README.md"], ["Listen", "https://aesthetic.computer/rax-radio"]] },
];
function graphic() {
  const lines = traces.map(({id, color, nodes}, n) => {
    const cells = nodes.map((name,i) => {
      const x = 80 + 260 * i;
      return `<text x="${x+105}" y="37" text-anchor="middle">${esc(name)}</text>` +
        (i === 3 ? "" : `<path d="M${x+215} 30h38m-8 -7l8 7 -8 7" stroke="${color}" stroke-width="2.5" fill="none"/>`);
    }).join("");
    return `<g transform="translate(0 ${n*65+2})" data-route="${id}">
    <rect x="2" y="1" width="1076" height="58" rx="6" fill="${n%2 ? "#f5f1ed" : "#fffcf6"}"/>
    <path fill="${color}" d="M7 1h50v58H7q-5 0-5-5V6q0-5 5-5"/>
    <text x="29" y="37" text-anchor="middle" fill="white" font-size="20" font-family="monospace">0${n+1}</text>
    ${cells}</g>`;
  }).join("\n");
  return `<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 1080 ${traces.length*65}" font-family="Arial, sans-serif" font-size="22" font-weight="600" fill="#342c3e">
  <title>AC Sound</title><desc>Nine paths connecting performance, composition, recording and listening. Each row reads from left to right.</desc>
  ${lines}
</svg>`;
}

// One edge per handoff, with its payload. The mobile view uses the same edges
// as a list. The bent edges leave the through lanes clear at the three forks.
function connections() {
  const rows = [
    [["Mic or image","pixels"],["stample","pixels"],["notepat","play"],["Web Audio","play"],["Tape","play"]],
    [["Whistlegraph","drawing"],["Syllable plan","drawing"],["Keys + MIDI","play"],["KidLisp","play"],["Replay","play"]],
    [["Rax wrist","wrist"],["AesthetiVox","wrist"],["Menu Band","take"],["Six laptops","room"],["Native score","room"]],
    [["Rax world","radio"],["raxsfx","wrist"],["/pop","take"],["Room model","room"],["Seat edit","room"]],
    [["Rax Radio","radio"],["Catalogue","release"],["Master","release"],["Marimbaba","lead"],["Strudel","lead"]],
    [["Apple Watch","radio"],["Clock","radio"],["music · juke","release"],["marimbagraph","lead"],["Still + film","lead"]],
  ];
  const nodes = rows.flatMap((cells, i) => cells.map(([label, id], j) => ({
    label, id, x: 130 + 330*j, y: 55 + 155*i,
    color: label === "/pop" ? "#33283e" : traces.find(t => t.id === id).color,
  })));
  const paths = [], items = [];
  function edge(a, b, what, custom) {
    const p = nodes[a], q = nodes[b];
    const dx = Math.sign(q.x - p.x), dy = Math.sign(q.y - p.y);
    assert(custom || !dx || !dy);
    const [line,x,y,align] = custom ?? [
      "M"+(p.x+dx*110)+" "+(p.y+dy*33)+" L"+(q.x-dx*114)+" "+(q.y-dy*37),
      (p.x+q.x)/2+(dy?12:0), (p.y+q.y)/2+(dy?6:-10), dy?"start":"middle",
    ];
    const label = p.label + " → " + q.label + " · " + what;
    paths.push('  <g data-from="'+esc(p.label)+'" data-to="'+esc(q.label)+'" data-object="'+esc(what)+'"><title>'+esc(label)+'</title>'+
      '<path d="'+line+'" stroke="#645970" stroke-width="3" fill="none" marker-end="url(#arrow)"/>'+
      '<text x="'+x+'" y="'+y+'" text-anchor="'+align+'" fill="#4d4057">'+esc(what)+'</text></g>');
  }
  edge(0,1,"input"); edge(1,2,"pixels"); edge(2,3,"notes"); edge(3,4,"take"); edge(4,9,"!code");
  edge(7,2,"pitch"); edge(8,3,"synth"); edge(7,12,"notes"); edge(12,17,"MIDI + stems");
  edge(5,6,"turns"); edge(6,17,"sung line",["M570 210 H604 Q622 210 622 228 V425 Q622 443 640 443 H710 Q728 443 728 461 V483",679,432,"middle"]);
  edge(15,10,"wheel"); edge(10,11,"phonemes"); edge(11,16,"voice"); edge(16,17,"WAV");
  edge(14,13,"parts"); edge(14,19,"11 chapters"); edge(19,18,"events"); edge(18,17,"stereo");
  edge(17,22,"mix"); edge(22,21,"approved"); edge(21,20,"playlist"); edge(20,15,"stream");
  edge(26,25,"notes"); edge(26,20,"24 seconds",["M400 797 V770 Q400 752 382 752 H148 Q130 752 130 734 V712",265,741,"middle"]);
  edge(21,27,"track list",["M520 708 V734 Q520 752 538 752 H772 Q790 752 790 770 V793",655,741,"middle"]);
  edge(17,23,"score",["M852 553 V578 Q852 596 870 596 H1102 Q1120 596 1120 614 V638",985,585,"middle"]);
  edge(23,24,"lead"); edge(23,28,"50 cells"); edge(28,29,"strokes");
  for (const {x,y,label,id,color} of nodes) {
    items.push('  <g data-sound="'+id+'"><rect x="'+(x-110)+'" y="'+(y-33)+'" width="220" height="66" rx="9" fill="'+color+'"/>'+
      '<text x="'+x+'" y="'+(y+8)+'" text-anchor="middle">'+esc(label)+'</text></g>');
  }
  return [
    '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 1580 885" font-family="Arial, sans-serif">',
    '<title>AC Sound · Connections</title>',
    '<desc>Notes, samples and scores pass from instruments into the browser and studio. The catalogue and Clock feed Rax Radio. The Rax wrist supplies a new voice to the studio.</desc>',
    '<defs><marker id="arrow" markerUnits="userSpaceOnUse" orient="auto" markerWidth="14" markerHeight="14" refX="12" refY="7"><path d="M0 0L13 7L0 14L3 7Z" fill="#645970"/></marker></defs>',
    '<rect width="1580" height="885" fill="#fffcf6"/>',
    '<g font-size="20">', ...paths, '</g>',
    '<g font-size="25" font-weight="600" fill="white">', ...items, '</g></svg>',
  ].join("\n") + "\n";
}

// Peak-align the short demonstrations at a restrained level. The tail fade
// keeps preview boundaries quiet. These files are never used for measurement.
const rate = 48000, clips = {};
const peakOf = samples => samples.reduce((p, v) => Math.max(p, Math.abs(v)), 0);
function clip(name, samples, peak = peakOf(samples), right) {
  const n = samples.length, channels = right ? [samples, right] : [samples];
  const bytesPerFrame = 2 * channels.length;
  assert(Number.isFinite(peak) && peak > 0 && n < 15 * rate, "Invalid preview " + name);
  const b = Buffer.alloc(44 + n * bytesPerFrame);
  b.write("RIFF"); b.writeUInt32LE(b.length - 8, 4); b.write("WAVEfmt ", 8);
  b.writeUInt32LE(16, 16); b.writeUInt16LE(1, 20); b.writeUInt16LE(channels.length, 22);
  b.writeUInt32LE(rate, 24); b.writeUInt32LE(rate * bytesPerFrame, 28); b.writeUInt16LE(bytesPerFrame, 32);
  b.writeUInt16LE(16, 34); b.write("data", 36); b.writeUInt32LE(b.length - 44, 40);
  const shape = Array(96).fill(0);
  const ears = right && channels.map(() => Array(96).fill(0));
  channels.forEach((channel, ch) => {
    assert(channel.length === n && channel.every(Number.isFinite), name);
    for (let i = 0; i < n; i++) {
      const x = channel[i] / peak * Math.min(1, i / 32, (n - 1 - i) / 700);
      b.writeInt16LE(Math.round(8200 * x), 44 + i * bytesPerFrame + ch * 2);
      const k = Math.floor(i * shape.length / n);
      const h = Math.round(Math.abs(x) * 100);
      shape[k] = Math.max(shape[k], h);
      if (ears) ears[ch][k] = Math.max(ears[ch][k],h);
    }
  });
  clips[name] = { audio: b.toString("base64"), shape, ears };
}
function clicks(times, boundary) {
  const buffer = new Float32Array(Math.ceil(rate * (boundary + .36)));
  for (const t of [...times, boundary]) {
    const low = t === boundary;
    const start = Math.round(rate * t);
    for (let i = 0; i < .25 * rate; ++i) {
      const s = i / rate;
      buffer[start + i] += Math.sin(2 * Math.PI * s * (low ? 275 : 900)) *
        Math.min(1, i / 48) * Math.exp(-s * (low ? 26 : 65));
    }
  }
  return buffer;
}
function clockCycle(source) {
  const log = console.log, previous = globalThis.sampleRate;
  try {
    console.log = () => {}; // The melody parser emits a trace.
    globalThis.sampleRate = rate;
    const { events, durationSec } = clockScore(source);
    const buffer = new Float32Array(Math.ceil(durationSec * rate));
    for (const e of events) {
      const offset = Math.round(e.startSec * rate);
      const duration = Math.min(buffer.length - offset, Math.round(e.durationSec * rate));
      const voice = new Synth({ id: offset, type: e.waveType, options: { tone: e.frequency },
        duration, attack: Math.round(.005 * rate), decay: Math.round(.05 * rate), volume: e.velocity, pan: 0 });
      for (let i = 0; i < duration; ++i) buffer[offset + i] += voice.next(0);
    }
    return buffer;
  } finally {
    console.log = log;
    if (previous === undefined) delete globalThis.sampleRate;
    else globalThis.sampleRate = previous;
  }
}
// Same short excitation for each pair of measured ears. Fix the room and
// elevation so only side and angle change. The browser supplies both filters.
function earStudy() {
  const positions = [-.9,-.5,-.15,.15,.5,.9];
  const len = Math.round(.4 * rate);
  const dry = new Float32Array(len * positions.length), left = dry.slice(), right = dry.slice();
  for (const [k,pan] of positions.entries()) {
    const h = new UiHrtf(rate, pan, 660, () => .35);
    for (let i = 0; i < len; ++i) {
      const j = k * len + i;
      const t = i / rate;
      if (t < .055) dry[j] = .28 * Math.exp(-120*t) *
        (Math.cos(2*Math.PI*1060*t) + .6*Math.cos(2*Math.PI*2650*t));
      h.mix(dry[j], left, right, j);
    }
  }
  clip("Dry taps", dry);
  clip("Left to right", left, Math.max(peakOf(left), peakOf(right)), right);
}

// A single virtual vowel. The real Whistlegraph reader chooses the timings
// and pitches. A formant filter on AC's synth keeps this example self-contained.
function penStudy() {
  const points = {
    Straight: [[12,60],[318,60]],
    "Three turns": [[12,74],[95,74],[160,15],[234,100],[318,20]],
  };
  const seconds = 1.8, previous = globalThis.sampleRate;
  globalThis.sampleRate = rate;
  const paths = {}, hz = midi => 440 * 2 ** ((midi - 69) / 12);
  try {
    for (const [name, line] of Object.entries(points)) {
      const file = readWhistlegraph({ format: "ac.whistlegraph", version: 1, marks: [{points:line, note:57}],
        voices: [{id:"one", lang:"en", syllables:[{text:"ah",from:0,to:seconds,mark:0}]}] });
      const { gestures } = perform(file).strokes[0];
      const notes = gestures.map(g => g.note);
      assert.deepEqual(notes, name === "Straight" ? [57] : [57,60,57,60]);
      const buffer = new Float32Array(rate * seconds);
      const synth = new Synth({ id:name, type:"sawtooth", options:{tone:hz(notes[0]),formant:"a"},
        duration:buffer.length, attack:Math.round(rate*.045), decay:Math.round(rate*.08), volume:.6, pan:0 });
      for (const {from,to,note} of gestures) {
        if (from) synth.update({slide:hz(note), slideDuration:.06});
        for (let i = Math.round(from*rate); i < Math.round(to*rate); ++i) buffer[i] = synth.next(0);
      }
      paths[name] = {line, seconds, notes};
      clip(name, buffer);
    }
  } finally {
    if (previous === undefined) delete globalThis.sampleRate;
    else globalThis.sampleRate = previous;
  }
  return paths;
}

// Illustrate the timing principle in take-quantize.py. Reposition individual
// strikes in this example. No recording, stem warp, or room capture is used.
function timingStudy(play) {
  const loose = [.10, .57, 1.04, 1.575, 2.11, 2.64, 3.17, 3.66];
  const grid = loose.map((_,i) => .1 + .5*i);
  const hits = { Loose:[loose,loose], "Move band":[grid,loose], "Move both":[grid,grid] };
  const takes = [], timings = {};
  for (const [name,[band,mic]] of Object.entries(hits)) {
    const buffer = new Float32Array(rate*4.2);
    const room = mic.map(t=>t+.012);
    for (const [notes,gain] of [[band,.65],[room,.38]]) {
      notes.forEach((startSec,i) => play({ midi:[72,67,64,67][i%4], startSec, durSec:.2, gain },
        buffer, {sampleRate:rate}));
    }
    timings[name] = {band,room};
    takes.push([name,buffer]);
  }
  const peak = Math.max(...takes.map(([,b])=>peakOf(b)));
  for (const [name,buffer] of takes) clip(name,buffer,peak);
  return timings;
}

// Stereo cancellation, using the 0.5 L + 0.5 R sum in master-audit.mjs.
function monoStudy(play, sung) {
  const mid = new Float32Array(rate*1.6);
  for (const [midi,startSec] of [[60,.05],[67,.93]]) {
    play({midi,startSec,durSec:.32,gain:.24}, mid, {sampleRate:rate});
  }
  const left = mid.slice(), right = mid.slice(), offset = Math.round(.21*rate);
  for (const [i,v] of sung.entries()) {
    left[offset+i] += .85*v;
    right[offset+i] -= .85*v;
  }
  const folded = left.map((v,i) => (v+right[i])/2);
  const peak = Math.max(peakOf(left),peakOf(right));
  assert(folded.every((s,i)=>Math.abs(mid[i]-s)<1e-6));
  clip("Stereo mix",left,peak,right);
  clip("Mono sum",folded,peak);
}

async function sounds() {
  const speech = renderLine("hello", rate);
  clip("Spoken", speech);
  const singer = new Worker(new URL("../lib/feature-map-voice.mjs", import.meta.url));
  const [lines] = await once(singer, "message");
  for (const { name, pcmSha256 } of evidence.wrist.lines) {
    assert.equal(digest(lines[name]), pcmSha256, "Voice changed since the comparison: " + name);
  }
  for (const [id, label] of Object.entries({letGo:"Let go", hello:"Sung", hel:"Hel", lo:"Lo", holdOn:"Hold on", goodbye:"Goodbye"})) {
    clip(label, Float32Array.from(lines[id], v => v / 32768));
  }
  const sung = Float32Array.from(lines.hello, v => v / 32768);
  const rgb = encodeSampleToBitmap(Array.from(sung));
  assert.equal(digest(rgb.pixels), evidence.wrist.pixels.rgbaSha256);
  const returned = decodeBitmapToSample(rgb, rgb);
  const stripe = { column: 85, color: [180, 72, 135, 255] };
  const painted = structuredClone(rgb);
  for (let y = 0; y < rgb.height; ++y) {
    painted.pixels.set(stripe.color, (y * rgb.width + stripe.column) * 4);
  }
  const changed = decodeBitmapToSample(painted, painted);
  assert.equal(sung.length, changed.length);
  assert.equal(changed.filter((x,i) => x !== returned[i]).length, 3 * rgb.height);
  clip("RGB return", returned, peakOf(sung));
  clip("Stripe", changed, peakOf(sung));
  const { input, edited, start, boundary } = evidence.spatial.transition;
  clip("Original taps", clicks(input, boundary - start));
  clip("Edited taps", clicks(edited, boundary - start));
  clip("Sine", clockCycle(evidence.controls.clock.test));
  clip("Harp", clockCycle(evidence.controls.clock.radioOnly));
  const voices = Object.keys(MENU.instruments);
  const fx = [...Object.keys(MENU.fx), "softclip"];
  let saw;
  for (const name of voices) {
    const play = await loadInstrument(name);
    const buffer = new Float32Array(1.25 * rate);
    for (const [midi, startSec, durSec] of [[72, 0, .25], [76, .28, .45]]) {
      play({ midi, startSec, durSec, gain: .85 }, buffer, { sampleRate: rate });
    }
    if (name === "supersaw") saw = buffer;
    clip(name, buffer);
  }
  for (const name of fx) {
    const buffer = saw.slice();
    (await loadFx(name))(buffer, { sampleRate: rate, modulator: speech, drive: 5 });
    assert(buffer.some((v, i) => v !== saw[i]), "Effect did not change the input: " + name);
    clip(name, buffer);
  }
  const play = await loadInstrument("marimba");
  earStudy();
  const pen = penStudy(), timings = timingStudy(play);
  monoStudy(play, sung);
  // Isolate the arrangement on a common grid. Both excerpts use the same
  // registers, gains, lead sample and output gain. No studio stems are read.
  const stepSec = 60 / opening.bpm / opening.divisionsPerBeat;
  const pair = [opening.first, opening.revised].map(part => {
    const buffer = new Float32Array(Math.ceil((4 * opening.stepsPerBar * stepSec + .45) * rate));
    for (const [notes, gain] of [[part.low, .42], [part.chimes, .24]]) {
      for (const [step, midi] of notes) {
        play({ midi, startSec: step * stepSec, durSec: .25, gain }, buffer, { sampleRate: rate });
      }
    }
    const at = Math.round(part.helloStep * stepSec * rate);
    for (let i = 0; i < sung.length; ++i) buffer[at + i] += sung[i] * .65;
    return buffer;
  });
  const peak = Math.max(...pair.map(peakOf));
  clip("First score", pair[0], peak);
  clip("Rewrite", pair[1], peak);
  const { events } = json("../ac-strudel/marimbaba-score.json");
  const marks = SCORE.events.filter(e => e.start < 12).map(e => ({
    start: e.start, beats: e.dur, color: e.color, pts: e.pts,
    progress: Array.from({length:101}, (_, i) =>
      Math.round(SCORE.progressAt(e, e.dur * SCORE.beat * i / 100) / e.total * 10000) / 10000),
  }));
  for (const bpm of [56, 84]) {
    const beat = 60 / bpm;
    const buffer = new Float32Array(Math.ceil((beat * 12 + .45) * rate));
    const first = events.filter(e => e.at < 12);
    assert.deepEqual(first.map(e => [e.at, e.beats, e.pitches]), SCORE.events.filter(e => e.start < 12)
      .map(e => [e.start, e.dur, e.tones.map(t => t.toLowerCase())]));
    assert.equal(first.reduce((sum, e) => sum + e.beats, 0), 12);
    for (const e of first) for (const pitch of e.pitches) {
      const midi = { c5: 72, a4: 69, f4: 65, g4: 67 }[pitch];
      assert(Number.isFinite(midi), pitch);
      play({ midi, startSec: e.at * beat, durSec: e.beats * beat, gain: .85 }, buffer, { sampleRate: rate });
    }
    clip(bpm + " BPM", buffer);
  }
  return { voices, fx, clips, marks, pen, timings, stripe, bitmap: Buffer.from(rgb.pixels).toString("base64") };
}

// Only direct executable/source filenames from the shared command and library
// directories. No release overlays, user-listening indexes or private media.
const categories = [
  ["Release, archives and playback", /archive|catalog-art|ddex|distrokid|dj-usb|finalize|juke|pop-library|publish-release|remote-workspace/],
  ["Covers, film and lyrics", /codify-sections|pixel-sections|motion|photo-canvas|storyboard|render_frames|tiktok|timeline|track-poster|cover-engine|lyricvideo|mediums|preview-shared|reel-substrate|substrate|video-codec|fuser-carol|lyricline|fal\.mjs/],
  ["Mix, spatial audio and metering", /master|spatial|meter|analysis|wav\.mjs|separate-stems/],
  ["Melody, rhythm and arrangement", /counterpoint|melody|composition|necklace|midi_to_np|musicxml_to_np|os_to_np|audio-to-rhythm|gen-np|scorodeon/],
  ["Instruments, sound effects and samples", /bell|piston|ac[-_]material|material\.mjs|explosion|sfx|bbc|freesound|sample-from-youtube|render-.*-samples/],
  ["Studio commands and rendering", /demo|feature-map|menu|play\.mjs|pop\.mjs|renders|render-progress|ac_bake/],
  ["Voices, pitch and alignment", /align|autotune|takes|onset|eleven|pvc|speaker|mfa|perline|perword|phoneme|pitch|profile|rapvox|refine|repair|rfa|say|score|timefit|word|vowel|whisper|whistlegraph|nervox/],
];
function tools() {
  return ["bin", "lib", "lib/c"].flatMap(name => readdirSync(resolve(pop, name), { withFileTypes: true })
    .filter(f => f.isFile() && [".mjs", ".sh", ".c", ".h", ".py"].includes(extname(f.name)))
    .map(f => name + "/" + f.name)).sort().map(path => ({
      path, href: link(path), category: categories.find(([,re]) => re.test(path))?.[0] || "Other tools",
    }));
}
function menu() {
  const labels = { instruments:"Instruments", fx:"Effects", percussion:"Percussion", beds:"Beds",
    master:"Mastering", pitch_time:"Pitch and time", analysis:"Analysis", vocal:"Voice",
    scales:"Scales", forms:"Forms", modulation:"Modulation", score:"Score formats and tools", sample_sources:"Sample collections" };
  return Object.entries(MENU).map(([k, contents]) => [
    labels[k] ?? k, k === "percussion" ? contents.voices :
      k === "sample_sources" ? Object.keys(contents.repos) : Object.keys(contents),
  ]);
}
const data = { ...index(), ...await sounds(), menu: menu(), tools: tools(), traces: traces.map(t => ({
  ...t, refs: t.refs.map(([name, path]) => [name, link(path)]).filter(([,href]) => href),
})), catalogue: json("../system/public/pop.aesthetic.computer/releases/catalog.json").tracks.map(
  ({ slug, title, artist, duration, piece, audio, status, meter, bpm, key, released }) => {
    assert(audio.startsWith("https://assets.aesthetic.computer/") && (!piece || piece.startsWith("https://aesthetic.computer/")));
    assert(studio[slug], "Locate the source for " + slug);
    return { slug, title, artist, duration, piece, audio, status, meter, bpm, key, released, folder: studio[slug] };
  }) };
for (const t of traces) for (const name of t.clips ?? []) assert(clips[name], name);
const svg = graphic() + "\n";
const graph = connections();
for (const [name, contents] of [["ac-sound.svg",svg],["connections.svg",graph]]) {
  if (process.argv.includes("--write-svg")) writeFileSync(resolve(pop, name), contents);
  else assert.equal(load(name), contents, "Rebuild " + name + " with --write-svg");
}
if (process.argv.includes("--strict")) {
  for (const [, name] of load("README.md").matchAll(/\]\(([^)]+)\)/g)) link(name);
}
const paper = resolve(pop, "../papers/arxiv-ac-sound/ac-sound.pdf");
const html = load("lib/feature-map.html").replace("<!--map-->", () => svg)
  .replace("{{paper}}", existsSync(paper) ? relative(out, paper) : "https://papers.aesthetic.computer/ac-sound-26-arxiv.pdf")
  .replace("<!--connections-->", () => graph)
  .replace("/*map-data*/", () => JSON.stringify(data).replaceAll("<", "\\u003c"));
if (process.argv.includes("--stdout")) {
  process.stdout.write(html);
} else {
  mkdirSync(out, { recursive: true });
  writeFileSync(resolve(out, "index.html"), html);
  console.log(data.size, "directories,", data.ac.length, "AC connections,", data.tools.length, "shared sources,",
    data.catalogue.length, "catalogue tracks,", Object.keys(clips).length, "previews");
  console.log("pop/out/ac-sound/index.html");
}
