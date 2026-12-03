import { GM_PROGRAM_NAMES } from "/aesthetic.computer/lib/notepat-programs.mjs";
import { loadPatch } from "/aesthetic.computer/lib/gm.mjs";

const entries = [
  ["Clock scores", "Write notes in order. Spaces separate parallel tracks. A > starts the next section. Digits set the octave, dots shorten notes, commas lengthen them, and an apostrophe lets a note ring across the next beat. Use _ for a rest and ^ to switch struck notes on or off.", ["clock {triangle}ceg dfa", "clock 4c.d_e > 5g,c"], "lib/melody-parser.mjs", "/clock~%7Btriangle%7Dceg~dfa"],
  ["Clock voices", "Put the Notepat instrument number in braces. Numbers 2–128 select GM voices. The gm prefix works for all 128, including {gm1} for piano. {1} retains full volume. A colon sets voice and volume together. Clock also accepts wave names, Hz shifts, speech, and painting samples.", ["{13}c{9}e{12}g", "{gm1:0.4}ceg", "{100hz}c   {#code}c   {sing:A:plain}c"], "lib/melody-parser.mjs", "/clock~%7B13%7Dc%7B9%7De%7B12%7Dg"],
  ["Clock in a piece", "sound.parseMelody reads the same Clock string into sections, tracks and notes. Each pitched synth or GM note carries playable sound.synth arguments. A piece can also pass the instrument number directly. sound.preloadInstrument warms the sample before the first strike.", ['const [note] = sound.parseMelody("{13}c").tracks[0];', 'sound.preloadInstrument(13, "4C");', 'sound.synth(note.synth);'], "lib/disk.mjs", "/clock~%7B13%7Dc"],
  ["Chat percussion", "Play the original chat strike at a chosen pitch and position. A question opens the filter, an exclamation damps the ring quickly, and an ellipsis leaves a softer, longer tail. Strength runs from zero to one.", ['const hit = await net.preload("chat_1");', 'sound.play(hit, sound.chatHit("hey?", { tone: "4F", strength: 0.7, pan: -0.4 }));'], "lib/sound/chat-hit.mjs", "/chat"],
  ["Notepat keys", "C D E F G A B are the lower white keys. V S W R Q are their sharps. H I J K L M N are the next octave’s white keys. Clock and Toss read these keys as pitches.", ["clock cvd", "toss 4c 4e 4g 5c"], "lib/notepat-convert.mjs", "/toss~4c~4e~4g~5c"],
  ["Lyric scores", "Attach a sung syllable to each note with a colon. In Autopat the leading number sets the tempo.", ["autopat 88 C:Twin- C:-kle G:star"], "disks/autopat.mjs", "/autopat~88~C:Twin-~C:-kle~G:star"],
  ["Stage melodies", "Letters A–G select the seven blocks. Each underscore extends the preceding note by one beat.", ["A__BC"], "disks/stage.mjs", "/stage"],
  ["Prompt addresses", "Start with a piece name. Colons select options, spaces supply arguments, and a tilde writes a space in an AC address.", ["line:3 blue 128", "/line:3~blue~128"], "lib/parse.mjs", "/line:3~blue~128"],
  ["Media references", "A sigil identifies the kind of saved work. Use $ for KidLisp, # for paintings, ! for tapes, * for Clock scores, ^ for bags and @ for a handle.", ["$code   #painting   !tape", "*score  ^bag        @handle"], "lib/chat-highlighting.mjs", "/bag"],
  ["Color and gradients", "Use a color name, RGB components or a palette index. A fade joins color stops with hyphens and can take a direction after a colon.", ["c151", "fade:red-blue:vertical"], "lib/num.mjs", "/line:3~fade:red-blue:vertical"],
  ["No Paint brushes", "A brush accepts its size, ink and opacity. Robo supplies gestures, a grid, a repeat count and a speed to the selected brush.", ["line:3 blue 128", "robo box grid:3x3 count:5 speed:1.5"], "disks/robo.mjs", "/robo~box~grid:3x3~count:5~speed:1.5"],
  ["Chat markup", "Backslashes change ink inside a line. Reset restores the default. Single quotes make a prompt line runnable from chat.", ["\\red\\hello\\reset\\ world", "'line:3 blue'"], "lib/chat-highlighting.mjs", "/chat"],
  ["Merry sequences", "Prefix a piece with its duration in seconds and a hyphen. Merry runs the list once and Merryo loops it.", ["merry 3-tone 2-clock", "merryo 0.5-tone 2-clock"], "disks/merry.mjs", "/merry:3-tone:2-clock"],
  ["KidLisp", "Parentheses apply a function to arguments. Drawing forms run in sequence; a $ reference calls a stored piece.", ["(wipe blue) (ink yellow) (line 0 0 64 64)"], "lib/kidlisp.mjs", "/kidlisp"],
  ["Object scores", "Object and Rax read a bounded KidLisp dialect. Ink colors a solid, slab takes two 3D corners and tone gives an object a sound.", ["(ink 255 90 150) (slab -.2 0 -.1 .2 3 .1)", "(tone 220 sine .1)"], "lib/object/object-language.mjs", "/object:8en"],
  ["Rax metre addresses", "Three coordinates name a point in Origin. A room name before @ makes the coordinates relative to that room.", ["12,4,-8", "studio@12,4,-8"], "lib/rax-address.mjs", "/raxdocs"],
  ["Playing cards", "A rank followed by a suit selects one card. Use t for ten and s, h, d or c for suit.", ["cards 3c", "cards qh"], "disks/cards.mjs", "/cards~qh"],
];

const byId = id => document.getElementById(id);
function el(tag, text) {
  const node = document.createElement(tag);
  node.textContent = text;
  return node;
}
for (const [name, rule, examples, source, url] of entries) {
  const section = el("section", "");
  section.className = "entry";
  section.append(el("h2", name));
  const body = el("div", "");
  body.append(el("p", rule), el("pre", examples.join("\n")));
  const links = el("div", "");
  links.className = "links";
  for (const [label, href] of [["Open", url], ["Source", "/aesthetic.computer/" + source]]) {
    const link = el("a", label);
    link.href = href;
    link.setAttribute("aria-label", label + " · " + name);
    links.append(link);
  }
  body.append(links);
  section.append(body);
  byId("catalog").append(section);
}
byId("find").oninput = () => {
  const query = byId("find").value.toLowerCase().trim();
  const sections = [...byId("catalog").children];
  for (const section of sections) section.hidden = !section.textContent.toLowerCase().includes(query);
  byId("empty").hidden = sections.some(section => !section.hidden);
};

const picker = byId("program");
GM_PROGRAM_NAMES.forEach((name, i) => picker.add(new Option((i + 1) + " · " + name, i + 1)));
picker.value = 13;
const phrase = () => "{" + (picker.value === "1" ? "gm1" : picker.value) + "}cegh";
let context, run = 0, voices = [];
function stop() {
  run++;
  for (const voice of voices) voice.release(0.02);
  voices = [];
  byId("play").textContent = "Play";
  byId("status").textContent = "";
}
picker.onchange = () => {
  stop();
  byId("phrase").textContent = "clock " + phrase();
  byId("clock").href = "/clock~" + encodeURIComponent(phrase());
};
byId("play").onclick = async () => {
  if (byId("play").textContent === "Stop") return stop();
  const current = ++run;
  byId("play").textContent = "Stop";
  try {
    context ??= new AudioContext();
    await context.resume();
    if (run !== current) return;
    byId("status").textContent = "Loading instrument…";
    const patch = await loadPatch(Number(picker.value) - 1, context);
    const notes = [60, 64, 67, 72];
    const buffers = await Promise.all(notes.map(note => patch.prefetch(note)));
    if (run !== current) return;
    if (buffers.some(buffer => !buffer)) throw new Error();
    byId("status").textContent = "";
    const start = context.currentTime + 0.03;
    voices = notes.map((note, i) => patch.play(note, { when: start + i * 0.28, duration: 0.23, volume: 0.32 }));
    setTimeout(() => { if (current === run) stop(); }, 1400);
  } catch {
    if (run === current) { stop(); byId("status").textContent = "Couldn’t load this instrument. Try again."; }
  }
};
window.addEventListener("pagehide", stop);
