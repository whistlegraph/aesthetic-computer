import { chatRooms } from "./network-chat.mjs";
import { AGENT_MARK } from "./agent-link.mjs";
import { hotlinks } from "./chat-media.mjs";
import {syntaxSpans,syntaxLine} from "./syntax.mjs";
import {toolTrail} from "./turn-activity.mjs";
import {drawerOptions,drawerIndex} from "./provider-picker.mjs";
// render.mjs — one frame of the aesel interface.
//
// The palette is the Aesthetic Computer prompt's dark scheme (disks/prompt.mjs
// `scheme.dark`): purple ground, pink prompt block, orange highlight, magenta
// handle, light-purple secondary text.
import { existsSync } from "node:fs";
import { homedir } from "node:os";
import { join } from "node:path";
import { MASCOT_HEIGHT, MASCOT_ROW_WIDTH, TILE, TILE_INKS, mascotAt, mascotRow, cellOf, keyRGB, tileThought, tilePixels } from "./mascot.mjs";
import { INKS, MASTHEAD, TITLE_DOT, TITLE_MARK, subtitle, wordmark } from "./masthead.mjs";
import { engineBrand, modelBrand } from "./brand.mjs";
import { rowSpan } from "./selection.mjs";
import { handleCharacterColors, characterColors } from "./handle-colors.mjs";
import { aboutMap } from "./about.mjs";
import { formatJoules } from "./energy.mjs";
import {readableRGB, terminalRGB, terminalTruecolor} from './contrast.mjs';
import { preferApp } from './ac-link.mjs';
import * as utilitext from "./utilitext.mjs";
import { createBuildTicker } from "./build-ticker.mjs";

// The terminal draws pro's layout for every session; the desktop app
// (AESEL_DESKTOP) draws its own.
export const proLayout = (state) => state.profile?.name === "pro" || state.quiet === true;

const ESCAPE = /\x1b(?:\[[0-?]*[ -/]*[@-~]|\][^\x07]*(?:\x07|\x1b\\))/g;
const CONTROLS = /[\x00-\x08\x0b\x0c\x0e-\x1f\x7f]/g;

export const palette = {
  background: [70, 50, 100],
  text: [255, 255, 255],
  prompt: [200, 30, 100],
  block: [200, 30, 100],
  highlight: [255, 135, 40],
  handle: [255, 100, 255],
  soft: [220, 180, 255],
  muted: [190, 172, 225],
  status: [120, 240, 170],
  error: [255, 125, 125],
  you: [255, 125, 180],
  run: [255, 170, 80],
  edit: [130, 255, 130],
  // A line from another session. Its own colour, because it has to be
  // unmistakable for what it is not: something the user typed.
  inbox: [130, 205, 255],
  // The typing bar in pro: one shade up from the ground, so the line being
  // written is a place and not just a row.
  bar: [95, 70, 135],
  // A reply's cloud: near-white, so the machine's prose reads as a message
  // in a bubble, dark ink on it, with a deeper purple for what is soft.
  cloud: [246, 242, 252],
  cloudInk: [42, 28, 66],
  cloudSoft: [112, 72, 166],
  cloudHighlight: [196, 74, 22],
  // Your own bubble: a pink tint of the cloud, dark pink ink, so the two
  // voices read as two voices.
  typedCloud: [248, 228, 240],
  typedInk: [132, 22, 84],
};

const truecolor = terminalTruecolor();

// xterm-256 approximation for terminals without 24-bit color (Terminal.app).
// The dark purple ground has no faithful cube entry, so it is pinned to a
// slate-purple index by hand instead of collapsing into gray.
const LEVELS = [0, 95, 135, 175, 215, 255];
const PINNED = new Map([[palette.background.join(","), 60]]);
function cube(rgb) {
  const pinned = PINNED.get(rgb.join(","));
  if (pinned !== undefined) return pinned;
  const nearest = (value) =>
    LEVELS.reduce((best, level, index) => (Math.abs(level - value) < Math.abs(LEVELS[best] - value) ? index : best), 0);
  const [r, g, b] = rgb.map(nearest);
  return 16 + 36 * r + 6 * g + b;
}
const themeSlots = new Map(Object.entries({text:7,prompt:13,highlight:3,handle:5,soft:6,muted:8,status:2,error:1,you:9,run:11,edit:10}).map(([role,index]) => [palette[role].join(","),index]));
let pageBackground = null;
export function setPageBackground(rgb) {
  pageBackground = Array.isArray(rgb) && rgb.length === 3 && rgb.every(n=>Number.isFinite(n)&&n>=0&&n<=255) ? rgb : null;
}
// The title is the address, so a screenshot says where to go. Its letters
// take the colours a handle would, held readable against the page; the dot,
// which makes it a website, takes the highlight.
export const TITLE = "Aesel.App";
function paintTitle(text,useColor=true,hover=false){
  if(!useColor)return text;
  const rgb=handleCharacterColors(text.toLowerCase());
  return (hover?bg(palette.block):'')+Array.from(text).map((ch,i)=>ch==='.'?`${color.highlight}\x1b[1m.\x1b[22m`:`${pageInk(rgb[i])}${ch}`).join('')+color.reset+color.ground;
}
export function coloredHandle(account,colors,useColor=true,hover=false){
  if(!useColor)return account;
  const rgb=Array.isArray(colors)&&colors.length===Array.from(account).length?colors:handleCharacterColors(account);
  return (hover?'\x1b[4m':'')+Array.from(account).map((ch,i)=>`${pageInk(rgb[i])}${ch}`).join('')+'\x1b[0m'+color.ground;
}

// A handle named in a reply, coloured the same way. A wrap can split one: the
// tail of a split handle takes the tail of its colours.
function handleInk(handle, value, all = handleCharacterColors(handle)) {
  const chars = Array.from(value);
  const rgb = value.startsWith('@') ? all : all.slice(all.length - chars.length);
  return chars.map((ch, i) => `${pageInk(rgb[i] || all.at(-1))}${ch}`).join('') + color.reset + color.ground;
}

// Slab adjusts these ANSI hues to the actual tab background as its status
// changes. The macOS appearance alone cannot tell us how light that page is.
const slabHues = [[1,352],[2,141],[3,46],[4,217],[5,283],[6,185],
  [9,358],[10,126],[11,27],[12,247],[13,309],[14,174]];
function pageInk([r,g,b]) {
  if (!followsSlab) return exact([r,g,b]);
  if (pageBackground) return exact(readableRGB([r,g,b],pageBackground,{truecolor,minimum:5}));
  const high = Math.max(r,g,b), low = Math.min(r,g,b), delta = high-low;
  if (delta < 12) return '\x1b[38;5;8m';
  const hue = ((high===r ? (g-b)/delta : high===g ? (b-r)/delta+2 : (r-g)/delta+4)*60+360)%360;
  const distance = value => Math.min(Math.abs(hue-value),360-Math.abs(hue-value));
  const index = slabHues.reduce((best, next) => distance(next[1]) < distance(best[1]) ? next : best)[0];
  return `\x1b[38;5;${index}m`;
}

// Page roles use Slab's readable ANSI palette; surfaces with their own
// background (code and bubbles) keep their own coordinated inks.
const exact = (rgb) => (truecolor ? `\x1b[38;2;${rgb.join(";")}m` : `\x1b[38;5;${cube(rgb)}m`);
const SLAB_INK = new Map([
  [palette.text.join(","), "\x1b[39m"],
]);
const fg = (rgb) => {
  if (!followsSlab) return exact(rgb);
  const key = rgb.join(",");
  if (pageBackground && themeSlots.has(key)) return exact(readableRGB(rgb,pageBackground,{truecolor,minimum:5}));
  if (SLAB_INK.has(key)) return SLAB_INK.get(key);
  return themeSlots.has(key) ? `\x1b[38;5;${themeSlots.get(key)}m` : exact(rgb);
};
// The ground is the window's own in a Slab window; every other ground the
// interface paints — the bar, the tray, the cloud — is exact.
const bg = (rgb) => (followsSlab && rgb === palette.background ? "\x1b[49m" : truecolor ? `\x1b[48;2;${rgb.join(";")}m` : `\x1b[48;5;${cube(rgb)}m`);

// Slab tints the whole Terminal window by session status — lifted while the
// machine works, pulled toward the prompt's pink when it wants you, settled
// deeper when it is done. Painting our own fixed ground on top of that leaves
// the interface one purple and the rest of the window another, so a hard
// rectangle appears around the text and moves every time the status changes.
//
// Where Slab is managing the window, inherit its colour and let the whole
// window carry the signal together. Everywhere else — a plain Terminal, iTerm,
// an ssh session — keep painting, because this palette's light text needs a
// dark ground under it and there is nobody else to supply one.
const slabState = join(
  process.env.SLAB_HOME || join(homedir(), ".local", "share", "slab"),
  "state",
);
const groundMode = (process.env.AESEL_GROUND || "").toLowerCase();
const slabManagesWindow =
  process.env.TERM_PROGRAM === "Apple_Terminal" && existsSync(slabState);
// In a window Slab dresses, the ink follows Slab's theme slots too, so the
// words sit in the palette the window was given rather than in 24-bit tones
// Terminal.app renders pale. AESEL_THEME=own keeps the interface's own ink.
const followsSlab = process.env.AESEL_THEME === "slab" || (process.env.AESEL_THEME !== "own" && slabManagesWindow);
export const paintsGround =
  groundMode === "paint" || (groundMode !== "inherit" && !slabManagesWindow);

export const color = {
  reset: "\x1b[0m",
  bold: "\x1b[1m",
  italic: "\x1b[3m",
  faint: "\x1b[2m",
  inverse: "\x1b[7m",
  get ground() { return (paintsGround ? bg(palette.background) : "") + fg(palette.text); },
  get text() { return fg(palette.text); },
  get prompt() { return fg(palette.prompt); },
  get highlight() { return fg(palette.highlight); },
  get handle() { return fg(palette.handle); },
  get soft() { return fg(palette.soft); },
  get muted() { return fg(palette.muted); },
  get status() { return fg(palette.status); },
  get error() { return fg(palette.error); },
  get you() { return fg(palette.you); },
  get run() { return fg(palette.run); },
  get edit() { return fg(palette.edit); },
  get inbox() { return pageInk(palette.inbox); },
  block: bg(palette.block) + exact(palette.text),
};

// The aesel splash paints the piece's name a hue per character. These are the
// palette's saturated entries in the order they read best left to right — warm
// through pink into green — skipping `error` and the two purples, which are the
// interface's own vocabulary and would make a name look like a status.
export const aeselInk = {
  frame: fg(palette.soft),
  name: [
    fg(palette.highlight),
    fg(palette.handle),
    fg(palette.you),
    fg(palette.edit),
    fg(palette.status),
    fg(palette.run),
  ],
  address: fg(palette.muted),
  cursor: fg(palette.prompt),
  legs: fg(palette.muted),
  reset: color.reset + color.ground,
};

// Static, low-contrast grain. SGR styling and selected control backgrounds survive.
export function woodgrain(line,row=0) {
  let x=0,explicit=false,last='',out='';
  for(const token of line.match(/\x1b\[[0-?]*[ -/]*[@-~]|[^\x1b]/gu)||[]) {
    if(token.startsWith('\x1b')) {
      if(token.endsWith('m')) { const codes=token.slice(2,-1).split(';').map(Number);if(codes[0]===0||codes[0]===49)explicit=false;if(codes[0]===48||(codes[0]>=40&&codes[0]<=47))explicit=true;last=''; }
      out+=token;continue;
    }
    if(!explicit) {
      const tone=(Math.floor(x/5)+row*3+Math.floor(x/17))%9;
      const rgb=tone===0?[67,45,30]:tone<3?[58,39,28]:[51,35,27];
      const escape=truecolor?'\x1b[48;2;'+rgb.join(';')+'m':'\x1b[48;5;'+(tone===0?237:tone<3?236:235)+'m';
      if(last!==escape){out+=escape;last=escape;}
    }
    out+=token;x+=charWidth(token);
  }
  return out;
}

export function cleanText(value) {
  return String(value ?? "")
    .replace(ESCAPE, "")
    .replace(CONTROLS, "")
    .replace(/\r/g, "")
    .replace(/\t/g, "  ");
}

// Cells wide, not characters long. A terminal gives an emoji or a CJK glyph
// two columns and a combining mark none, so counting characters measures a row
// short — and a row measured short overflows the window, wraps, and scrolls
// the whole frame up. The QR code lives on the bottom rows, so it is the first
// thing that goes. Erring wide is therefore the safe direction: an over-counted
// row is merely a space short, an under-counted one destroys the frame.
const ZERO = [
  [0x0300, 0x036f], [0x200b, 0x200f], [0x20d0, 0x20f0], [0xfe00, 0xfe0f],
];
const WIDE = [
  [0x1100, 0x115f], [0x231a, 0x231b], [0x2329, 0x232a], [0x23e9, 0x23ec],
  [0x23f0, 0x23f0], [0x23f3, 0x23f3], [0x25fd, 0x25fe], [0x2614, 0x2615],
  [0x2648, 0x2653], [0x267f, 0x267f], [0x2693, 0x2693], [0x26a1, 0x26a1],
  [0x26aa, 0x26ab], [0x26bd, 0x26be], [0x26c4, 0x26c5], [0x26ce, 0x26ce],
  [0x26d4, 0x26d4], [0x26ea, 0x26ea], [0x26f2, 0x26f3], [0x26f5, 0x26f5],
  [0x26fa, 0x26fa], [0x26fd, 0x26fd], [0x2705, 0x2705], [0x270a, 0x270b],
  [0x2728, 0x2728], [0x274c, 0x274c], [0x274e, 0x274e], [0x2753, 0x2755],
  [0x2757, 0x2757], [0x2795, 0x2797], [0x27b0, 0x27b0], [0x27bf, 0x27bf],
  [0x2b1b, 0x2b1c], [0x2b50, 0x2b50], [0x2b55, 0x2b55], [0x2e80, 0x303e],
  [0x3041, 0x33ff], [0x3400, 0x4dbf], [0x4e00, 0x9fff], [0xa000, 0xa4cf],
  [0xa960, 0xa97f], [0xac00, 0xd7a3], [0xf900, 0xfaff], [0xfe10, 0xfe19],
  [0xfe30, 0xfe6f], [0xff00, 0xff60], [0xffe0, 0xffe6], [0x1f000, 0x1faff],
  [0x20000, 0x3fffd],
];
const within = (code, ranges) => ranges.some(([low, high]) => code >= low && code <= high);

function charWidth(character) {
  const code = character.codePointAt(0);
  // Most terminal cells, including the empty page, are printable ASCII.
  if (code >= 0x20 && code <= 0x7e) return 1;
  if (within(code, ZERO)) return 0;
  return within(code, WIDE) ? 2 : 1;
}

export function textWidth(value) {
  let width = 0;
  for (const character of cleanText(value)) width += charWidth(character);
  return width;
}

export function clipText(value, width) {
  const characters = Array.from(cleanText(value));
  if (textWidth(characters.join("")) <= width) return characters.join("");
  if (width <= 1) return "…".slice(0, width);
  let used = 0;
  const kept = [];
  for (const character of characters) {
    const columns = charWidth(character);
    if (used + columns > width - 1) break;
    kept.push(character);
    used += columns;
  }
  return `${kept.join("")}…`;
}

export function wrapText(value, width) {
  const safeWidth = Math.max(1, width);
  const output = [];
  const paragraphs = cleanText(value).split("\n");

  for (const paragraph of paragraphs) {
    if (!paragraph) {
      output.push("");
      continue;
    }
    let remaining = paragraph;
    while (textWidth(remaining) > safeWidth) {
      const characters = Array.from(remaining);
      // How many characters fill one row, and the last space inside them — a
      // word break is taken only if it leaves the row better than half full.
      // At least one character always goes, or a glyph wider than the column
      // would spin here forever.
      let used = 0;
      let count = 0;
      let breakAt = -1;
      while (count < characters.length) {
        const columns = charWidth(characters[count]);
        if (used + columns > safeWidth) break;
        if (characters[count] === " ") breakAt = count;
        used += columns;
        count += 1;
      }
      if (count === 0) count = 1;
      const at = breakAt > Math.floor(safeWidth * 0.45) ? breakAt : count;
      output.push(characters.slice(0, at).join("").trimEnd());
      remaining = characters.slice(at).join("").trimStart();
    }
    output.push(remaining);
  }
  return output;
}

// Paint a span, then fall back to the purple ground so the row stays filled.
function paint(enabled, tone, value) {
  if (!enabled) return value;
  const tones = tone.split(" ").map((name) => /^host\d$/.test(name) ? hostPaint(Number(name.slice(4))) : color[name] || "").join("");
  return `${tones}${value}${color.reset}${color.ground}`;
}

function surfacePaint(role, value, background, inks = palette) {
  const base = role.replace(/\bbold\b/g, '').trim() || 'text';
  const rgb = readableRGB(inks[base] || inks.text, background, {truecolor});
  return `${exact(rgb)}${/\bbold\b/.test(role) ? '\x1b[1m' : ''}${value}\x1b[22m`;
}

// Code stands on its own deep ink-violet ground, a step darker than the page
// and cooler than the old charcoal, so a block reads as a block and still
// belongs to the purple. Its inks are fixed for that ground and checked for
// contrast on it: keywords pink, strings green, numbers and values orange,
// calls blue, properties lilac, brackets dim, comments muted.
const CODE_BG = [24, 19, 38];
const CODE_INKS = {
  text: [236, 230, 248], prompt: [255, 121, 198], status: [140, 240, 160], highlight: [255, 170, 90],
  soft: [200, 186, 240], call: [130, 200, 255], prop: [190, 160, 250], punct: [140, 128, 175],
  muted: [124, 114, 156], error: palette.error,
};
const codeBackground = () => bg(CODE_BG);
function codePaint(role, value) {
  const italic = role === "muted" ? "\x1b[3m" : "";
  return `${codeBackground()}${italic}${surfacePaint(role, value, CODE_BG, CODE_INKS)}${italic ? "\x1b[23m" : ""}`;
}

// Make a painted row exactly `width` columns: pad it short, clip it long, and
// carry its colour either way. Every row of every frame goes through this, so
// no row can reach the terminal wide enough to wrap — and since one wrapped
// row scrolls the entire frame, this is what keeps the QR code on screen.
const SPANS = /(\x1b(?:\[[0-?]*[ -/]*[@-~]|\][^\x07]*(?:\x07|\x1b\\)))/;

function fit(value, width) {
  const parts = String(value ?? "").split(SPANS);
  let out = "";
  let used = 0;
  let full = false;
  for (let index = 0; index < parts.length; index += 1) {
    if (!parts[index]) continue;
    if (index % 2 === 1) {
      out += parts[index]; // An escape sequence costs no columns.
      continue;
    }
    if (full) continue;
    for (const character of parts[index]) {
      const columns = charWidth(character);
      // A double-width glyph on the last column is dropped rather than let
      // through: the terminal would wrap it whole onto the next row.
      if (used + columns > width) {
        full = true;
        break;
      }
      out += character;
      used += columns;
    }
  }
  return out + " ".repeat(Math.max(0, width - used));
}

const STYLES = {
  user: ["YOU", "you"],
  assistant: ["AC", "soft"],
  command: ["RUN", "run"],
  // A direct command: run by Aesel in the workspace, no model, no braincells.
  shell: ["$", "run"],
  change: ["EDIT", "edit"],
  publish: ["PUB", "handle"],
  notice: ["·", "muted"],
  error: ["!", "error"],
  inbox: ["↓", "inbox"],
  // A line you typed, in pro: the prompt glyph and the words, no badge.
  typed: ["›", "prompt"],
};

const BODY_TONES = { shell: "muted", notice: "muted", error: "error", inbox: "inbox", typed: "prompt" };

// The little markdown a reply is written in, read rather than shown: the
// markers come out and what they marked keeps its meaning as a tone. Bold is
// bold, inline code is soft, a heading is the highlight, a bullet is a bullet.
// Offsets are on the cleaned text, which is what gets wrapped and painted.
export function markdown(source) {
  const spans = [];
  const lines = String(source ?? "").split("\n");
  let offset = 0;
  const out = lines.map((line) => {
    let text = line;
    let lineTone = "";
    const heading = /^\s{0,3}(#{1,6})\s+(.*)$/.exec(text);
    if (heading) { text = heading[2]; lineTone = heading[1].length <= 2 ? "highlight bold" : "bold"; }
    // A quote is set off by a rule and read softly; a list keeps its marker,
    // muted, so the item is what the eye lands on.
    const quote = !heading && /^\s{0,3}>\s?(.*)$/.exec(text);
    if (quote) { text = `│ ${quote[1]}`; lineTone = "soft italic"; }
    const marker = /^(\s*)(?:([-*+])|(\d{1,3}[.)]))\s+/.exec(text);
    let lead = 0;
    if (!heading && !quote && marker) {
      const mark = marker[2] ? "• " : `${marker[3]} `;
      text = marker[1] + mark + text.slice(marker[0].length);
      lead = marker[1].length + mark.length;
    }
    // Inline marks, innermost first: code keeps its insides verbatim.
    const inline = [];
    let cleaned = "";
    let i = 0;
    while (i < text.length) {
      let m;
      if ((m = /^`([^`\n]+)`/.exec(text.slice(i)))) { inline.push({ start: cleaned.length, end: cleaned.length + m[1].length, tone: "soft" }); cleaned += m[1]; i += m[0].length; continue; }
      if ((m = /^\*\*([^*\n]+)\*\*/.exec(text.slice(i)))) { inline.push({ start: cleaned.length, end: cleaned.length + m[1].length, tone: "bold" }); cleaned += m[1]; i += m[0].length; continue; }
      // Italic only between word boundaries, so 2*3*4 and snake_case stay as written.
      if (!/\w/.test(text[i - 1] || "") && (m = /^([*_])(?![\s*_])([^*_\n]+?)(?<!\s)\1(?!\w)/.exec(text.slice(i)))) { inline.push({ start: cleaned.length, end: cleaned.length + m[2].length, tone: "italic" }); cleaned += m[2]; i += m[0].length; continue; }
      // An @handle wears its own colours, the way it does everywhere on AC.
      if (!/[\w@/.]/.test(text[i - 1] || "") && (m = /^@[a-z0-9](?:[a-z0-9._-]{0,30}[a-z0-9])?(?![\w@])/i.exec(text.slice(i)))) { inline.push({ start: cleaned.length, end: cleaned.length + m[0].length, tone: "text", handle: m[0] }); cleaned += m[0]; i += m[0].length; continue; }
      if ((m = /^\[([^\]\n]+)\]\((https?:[^)\s]+)\)/.exec(text.slice(i)))) { inline.push({ start: cleaned.length, end: cleaned.length + m[1].length, tone: "soft", url: m[2] }); cleaned += m[1]; i += m[0].length; continue; }
      cleaned += text[i]; i += 1;
    }
    if (lineTone) spans.push({ start: offset, end: offset + cleaned.length, tone: lineTone });
    else {
      if (lead) spans.push({ start: offset, end: offset + lead, tone: "muted" });
      for (const span of inline) spans.push({ ...span, start: span.start + offset, end: span.end + offset });
    }
    offset += cleaned.length + 1;
    return cleaned;
  });
  return { text: out.join("\n"), spans };
}

function outputRows(source,width,useColor,tone,code=false,prose=false,ink=null,identity=null){
  const read = prose && !code ? markdown(source) : { text: source, spans: [] };
  const text = read.text;
  const links=Array.from(text.matchAll(/https?:\/\/[^\s<>"'`]+/g),m=>{const url=m[0].replace(/[.,;!?)\]}]+$/g,'');return {start:m.index,end:m.index+url.length,tone:'soft',url};});
  let sourceOffset=0;
  const codeSpans=code?text.split('\n').flatMap(line=>{const tokens=syntaxSpans(line).map(s=>({...s,start:s.start+sourceOffset,end:s.end+sourceOffset}));sourceOffset+=line.length+1;return tokens;}):[];
  const marked=read.spans.filter(s=>!links.some(l=>s.start<l.end&&s.end>l.start));
  const spans=[...codeSpans.filter(s=>!links.some(l=>s.start<l.end&&s.end>l.start)),...marked,...links].sort((a,b)=>a.start-b.start);
  let cursor=0;
  return wrapText(text,width).map(line=>{
    const start=Math.max(cursor,text.indexOf(line,cursor));cursor=start+line.length;
    return syntaxLine(text,spans,start,cursor,(role,value,span)=>{
      if (useColor && !ink && span?.handle) {
        const own = identity?.account === span.handle.toLowerCase();
        return handleInk(span.handle, value, own ? identity.colors : undefined);
      }
      const painted=ink?ink(role==='text'?tone:role,value):paint(useColor,role==='text'?tone:role,value);
      return useColor&&span?.url?`\x1b]8;;${preferApp(span.url)}\x07\x1b[4m${painted}\x1b[24m\x1b]8;;\x07`:painted;
    });
  });
}

// A Markdown table in a reply: a header row, a |---| rule, then rows. Found at
// the block level because laying one out needs the width.
const TABLE_ROW = /^[ \t]*\|.*\|[ \t]*$/;
const TABLE_RULE = /^[ \t]*\|?[ \t]*:?-{2,}:?[ \t]*(\|[ \t]*:?-{2,}:?[ \t]*)*\|?[ \t]*$/;
export function splitTables(text) {
  const lines = text.split("\n"), parts = [];
  let prose = [];
  for (let i = 0; i < lines.length; i += 1) {
    if (TABLE_ROW.test(lines[i]) && TABLE_RULE.test(lines[i + 1] || "")) {
      let end = i + 2;
      while (end < lines.length && TABLE_ROW.test(lines[end])) end += 1;
      if (prose.length) parts.push({ table: false, text: prose.join("\n") });
      prose = [];
      parts.push({ table: true, text: lines.slice(i, end).join("\n") });
      i = end - 1;
    } else prose.push(lines[i]);
  }
  if (prose.length) parts.push({ table: false, text: prose.join("\n") });
  return parts;
}

const tableCells = (line) => line.trim().replace(/^\|/, "").replace(/\|$/, "").split(/(?<!\\)\|/).map(cell => markdown(cell.trim().replace(/\\\|/g, "|")).text);
const NUMERIC = /^[-+~≈$€£]?\d[\d,]*(\.\d+)?\s?(%|[kKmMbB]|ms|s|x|×)?$/;
const HOSTNAME = /^[a-z0-9-]+(\.[a-z0-9-]+)+$/i;
const EMPTY = /^(0|0\.0+|0%|—|–|-|·|none|n\/a)?$/i;
const TOTAL = /^(total|totals|sum|all|overall)\b/i;

// What a number weighs: its value, with k/m/b suffixes and thousands commas read.
function numberOf(cell) {
  const m = /^[-+~≈$€£]?([\d,]*\.?\d+)\s?([kKmMbB])?/.exec(cell);
  if (!m) return null;
  const n = Number(m[1].replace(/,/g, ""));
  return Number.isFinite(n) ? n * ({ k: 1e3, m: 1e6, b: 1e9 }[(m[2] || "").toLowerCase()] || 1) : null;
}

// A site keeps one colour from table to table: its root domain picks one of
// the ten character colours handles are written in, through the same
// theme-aware ink, so aesthetic.computer is always the same ink and
// notepaint.art never reads as nopaint.art.
export function hostInk(host) {
  const root = host.toLowerCase().split(".").slice(-2).join(".");
  // FNV-1a with a final mix, seeded so the network's ten main roots —
  // aesthetic.computer, nopaint.art, sotce.net, laklok.com, notepaint.art,
  // whistlegraph.org, notepat.com, oskiewar.com, mime.ac — each
  // take a different one of the ten colours.
  let h = (0x811c9dc5 ^ 363237) >>> 0;
  for (const ch of root) h = Math.imul((h ^ ch.charCodeAt(0)) >>> 0, 0x01000193) >>> 0;
  h = Math.imul((h ^ (h >>> 13)) >>> 0, 0x5bd1e995) >>> 0;
  return ((h ^ (h >>> 15)) >>> 0) % characterColors.length;
}
const hostPaint = (index) => pageInk(characterColors[index]);

// The tone a cell takes: the header in the highlight; an empty or zero cell
// muted so absence reads as absence; a column's largest number bold in the
// highlight and its small ones soft, so the eye finds the weight without
// reading every digit; a hostname in its own steady colour.
export function cellTone(cell, { header = false, first = false, max = null, total = false } = {}) {
  if (header) return "highlight bold";
  if (EMPTY.test(cell)) return "muted";
  if (total) return "bold";
  if (HOSTNAME.test(cell)) return `host${hostInk(cell)}${first ? " bold" : ""}`;
  const n = numberOf(cell);
  if (n !== null && max) {
    if (n >= max) return "highlight bold";
    if (n / max < 0.2) return "soft";
  }
  return first ? "bold" : "text";
}

// Columns two cells apart, the header in the highlight over a muted rule,
// numbers set right. Too wide for the page, the widest columns wrap; too many
// columns even for that, and each row is set as a little record instead.
export function tableRows(source, width, useColor) {
  const lines = source.split("\n");
  const header = tableCells(lines[0]);
  const aligns = tableCells(lines[1]).map(rule => /:$/.test(rule.trim()) && !/^:/.test(rule.trim()) ? "right" : null);
  const body = lines.slice(2).map(tableCells);
  const count = Math.max(header.length, ...body.map(row => row.length));
  const rows = [header, ...body].map(row => Array.from({ length: count }, (_, i) => row[i] || ""));
  const right = Array.from({ length: count }, (_, i) => aligns[i] === "right" || (body.length && body.every(row => !row[i] || NUMERIC.test(row[i])) && body.some(row => row[i])));
  const gap = 2;
  const widths = Array.from({ length: count }, (_, i) => Math.max(1, ...rows.map(row => textWidth(row[i]))));
  const total = () => widths.reduce((a, b) => a + b, 0) + gap * (count - 1);
  // Numbers never wrap; words wrap down to eight cells and no further.
  const limits = widths.map((natural, i) => right[i] ? natural : Math.min(natural, 8));
  while (total() > width) {
    const room = widths.map((w, i) => w - limits[i]);
    const widest = room.indexOf(Math.max(...room));
    if (room[widest] <= 0) break;
    widths[widest] -= 1;
  }
  // Each numeric column's largest value, the one cell set in the highlight. A
  // total row is the sum, not the winner, so it stays out of the race and is
  // set bold instead.
  const isTotal = (row) => TOTAL.test(row[0] || "");
  const maxes = Array.from({ length: count }, (_, i) => right[i] ? Math.max(0, ...body.filter(row => !isTotal(row)).map(row => numberOf(row[i] || "") ?? 0)) : null);
  if (total() > width) {
    const label = Math.min(Math.max(...header.map(textWidth)), Math.floor(width / 3));
    return body.flatMap((row, r) => [
      ...(r ? [""] : []),
      ...row.flatMap((cell, i) => wrapText(cell || "", Math.max(1, width - label - 2)).map((piece, k) =>
        paint(useColor, "muted", (k ? "" : clipText(header[i] || "", label)).padEnd(label) + "  ") + paint(useColor, cellTone(cell, { first: i === 0, max: maxes[i], total: isTotal(row) }), piece))),
    ]);
  }
  const out = [];
  rows.forEach((row, r) => {
    const wrapped = row.map((cell, i) => wrapText(cell, widths[i]));
    const height = Math.max(...wrapped.map(cell => cell.length));
    for (let k = 0; k < height; k += 1) {
      out.push(wrapped.map((cell, i) => {
        const piece = cell[k] || "", pad = " ".repeat(Math.max(0, widths[i] - textWidth(piece)));
        const set = right[i] ? pad + piece : piece + pad;
        return paint(useColor, cellTone(cell.join(" "), { header: r === 0, first: i === 0, max: maxes[i], total: r > 0 && isTotal(row) }), set);
      }).join(" ".repeat(gap)).trimEnd());
    }
    if (r === 0) out.push(paint(useColor, "muted", "─".repeat(Math.min(width, total()))));
  });
  return out;
}

// The model's plan, pinned over the bar until every step is done. Long plans
// fold: the steps already done become a count, and the active step and the
// next few stay in view.
export function planRows(plan, width, room, useColor, now = Date.now()) {
  if (!Array.isArray(plan) || !plan.length) return [];
  const done = plan.filter(step => step.status === 'done').length;
  const mark = { done: '✓', active: '›', pending: '○' };
  const tone = { done: 'muted', active: 'highlight', pending: 'text' };
  let shown = plan.map((step, index) => ({ ...step, index }));
  const head = paint(useColor, 'muted', `plan · ${done}/${plan.length}`);
  if (shown.length > room - 1) {
    const focus = Math.max(0, plan.findIndex(step => step.status !== 'done'));
    shown = shown.slice(Math.max(0, Math.min(focus, plan.length - (room - 1))), Math.max(0, Math.min(focus, plan.length - (room - 1))) + room - 1);
  }
  // A faded age trails each step: when it started if under way, when it
  // finished if done. Waiting steps have no moment worth naming yet.
  return [head, ...shown.map(step => {
    const age = step.status !== 'pending' && step.since ? planAge(now - step.since) : '';
    const tail = age ? `  ${age}` : '';
    return paint(useColor, tone[step.status], clipText(`${mark[step.status]} ${step.text}`, Math.max(8, width - textWidth(tail)))) + (tail ? paint(useColor, 'muted faint', tail) : '');
  })];
}

// The Rax loop's queue as this terminal sees it: the tickets in the running
// turn, its helpers and measured tokens, then what is waiting behind it.
export function ticketRows(board, width, room, useColor, now = Date.now()) {
  if (!board || (!board.active && !board.waiting?.length)) return [];
  const active = board.active?.tickets || [], waiting = board.waiting || [];
  const helpers = board.active?.helpers || 0, names = board.active?.names || [];
  const head = [
    'rax',
    active.length ? `${active.length} ${board.active.status || 'working'}` : '',
    waiting.length ? `${waiting.length} queued` : '',
    board.active?.tokens ? `${compactCount(board.active.tokens)} tokens` : '',
    helpers ? `${helpers} helper${helpers === 1 ? '' : 's'}${names.length ? ` (${names.join(', ')})` : ''}` : '',
  ].filter(Boolean).join(' · ');
  const rows = [paint(useColor, 'muted', clipText(head, width))];
  const age = board.active?.since ? planAge(now - board.active.since).replace(' ago', '') : '';
  const line = (mark, tone, ticket, tail = '') => paint(useColor, tone, clipText(`${mark} ${ticket.id.slice(4, 10)} ${ticket.task || ''}`.trimEnd(), Math.max(8, width - textWidth(tail))))
    + (tail ? paint(useColor, 'muted faint', tail) : '');
  const space = Math.max(1, room - 1);
  const shownActive = active.slice(0, Math.max(1, space - Math.min(waiting.length, 2)));
  shownActive.forEach((ticket, i) => rows.push(line('›', 'highlight', ticket, i === 0 && age ? `  ${age}` : '')));
  const left = Math.max(0, space - shownActive.length);
  const shownWaiting = waiting.slice(0, waiting.length > left ? Math.max(0, left - 1) : left);
  for (const ticket of shownWaiting) rows.push(line('○', 'text', ticket));
  const hidden = active.length - shownActive.length + waiting.length - shownWaiting.length;
  if (hidden > 0) rows.push(paint(useColor, 'muted', `  +${hidden} more`));
  return rows;
}

function compactCount(n) {
  return n >= 1e6 ? `${(n / 1e6).toFixed(1)}M` : n >= 1e3 ? `${Math.round(n / 1e3)}k` : String(n);
}

function planAge(ms) {
  const seconds = Math.max(0, Math.floor(ms / 1000));
  if (seconds < 5) return 'now';
  if (seconds < 60) return `${seconds}s ago`;
  if (seconds < 3600) return `${Math.floor(seconds / 60)}m ago`;
  return `${Math.floor(seconds / 3600)}h ago`;
}

// Typing and footer animation do not change the conversation. Keep its wrapped
// rows, including syntax and links, instead of repainting the full history.
// Content, layout and appearance are part of the key; streamed edits miss it.
const entryCache = new Map();
function entryLines(entry, width, useColor, gutter = "wide", profile = null) {
  // Profile colors can arrive after the first frame. Only replies with
  // mentions need to be repainted when the signed-in palette changes.
  const identity = entry.kind === "assistant" && entry.text.includes("@") ? profile : null;
  const key = JSON.stringify([entry.kind, entry.text, entry.from, entry.wave, width, useColor, gutter, TYPED_STYLE, CORNERS, LIGHT, entry.detail || DETAIL, entry.fold || 0, entry.caret || 0, entry.pulse || 0, pageBackground, identity]);
  if (entryCache.has(key)) {
    const rows = entryCache.get(key);
    entryCache.delete(key); entryCache.set(key, rows);
    return rows;
  }
  const rows = drawEntryLines(entry, width, useColor, gutter, identity);
  // Large streaming replies should not retain a copy of every partial version.
  if (key.length <= 16000) {
    entryCache.set(key, rows);
    if (entryCache.size > 1024) entryCache.delete(entryCache.keys().next().value);
  }
  return rows;
}

function drawEntryLines(entry, width, useColor, gutter, identity) {
  // Older checkpoints may still contain tool payloads. They never return to
  // the page; current activity has its own bounded feed below it.
  if (entry.kind === 'command' || entry.kind === 'change') return [];
  if (entry.kind === 'tool') return [paint(useColor,entry.text.startsWith("×")?"error":"muted",clipText(entry.text,width))];
  if (entry.kind === 'usage') {
    const rows = [], room = Math.max(1, width - 1);
    let row = '';
    for (const part of cleanText(entry.text).split(' · ')) {
      const next = row ? `${row} · ${part}` : part;
      if (textWidth(next) <= room) { row = next; continue; }
      if (row) rows.push(row);
      const wrapped = wrapText(part, room);
      row = wrapped.pop() || ''; rows.push(...wrapped);
    }
    if (row) rows.push(row);
    return rows.map(line => paint(useColor, 'muted', ` ${line}`));
  }
  const [label, tone] = STYLES[entry.kind] || STYLES.notice;
  // Pro reads like a page: your lines and the replies flush left, and only
  // a notice, an error or an inbox line wears a two-cell mark.
  const flush = gutter === "narrow" && (entry.kind === "typed" || entry.kind === "assistant");
  const typed = gutter === "narrow" && entry.kind === "typed" && useColor;
  const prefix = flush ? "" : gutter === "narrow" ? `${label.slice(0, 1)} ` : `${label.padEnd(4)} `;
  const continuation = " ".repeat(prefix.length);
  // An inbox line leads with who sent it — `↓ host:name · text` — so the
  // sender is read before the request, the way the model reads the stamp.
  const bodyTone = BODY_TONES[entry.kind] || "text";
  const text = cleanText(entry.kind === "inbox" && entry.from ? `${entry.from} · ${entry.text}` : entry.kind === "assistant" ? shapeReply(entry.text, entry.detail || DETAIL, entry.pulse || 0) : entry.text)
    .replace(/[\t ]+$/gm, "").replace(/^\n+|\n+$/g, "");
  if (entry.kind === "typed" && entry.wave !== undefined && useColor) {
    // The shimmer: the words in the page's ink with a spark of the prompt's
    // pink, three letters wide, travelling through them one step per frame —
    // alive, but quiet enough to sit on any ground Slab gives the window.
    const bubble = TYPED_STYLE === 'bubble';
    const sparkInk = rgb => bubble ? exact(readableRGB(rgb,truecolor?TYPED_TINT.bg:terminalRGB(TYPED_TINT.bg),{truecolor})) : fg(rgb);
    const spark = [sparkInk(palette.prompt), sparkInk(palette.highlight), sparkInk(palette.prompt)];
    const hues = { length: 1 };
    let at = 0;
    const total = Array.from(text).length + 3;
    const head = entry.wave % Math.max(1, total);
    const inkFor = () => { const d = at - head; at += 1; return d >= -2 && d <= 0 ? spark[d + 2] : bubble ? sparkInk(TYPED_TINT.ink) : color.text; };
    const inner = Math.max(1, width - prefix.length - (TYPED_STYLE === "lines" ? 0 : TYPED_STYLE === "bubble" ? 2 : 4));
    const painted = wrapText(text, inner).map((line) => Array.from(line).map((ch) => `${TYPED_STYLE === "bubble" ? bg(TYPED_TINT.bg) : ""}${inkFor()}${ch}`).join(""));
    return TYPED_STYLE === "bubble" ? cloudRows(painted, width - prefix.length, TYPED_TINT) : TYPED_STYLE === "outline" ? outlineRows(painted, width - prefix.length, true) : painted.map((row) => `${row}${color.reset}${color.ground}`);
  }
  const rows=[],parts=text.split(/(^[ \t]*```[^\n]*$)/m);
  let fenced=false;
  for(const part of parts){
    if(/^[ \t]*```/.test(part)){
      fenced=!fenced;
      rows.push(paint(useColor,"muted",part.trim()));continue;
    }
    // Code, and what a command printed, stand on their own ground — a darker
    // cell behind every row, the syntax colours on top — so a block reads as
    // a block and not as more prose.
    const codeGround=useColor&&(fenced||entry.kind==='command'||entry.kind==='change');
    const onGround=(line)=>codeGround?`${codeBackground()}${fit(line,Math.max(1,width-prefix.length))}\x1b[49m`:line;
    if(!fenced&&entry.kind==='assistant'&&part.includes('|')&&splitTables(part).some(p=>p.table)){
      const room=Math.max(1,width-prefix.length);
      for(const piece of splitTables(part.replace(/^\n|\n$/g,'')))rows.push(...(piece.table?tableRows(piece.text,room,useColor):outputRows(piece.text,room,useColor,bodyTone,false,true,null,identity)));
      continue;
    }
    if(!fenced){rows.push(...outputRows(part.replace(/^\n|\n$/g,''),Math.max(1,width-prefix.length-(typed?(TYPED_STYLE==='bubble'?2:TYPED_STYLE==='outline'?4:0):0)),useColor,bodyTone,entry.kind==='command'||entry.kind==='change',entry.kind==='assistant',typed&&TYPED_STYLE==='bubble'?(r,v)=>cloudInk(r,v,TYPED_TINT):null,identity).map(onGround));continue;}
    const code=part.replace(/^\n|\n$/g,''),spans=syntaxSpans(code);
    let offset=0;
    for(const line of code.split("\n")){
      let start=offset,used=0;
      for(const ch of line){
        const w=charWidth(ch);
        if(used+w>Math.max(1,width-5)&&used){rows.push(onGround(syntaxLine(code,spans,start,offset,(tone,value)=>useColor?codePaint(tone,value):value)));start=offset;used=0;}
        offset+=ch.length;used+=w;
      }
      // Code still arriving ends in a block that blinks on the shared clock.
      const caret=entry.caret&&part===parts[parts.length-1]&&offset+1>=code.length?(entry.caret===1?codePaint("prompt","▌"):codePaint("text"," ")):"";
      rows.push(onGround(syntaxLine(code,spans,start,offset,(tone,value)=>useColor?codePaint(tone,value):value)+(useColor?caret:"")));offset++;
    }
  }
  // A typed line in pro is set the way the layout says: outlined, bubbled,
  // or plain on the page.
  if (typed) return TYPED_STYLE === "bubble" ? cloudRows(rows, width, TYPED_TINT) : TYPED_STYLE === "outline" ? outlineRows(rows, width) : rows;
  if(entry.kind === "notice" && /^Desktop (thread restored|restart|update)/.test(text)) return rows.map(line=>" ".repeat(Math.max(0,Math.floor((width-textWidth(line))/2)))+line);
  const lead=(line,index)=>`${paint(useColor,tone,index===0?prefix:continuation)}${line}`;
  // A reply too tall for the window shows its first page and says what is folded.
  if(entry.fold&&entry.kind==='assistant'&&rows.length>entry.fold)
    return [...rows.slice(0,entry.fold).map(lead),`${continuation}${paint(useColor,'muted',clipText(`▸ ${rows.length-entry.fold} more lines · /more · /fit rewrites it shorter`,Math.max(8,width-prefix.length)))}`];
  return rows.map(lead);
}

function statusTone(status) {
  if (status === "ready") return "status";
  if (status === "working" || status === "interrupting" || status === "starting") return "prompt";
  if (status === "approval" || status === "question") return "highlight";
  if (status === "failed" || status === "offline") return "error";
  return "soft";
}

// The entrance. Opening a session means waiting on the engine bridge — the
// handshake is most of a second — so the little guy walks in across that wait
// rather than adding one of his own. When the bridge answers, the interface
// replaces this frame mid-stride, which is the right time for him to stop.
export function renderBoot(elapsed = 0, columns = 80, rows = 24, useColor = true) {
  const width = Math.max(32, columns);
  const height = Math.max(10, rows);
  const ground = useColor ? color.ground : "";
  const reset = useColor ? color.reset : "";

  const { lines: sprite, x } = mascotAt(elapsed);
  const title = "aesel";
  // He walks along a baseline under the title, indented to the same margin the
  // interface uses so the two frames agree about where the left edge is.
  const floor = Math.floor(height / 2);
  const top = floor - MASCOT_HEIGHT;

  const rows_ = [];
  for (let row = 0; row < height; row += 1) {
    if (row === top - 2) {
      const pad = Math.max(1, Math.floor((width - textWidth(title)) / 2));
      rows_.push(`${" ".repeat(pad)}${paint(useColor, "bold text", title)}`);
      continue;
    }
    if (row === top - 1) {
      const label = "connecting";
      const pad = Math.max(1, Math.floor((width - textWidth(label)) / 2));
      rows_.push(`${" ".repeat(pad)}${paint(useColor, "muted", label)}`);
      continue;
    }
    const band = row - top;
    if (band >= 0 && band < MASCOT_HEIGHT) {
      // Clip on the left: he starts outside the frame and walks in, so early
      // frames show only his trailing edge.
      const glyphs = Array.from(sprite[band]);
      let line = "";
      for (let index = 0; index < glyphs.length; index += 1) {
        const column = x + index;
        if (column < 0) continue;
        if (line === "") line = " ".repeat(column + 1);
        line += glyphs[index];
      }
      rows_.push(paint(useColor, band === 0 ? "handle" : "soft", line));
      continue;
    }
    rows_.push("");
  }

  return rows_
    .slice(0, height)
    .map((line) => `${ground}${fit(line, width)}${reset}`)
    .join("\n");
}

// The only gate before the interface. There are exactly two starts, passed by
// the genre catalog, and each gets one visible label. The active route is
// readable from its arrow and colour rather than a second explanatory line.
export function renderGenrePicker(choices, selected = 0, columns = 80, rows = 24, useColor = true) {
  const width = Math.max(32, columns);
  const height = Math.max(10, rows);
  const ground = useColor ? color.ground : "";
  const reset = useColor ? color.reset : "";
  const labels = Array.from(choices || [], (choice) => cleanText(choice));
  const start = Math.max(3, Math.floor(height / 2) - 3);
  const lines = Array.from({ length: height }, () => "");

  const centred = (text, tone) => {
    const clipped = clipText(text, Math.max(1, width - 4));
    const pad = Math.max(1, Math.floor((width - textWidth(clipped)) / 2));
    return `${" ".repeat(pad)}${paint(useColor, tone, clipped)}`;
  };

  lines[start - 2] = centred("AESTHETIC CODE", "bold text");
  lines[start] = centred("CHOOSE A GENRE", "muted");
  labels.forEach((label, index) => {
    const active = index === selected;
    lines[start + 2 + index] = centred(`${active ? "›" : " "} ${label}`, active ? "prompt bold" : "soft");
  });
  lines[height - 2] = centred("↑↓ choose · enter", "muted");

  return lines
    .map((line) => `${ground}${fit(line, width)}${reset}`)
    .join("\n");
}

// The gauge row: everything happening on the far side of the QR code — how many
// people are at the piece, and what their browsers are painting — and, last, the
// running electricity estimate for the session. Parts fall off
// the right as the window narrows, worst news first — a blank frame outranks a
// viewer count, because it is the one thing here that means something is wrong.
//
// Nothing is printed for a fact that has not been established. `here` is null
// until the session server answers, and a null is "not known", not zero — see
// `audience.mjs`. The same goes for the frame.
export function audienceReadout(state, room = 80, useColor = true) {
  const here = state?.here;
  const frame = state?.frame;
  const parts = [];

  // A flat frame is what a piece looks like when it fails without throwing,
  // which is exactly the failure nothing else in the interface can see.
  if (frame?.blank)
    parts.push({
      text: frame.color ? `blank ${frame.color.join(",")}` : "blank",
      tone: "error",
    });

  if (Number.isFinite(here))
    // Green only when somebody is actually there, so the eye can find it
    // without reading it.
    parts.push({ text: `${here} here`, tone: here > 0 ? "status" : "muted" });

  if (Number.isFinite(here) && state.peak > here)
    parts.push({ text: `${state.peak} peak`, tone: "muted" });
  if (frame && !frame.blank && frame.colors > 0)
    parts.push({ text: `${frame.colors} colors`, tone: "muted" });
  if (Number.isFinite(state?.online))
    parts.push({ text: `${state.online} on AC`, tone: "muted" });
  // Last, so it is the first thing the row gives up when the window narrows: a
  // running estimate is the least urgent number here. The tilde is load-bearing
  // — see energy.mjs on why this is an estimate and can only be one.
  if (state?.energy > 0)
    parts.push({ text: `~${formatJoules(state.energy)}`, tone: "muted" });

  if (parts.length === 0) return { plain: "", painted: "" };

  // Drop from the right until it fits, rather than clipping mid-number.
  while (parts.length > 1 && textWidth(parts.map((p) => p.text).join(" \u00b7 ")) > room)
    parts.pop();
  const plain = parts.map((p) => p.text).join(" \u00b7 ");
  if (textWidth(plain) > room) return { plain: "", painted: "" };

  const separator = paint(useColor, "muted", " \u00b7 ");
  return {
    plain,
    painted: parts.map((p) => paint(useColor, p.tone, p.text)).join(separator),
  };
}

// Shared geometry for painting and mouse hit testing, in terminal cells.
export function modelControls(state, columns) {
  const p=state.settings||state.providerSettings;
  if(!p)return [];
  const apply=state.settings?8:0;
  const size=Math.max(6,Math.floor((columns-2-apply)/3));
  const values=[p.backend==='ac'?'AC hosted':`BYO ${p.backend}`,p.model||'CLI default',p.effort||'default'];
  return ['Provider','Model','Effort',...(state.settings?['Apply']:[])].map((label,i)=>({
    action:`settings:${i}`,x:2+i*size,width:i===3?apply:size,
    text:clipText(i===3?'Apply ✓':`${label} ${values[i]} ▾`,i===3?apply-1:size-1),
    tone:['handle','soft','highlight','status'][i],selected:state.settings?.row===i,
  }));
}
// The drawer reads like a crate of records: the row under the cursor sits at
// the top of the window and the rest of the list runs down below it, so on
// opening — where the cursor starts on the current choice — the selected
// model is the first thing you see. Drawing and hit testing share this.
function drawerWindow(p,rows) {
  const options=drawerOptions(p),index=p.index??drawerIndex(p);
  const count=Math.min(6,Math.max(1,rows-8),options.length);
  const start=Math.max(0,Math.min(index,options.length-count));
  return {options,index,count,start};
}
function drawerRows(state,columns,rows,useColor) {
  const p=state.settings;if(!p)return [];
  const {options,index,count,start}=drawerWindow(p,rows);
  const width=columns-2;
  const title=['Provider','Model','Effort','Apply settings'][p.row];
  // How much of the crate is out of sight, above and below.
  const above=start,below=options.length-start-count;
  const more=[above?`↑ ${above}`:'',below?`↓ ${below} more`:''].filter(Boolean).join(' · ');
  const tail=more?` ${more} `:' ';
  const heading=paint(useColor,'muted','─ ')+paint(useColor,'handle bold',title)+paint(useColor,'muted',tail+'─'.repeat(Math.max(0,width-title.length-2-textWidth(tail))));
  return [heading,...options.slice(start,start+count).map((option,i)=>{
    const selected=start+i===index;
    const value=[p.backend,p.model,p.effort,'apply'][p.row];
    const text=clipText(`${selected?'›':' '} ${option.id===value?'●':'○'} ${option.label}`,width);
    const tone = selected ? 'block bold' : ['handle','soft','highlight','status'][p.row];
    const label = useColor && p.row === 1 && text.endsWith(option.label)
      ? text.slice(0, -option.label.length) + modelInk(option.label, selected ? palette.block : pageBackground, selected ? color.block : "\x1b[49m" + color.ground + color.soft)
      : text;
    return paint(useColor,tone,label + ' '.repeat(Math.max(0,width-text.length)));
  })];
}

export function frameLayout(state, rows = 24) {
  const height = Math.max(10, rows);
  const trayRows = 4;
  return {rows:height, trayStartRow:height-trayRows, trayRows};
}

function frameHeader(state, width, useColor) {
  const mode = state.mode === "local" ? "LOCAL" : "REMOTE";
  const status = String(state.status || "ready").toUpperCase();
  const right = `${paint(useColor, state.mode === "local" ? "status" : "highlight", mode)} · ${paint(useColor, statusTone(state.status), status)}`;
  const rightWidth = textWidth(`${mode} · ${status}`);

  // No gutter any more. Slab's corner overlays — the prompt rock, the piece
  // preview — all park along the top of the window, and the header used to
  // reserve sixteen columns so it could sit beside the rock. It no longer sits
  // up there to be sat beside: everything the interface says about itself has
  // moved to the bottom, and the top is scrollback, which is the one thing that
  // can be covered without costing anything. Old lines are already read.
  const rockGutter = 0;
  const room = Math.max(0, width - 3 - rightWidth - rockGutter);
  const title = TITLE;
  let account = state.account || "not signed in";
  // A signed-in piece reads the way the desktop titles it: the route, handle
  // and slug as one name, and the version beside it rather than inside it.
  // The file in focus takes the piece's place while it is on the card.
  const focus = state.media ? `${state.media.glyph} ${clipText(state.media.name, 32)}` : "";
  const routed = !focus && state.medium === "piece" && account.startsWith("@") && state.piece;
  const version = state.pieceVersion && !focus ? `v${state.pieceVersion}` : "";
  let piece = focus || (!state.piece ? "" : routed
    ? `/${clipText(state.piece.replace(/\.[a-z0-9]+$/, ""), 24)}`
    : `${clipText(state.piece, 24)}${version ? ` ${version}` : ""}`);
  let tag = routed ? version : "";
  // Short of room, the handle gives way to a file in focus, and a piece gives way to the handle.
  if (focus && textWidth(`${title}  ${account}  ${piece}`) > room) account = "";
  if (textWidth(`${title}  ${account}${routed ? "" : "  "}${piece}  ${tag}`) > room) { piece = focus ? clipText(focus, Math.max(4, room - textWidth(title) - 2)) : ""; tag = ""; }
  if (textWidth(`${title}  ${account}`) > room) account = "";
  const routedNow = routed && account && piece;
  const leftPlain = clipText(
    `${title}${account ? `  ${account}` : ""}${piece ? `${routedNow ? "" : "  "}${piece}` : ""}${tag && routedNow ? `  ${tag}` : ""}`,
    room,
  );
  const titleInk=text=>paintTitle(text,useColor,state.hover==='about');
  const left =
    leftPlain === title || (!account && !focus)
      ? titleInk(leftPlain)
      : !account
      ? `${titleInk(title)}  ${paint(useColor, "soft", piece)}`
      : `${titleInk(title)}  ` +
        `${account.startsWith("@") ? coloredHandle(account,state.handleColors,useColor,state.hover === "profile") : paint(useColor,"muted",account)}` +
        (routedNow
          ? `${paint(useColor, "highlight", piece)}${tag ? `  ${paint(useColor, "highlight", tag)}` : ""}`
          : `${piece ? `  ${paint(useColor, "soft", piece)}` : ""}`);
  const gap = " ".repeat(
    Math.max(1, width - 2 - textWidth(leftPlain) - rightWidth - rockGutter),
  );
  const header = ` ${left}${gap}${right}${" ".repeat(rockGutter)} `;
  // The workspace path and the audience share a row: the path is reference the
  // eye skips after the first second, and the count is the one number in the
  // interface that changes because of somebody else.
  const audience = audienceReadout(
    { ...state.audience, frame: state.health?.frame, energy: state.energy?.joules },
    Math.max(0, width - 4 - textWidth(tildePath(state.workspace || "workspace"))),
    useColor,
  );
  const workspace = clipText(
    tildePath(state.workspace || "workspace"),
    Math.max(8, width - 2 - (audience.plain ? textWidth(audience.plain) + 2 : 0)),
  );
  const pathLine = audience.plain
    ? ` ${paint(useColor, "muted", workspace)}` +
      " ".repeat(Math.max(1, width - 2 - textWidth(workspace) - textWidth(audience.plain))) +
      `${audience.painted} `
    : paint(useColor, "muted", ` ${workspace}`);
  return {header, pathLine};
}

const tildePath = (path) => path === homedir() || path.startsWith(`${homedir()}/`) ? `~${path.slice(homedir().length)}` : path;

// One cell of the silhouette: four pixels, top-left, top-right, bottom-left,
// bottom-right, each an ink or clear. A cell carries at most two inks: the
// glyph's, and, when no pixel is clear, a second as its background. The eye
// is the glyph drawn on fur, so wherever the glyph falls short, fur shows.
// A solid block glyph leaves hairline seams; on its own ink they vanish.
function quadrantCell(pixels, useColor) {
  const { glyph, ink, under } = cellOf(pixels, useColor);
  if (!useColor) return glyph;
  // Every cell sets its own background, or a solid cell's ink runs on.
  if (!ink) return `\x1b[49m${color.ground} `;
  return `${under ? bg(keyRGB(under)) : `\x1b[49m${color.ground}`}${exact(keyRGB(ink))}${glyph}`;
}

// The top of every thread: the donkey, and beside him the harness, model
// and folder. He scrolls away with the history, like a letterhead.
// Each thing on it is a place to click, the way the handle on the status line
// is: the donkey and the name open Aesel's home page, the model opens the
// model settings, the folder opens in the file manager. `zones` says where
// each sits on its own row, in columns from the row's first cell.
// Source files hard-wrap at 80; a window of another width needs the lines
// joined back into paragraphs and list items first. Fences, tables, headings
// and quotes are left as written.
function unwrapParagraphs(source) {
  const out = [];
  let fenced = false;
  for (const line of source.split("\n")) {
    if (/^\s*```/.test(line)) { fenced = !fenced; out.push(line); continue; }
    const prev = out[out.length - 1];
    const block = fenced || !line.trim() || /^\s{0,3}(#{1,6}\s|>|\|)|^\s*(?:[-*+]|\d{1,3}[.)])\s/.test(line);
    const open = prev !== undefined && prev.trim() && !/^\s{0,3}(#{1,6}\s|>|\|)/.test(prev) && !prev.includes("```");
    if (!block && open) out[out.length - 1] = `${prev.replace(/\s+$/, "")} ${line.trim()}`;
    else out.push(line);
  }
  return out.join("\n");
}

// The score as a front page: the first heading is the masthead and the first
// paragraph under it is the summary. The rest of the score stays in the file.
// A summary that does not fit the room is left out, never cut short.
function newspaperRows(source, width, room, useColor) {
  const lines = source.split("\n");
  const first = lines.findIndex((line) => /^\s{0,3}#\s+\S/.test(line));
  const title = first >= 0 ? lines[first].replace(/^\s{0,3}#\s+/, "").trim() : "";
  const rest = unwrapParagraphs((first >= 0 ? lines.slice(first + 1) : lines).join("\n"));
  const summary = rest.split(/\n\s*\n/).map((part) => part.trim()).find((part) => part && !/^#{1,6}\s/.test(part)) || "";
  const head = title ? [paint(useColor, "highlight bold", clipText(title.toUpperCase(), width - 1)), paint(useColor, "muted", "═".repeat(Math.max(1, width - 1)))] : [];
  const rows = summary ? outputRows(summary, Math.max(8, width - 1), useColor, "muted", false, true) : [];
  if (head.length + rows.length > room) return [];
  return [...head, ...rows];
}

// Entries that end the fresh thread: anything said by either side.
function scoreEnds(entry) { return entry.kind === "user" || entry.kind === "assistant"; }

// The masthead (masthead.mjs: aesel.app's name and slogan) in its own inks,
// made readable on whatever ground the page has.
function mastheadInk(name) {
  const rgb = INKS[name] || palette.text;
  return followsSlab ? pageInk(rgb) : exact(readableRGB(rgb, palette.background, {truecolor}));
}

// The letterhead donkey's mood (mascot.mjs): asleep while nothing is asked of
// him, thinking once a prompt is sent, and the set on once work comes back:
// a tool running, or the reply arriving.
export function letterheadMood(state) {
  if (!state.busy) return "sleep";
  const turn = state.turnActivity;
  const last = state.entries?.at(-1);
  return turn?.feed?.length || turn?.tools?.size || (last?.kind === "assistant" && last.text) ? "tv" : "think";
}

function buildLabel(state, width) {
  if (!state.buildCommit) return "";
  const age = ago(state.buildUpdatedAt);
  const label = `${state.buildCommit} · updated ${age}`;
  return age && label.length <= width ? label : state.buildCommit;
}

function paintBuild(label, state, useColor) {
  if (!state.buildCommit || !label.startsWith(state.buildCommit)) return paint(useColor, "muted", label);
  return paint(useColor, "highlight", state.buildCommit) + paint(useColor, "muted", label.slice(state.buildCommit.length));
}

function introRows(state, width, useColor) {
  const masthead = state.masthead || MASTHEAD;
  const { slogan, ink } = masthead;
  const mood = letterheadMood(state);
  // At rest, one terminal cell changes every 2.4 seconds. During a turn the
  // same cell follows the donkey: 5 while thinking, S once work comes back.
  const idleGlyph = "5S"[Math.floor(Math.max(0, state.letterheadMs || 0) / 2400) % 2];
  const glyph = mood === "sleep" ? idleGlyph : mood === "think" ? "5" : "S";
  const title = wordmark(masthead, glyph);
  const room = Math.max(8, width - TILE[0].length - 3);
  const version = state.aeselVersion ? `v${state.aeselVersion}` : "";
  const tone = (inkName, text) => useColor ? mastheadInk(inkName) + text : text;
  // The sparkle, the name, the subtitle and the version read as one sign:
  // `✦ AE5EL · Terminal User Interface · v0.8.102`. Short of room the sign
  // shortens the way a shop's does — the subtitle to its initials, the dots to
  // spaces, and the version last of all — rather than being cut mid-word.
  const avail = Math.max(0, width - TILE[0].length / 2 - 3);
  const head = `${TITLE_MARK} ${title}`;
  const spelled = masthead.spelled?.sup;
  const full = Boolean(spelled) && spelled.length <= avail - textWidth(head) - 2 * TITLE_DOT.length - version.length;
  const label = subtitle(masthead, tone, full ? Infinity : 0);
  const sep = paint(useColor, "muted", full ? TITLE_DOT : " ");
  const used = textWidth(head) + (full ? TITLE_DOT.length : 1) + textWidth(cleanText(label));
  const tail = version && used + (full ? TITLE_DOT.length : 1) + version.length <= avail ? sep + paint(useColor, "muted", version) : "";
  const name = `${tone("pink", TITLE_MARK)} ${useColor ? `${mastheadInk(ink.title)}\x1b[1m${title}\x1b[22m` : title}${useColor ? color.reset + color.ground : ""}${sep}${label}${useColor ? color.reset + color.ground : ""}`;
  // The slogan's asterisk in pink, as aesel.app draws it.
  const line = clipText(slogan, room);
  const lede = useColor ? line.replace("*", `${mastheadInk("pink")}*${color.text}`) : line;
  const facts = [
    { name: "aesel", text: name + tail },
    // The slogan's asterisk is a place to click: it opens the fine print.
    { name: (state.masthead || MASTHEAD).asterisk ? "asterisk" : "aesel", text: paint(useColor, "text", lede) },
    // The engine, the model and the folder are on the status line already.
  ];
  const tileWidth = TILE[0].length / 2;
  const rows = [];
  const zones = [];
  // He moves on the letterhead's own clock (tui.mjs ticks it while he is in
  // view), in the mood the session is in. Before its first tick he stands at
  // rest, so the first frame is the same every time; his mood shows a tick later.
  const tile = state.letterheadMs == null ? TILE : tilePixels(state.letterheadMs, mood);
  const thought = state.letterheadMs == null ? null : tileThought(state.letterheadMs, mood);
  for (let y = 0; y < tile.length; y += 2) {
    let row = "";
    for (let x = 0; x < tile[y].length; x += 2) {
      const said = y === 0 && thought && thought[x / 2 - 9];
      row += said ? (useColor ? `\x1b[49m${color.ground}${color.muted || ""}${said}` : said) : quadrantCell([tile[y][x], tile[y][x + 1], tile[y + 1][x], tile[y + 1][x + 1]], useColor);
    }
    const fact = width > tileWidth + 12 && facts[y / 2 - 1];
    zones.push([{ name: "aesel", x: 0, width: tileWidth }, ...(fact && cleanText(fact.text) ? [{ name: fact.name, x: tileWidth + 2, width: textWidth(cleanText(fact.text)) }] : [])]);
    rows.push(row + (useColor ? color.reset + color.ground : "") + (fact ? `  ${fact.text}` : ""));
  }
  return { rows: [...rows, ""], zones };
}

// Where the letterhead's clickable parts landed on screen this frame, if any
// of it is in view: one entry per visible donkey row, in terminal columns and
// rows (1-based, like the mouse reports them).
function placeLetterhead(state, intro, start, pad) {
  state.letterhead = [];
  if (!intro) return;
  intro.zones.forEach((zones, index) => {
    const row = pad + (index - start) + 1;
    if (index < start || row < 1) return;
    for (const zone of zones) state.letterhead.push({ name: zone.name, y: row, x: zone.x + 2, width: zone.width });
  });
}

function letterheadAction(state, x, y) {
  const hit = (state.letterhead || []).find((zone) => zone.y === y && x >= zone.x && x < zone.x + zone.width);
  return hit ? hit.name : "";
}

// How long until the free allowance comes back: the next UTC midnight.
export function allowanceReset(nowMs = Date.now()) {
  const next = new Date(nowMs);
  next.setUTCHours(24, 0, 0, 0);
  const minutes = Math.max(1, Math.ceil((next.getTime() - nowMs) / 60000));
  return minutes >= 60 ? `${Math.floor(minutes / 60)} h ${minutes % 60} m` : `${minutes} m`;
}

function walletPauseRows(width, height, elapsed, useColor, choices, nowMs, hits, rowOffset) {
  const pulse = elapsed < 3600 && Math.floor(elapsed / 600) % 2 === 0;
  const spark = pulse ? "*" : ".";
  const art = [
    "       .---.   .---.       ",
    "    .-'  _  )-(  _  '-.    ",
    "  .'  .-' ) | ( '-.   '.   ",
    " / .-'  _/  |  \\_  '-.  \\ ",
    `( (  ${spark} (   / \\   ) ${spark}  ) )`,
    " \\ '-.  ) (   ) (  .-' / ",
    "  '.__)  .-| |-.  (__.'  ",
    "      '---'| |'---'      ",
    "            \\_)          ",
  ];
  const hint = width >= 44 ? "Click to top up  ·  Ctrl-C to stop" : "Click to top up · Ctrl-C stop";
  // The ways on, numbered, as one left-aligned block; and when the free
  // allowance comes back, which is the way on that costs nothing.
  const reset = `Today's free allowance comes back in ${allowanceReset(nowMs)} (midnight UTC).`;
  const ways = choices.map((label, i) => `${i + 1}  ${label}`);
  const block = Math.max(0, ...ways.map(line => line.length));
  const offered = ways.length && height >= ways.length + 6 ? ["", ...ways.map(line => line.padEnd(block)), ""] : [];
  const words = [ "OUT OF BRAINCELLS", ...(width >= reset.length + 2 && height >= 4 ? [reset] : []), ...offered, hint];
  const brain = height >= art.length + words.length + 1 ? art : [" .--. .--. ", `( (${spark})|(${spark}) )`, " '--'|'--' ", "     \\_)   "];
  const lines = [...(height >= brain.length + words.length ? brain : []), ...words];
  const top = Math.max(0, Math.floor((height - lines.length) / 2));
  return Array.from({length:height}, (_, y) => {
    const line = lines[y - top] || "";
    const pad = " ".repeat(Math.max(0, Math.floor((width - line.length) / 2)));
    if (line === "OUT OF BRAINCELLS" || line === hint || (choices[0] && line.trimEnd() === ways[0])) {
      hits.push({y: rowOffset + y + 1, left: pad.length + 1, right: Math.min(width, pad.length + line.trimEnd().length)});
    }
    return pad + paint(useColor, pulse ? "you bold" : "soft", line);
  });
}

function eggLabel(state, useColor = false) {
  if (!state.eggName || (state.approval && !state.chat?.open)) return "";
  const name = state.threadCode || state.eggName;
  const sigil = state.threadCode ? "&" : "";
  const hover = state.hover === "session-id";
  return "🥚 " + paint(useColor, hover ? "block bold" : "highlight bold", sigil)
    + coloredHandle(name, null, useColor, hover);
}

// The rooms are Laer, on the way in and once inside; inside, the name is lit.
const messagesLabel = "💬 Laer-Klokken";
const mailLabel = "📬 Mail";
const mailAndChat = [[mailLabel, messagesLabel], [mailLabel, "💬 Laer"], ["📬", "💬"]];
const chatLine = value => cleanText(value).replace(/[\n\u0080-\u009f]/g, " ");
const rightLabel = (value, width) => " ".repeat(Math.max(0, width - 1 - textWidth(value))) + value;

// Pro has a status bar, so the way into the rooms lives there; the other
// layouts keep it under the egg.
const messagesOnStatus = state => !!(proLayout(state) && state.chat && !state.chat.open && state.eggName && !state.settings && !state.about && !state.dropdown && !state.approval);

function messageButtons(state, start, end, useColor) {
  const choices = state.approval ? [["", messagesLabel], ["", "💬 Laer"], ["", "💬"]] : mailAndChat;
  const labels = choices.find(pair => textWidth(pair.filter(Boolean).join("  ")) <= end - start);
  if (!labels) return null;
  const [mail, chat] = labels;
  const chatX = end - textWidth(chat);
  const spans = [{ name: "messages", x: chatX, width: textWidth(chat) }];
  let line = paint(useColor, state.hover === "messages" || state.chat?.open ? "block bold" : "highlight", chat);
  if (mail) {
    spans.unshift({ name: "amail", x: chatX - 2 - textWidth(mail), width: textWidth(mail) });
    line = paint(useColor, state.hover === "amail" ? "block bold" : "highlight", mail) + "  " + line;
  }
  return { line, spans };
}

function roomTabs(chat) {
  let x = 1;
  return Object.entries(chatRooms).map(([room, name]) => {
    const label = room === chat.room ? `[${name}]` : name;
    const tab = { room, label, x };
    x += label.length + 1;
    return tab;
  });
}

// A picture in a room is a few rows of half blocks, never wider than this.
const PICTURE_ROWS = 6, PICTURE_CELLS = 32, PICTURES_PER_MESSAGE = 2;
const LINK_TONE = { handle: "handle", prompt: "prompt", painting: "highlight", kidlisp: "highlight", clock: "highlight", tape: "highlight" };

// One message as rows: its text with every hotlink underlined and addressed,
// then its pictures. Each row carries where its links are, for the mouse.
function chatMessageRows(message, width, useColor, chat) {
  const media = chat.media;
  const sender = chatLine(message.from || "anon");
  const count = message.count > 0 ? ` ×${Number(message.count) + 1}` : "";
  let body = chatLine(message.text);
  // A televised message carries a walk-back link to its broadcast.
  if (/^https:\/\//.test(message.link || "") && !body.includes(message.link)) body += ` ${message.link}`;
  const lead = sender.length + 2;
  const text = `${sender}  ${body}${count}`;
  const links = hotlinks(body).map(link => ({ ...link, start: link.start + lead, end: link.end + lead }));
  if (/^@[a-z0-9]/i.test(sender)) links.unshift({ start: 0, end: sender.length, type: "handle", text: sender, url: `https://aesthetic.computer/${sender}` });
  const spans = links.map(link => ({ ...link, tone: LINK_TONE[link.type] || "soft" }));
  const rows = [];
  let cursor = 0;
  for (const line of wrapText(text, width - 2)) {
    const start = Math.max(cursor, text.indexOf(line, cursor));
    cursor = start + line.length;
    const painted = syntaxLine(text, spans, start, cursor, (role, value, span) => {
      if (!span) return value;
      // A handle in the colours its owner chose, once known (HandleColorBook); the character palette meanwhile.
      // Like the web chat: the colours they chose when those fit the handle, else one solid handle colour, never the letter palette.
      const chosen = span.type === "handle" ? chat.colors?.saved(span.text) : null;
      const fits = Array.isArray(chosen) && chosen.length === Array.from(span.text).length;
      const inked = useColor && span.type === "handle" && fits ? handleInk(span.text, value, handleCharacterColors(span.text, chosen)) : paint(useColor, span.type === "handle" ? "handle" : role, value);
      return useColor ? `\x1b]8;;${preferApp(span.url)}\x07\x1b[4m${inked}\x1b[24m\x1b]8;;\x07` : inked;
    });
    const hits = spans.filter(span => span.start < cursor && span.end > start).map(span => {
      const from = Math.max(start, span.start), to = Math.min(cursor, span.end);
      const left = 2 + textWidth(text.slice(start, from));
      return { left, right: left + textWidth(text.slice(from, to)) - 1, url: span.url };
    });
    rows.push({ text: " " + painted, hits });
  }
  if (useColor && media) {
    const pictures = [...new Set(links.filter(link => link.media).map(link => link.media))].slice(0, PICTURES_PER_MESSAGE);
    for (const picture of pictures) {
      const url = links.find(link => link.media === picture).url;
      const drawn = media.rows(picture, Math.min(width - 4, PICTURE_CELLS), PICTURE_ROWS);
      for (const row of drawn || []) rows.push({ text: "  " + row, hits: [{ left: 3, right: 2 + textWidth(row), url }] });
    }
  }
  return rows;
}

// A room changes nothing at the bottom of the page: the typing line and the
// status bar stay where the session has them, with the same facts. The room's
// own word (a notice, how to post) joins the bar ahead of the activity.
export function chatShape(state) {
  const layout = state.layout || {};
  const listed = layout.status || ["handle", "workspace", "media", "model", "activity"];
  const status = listed.includes("chat") ? listed
    : listed.includes("activity") ? listed.flatMap((name) => name === "activity" ? ["chat", name] : [name]) : [...listed, "chat"];
  const bottom = layout.bottom?.includes("bar") && layout.bottom.includes("status") ? layout.bottom : ["gap", "bar", "gap", "status"];
  return { ...layout, bottom, status, bar: layout.bar || [95, 70, 135], separator: layout.separator ?? " · " };
}

// What the status bar says for the room: a notice, the link under the mouse,
// or how to post. Nothing when there is nothing to say.
function chatStatus(state) {
  const hovered = state.hover?.startsWith("open:") ? state.hover.slice(5) : "";
  return state.chat.notice || (hovered ? `Open ${hovered} · click` : "") || (state.approval ? "Esc to review the Aesel approval." : "") || (state.account?.startsWith("@") ? "" : "Sign in with /login to post.");
}

function networkChatFrame(state, width, height, useColor) {
  const chat = state.chat;
  const shape = chatShape(state);
  const history = [];
  const available = height - 2 - shape.bottom.length;
  for (let i = chat.messages.length - 1 - chat.scroll; i >= 0 && history.length < available; i--) {
    history.unshift(...chatMessageRows(chat.messages[i], width, useColor, chat));
  }
  if (!history.length && chat.ready) history.push({ text: " No messages yet.", hits: [] });
  const feed = history.slice(-available);
  while (feed.length < available) feed.unshift({ text: "", hits: [] });
  // The feed starts on the third row, under the egg and the tabs. The room's
  // name, 💬 Laer, sits on the status bar and closes the room when pressed.
  state.chatHits = feed.flatMap((row, index) => row.hits.map(hit => ({ ...hit, y: 3 + index })));
  state.letterhead = [];

  // The typing line, drawn the way the session's own bar is: the words from
  // the first cell, scrolled to keep the cursor in view, the terminal's cursor
  // standing where the frame says. Empty, it says what the keys do.
  const barBg = useColor ? followsSlab ? color.ground : bg(shape.bar) : "";
  const ink = (rgb) => (useColor ? fg(rgb) : "");
  const chars = Array.from(chat.draft);
  const cursor = Math.max(0, Math.min(chat.cursor ?? chars.length, chars.length));
  const room = Math.max(1, width - 2);
  const start = Math.max(0, cursor - room + 1);
  const shown = chars.slice(start, start + room);
  const at = cursor - start;
  const hints = [`Message ${chatRooms[chat.room]} · Enter send · Tab room · ↑↓ scroll · Esc back`, `Message ${chatRooms[chat.room]} · Tab room · Esc back`, `Message ${chatRooms[chat.room]}`];
  const hint = hints.find(text => textWidth(text) <= width - 1) || hints.at(-1);
  // A painted block, not the terminal cursor: hiding and showing that one on every frame is what flickered.
  const block = ch => `[7m${ch}[27m`;
  const inner = chars.length ? `${start > 0 ? "‹" : ""}${shown.slice(0, at).join("")}${block(shown[at] ?? " ")}${shown.slice(at + 1).join("")}` : `${block(" ")}${ink(palette.muted)}${clipText(hint, width - 2)}`;
  state.cursorCell = { row: height - shape.bottom.length + shape.bottom.indexOf("bar") + 1, col: 1 + (start > 0 ? 1 : 0) + textWidth(shown.slice(0, at).join("")) };
  const bar = `${barBg}${ink(palette.text)}${fit(inner, width)}${useColor ? color.reset : ""}`;
  const statusBar = proStatus({ ...state, chatStatus: chatStatus(state) }, width, useColor, shape);
  const status = statusBar.line;
  state.buildTicking = statusBar.ticking;
  const lines = [
    rightLabel(eggLabel(state, useColor), width),
    roomTabs(chat).map(tab => paint(useColor, tab.room === chat.room ? "highlight bold" : "muted", tab.label)).join(" "),
    ...feed.map(row => row.text),
    ...shape.bottom.map(name => name === "bar" ? bar : name === "status" ? status : ""),
  ];
  return lines.map(line => (useColor ? color.ground : "") + fit(line, width) + (useColor ? color.reset : "")).join("\n");
}

function amailFrame(state, width, height, useColor) {
  const mail = state.amail;
  state.letterhead = state.chatHits = state.pageRows = [];
  state.cursorCell = null;
  const room = width - 2;
  const ink = (tone, text) => paint(useColor, tone, text);
  const title = { list: mail.folder === "inbox" ? "Inbox" : "Sent", read: "Letter", write: "Compose", review: "Review" }[mail.mode];
  const header = ink("handle bold", "Amail") + ink("text bold", "  " + title) + ink("soft", `  ${mail.unread} unread`);
  const body = [];
  const paragraph = (tone, value) => body.push(...wrapText(value, room).map(row => ink(tone, row)));
  let start = 0, hint, cursor;
  const available = height - 4;
  if (mail.mode === "list") {
    hint = width >= 56 ? "↑↓ move  Enter open  Tab switch  c new  r reload  Esc" : "↵ open  Tab  c new  r load  Esc";
    start = mail.listStart(height);
    const addressWidth = Math.min(28, Math.floor(room * .37));
    for (let i = start; i < Math.min(mail.rows.length, start + available); i++) {
      const row = mail.rows[i];
      const selected = i === mail.index;
      const address = clipText(row.address || "unknown", addressWidth);
      const preview = row.subject || row.text.replace(/\s+/g, " ") || "(empty)";
      const marker = (selected ? "›" : " ") + (row.read ? " " : "●");
      body.push(ink(selected ? "highlight bold" : row.read ? "soft" : "text bold",
        `${marker} ${fit(address, addressWidth)}  ${clipText(preview, room - addressWidth - 5)}`));
    }
    start = 0;
    if (!body.length && !mail.pending && !mail.notice) body.push(ink("muted", "No letters yet."));
  } else if (mail.mode === "write") {
    hint = mail.field === "text" ? "↵ review  Tab edit  Esc cancel" : "↵ next  Tab  Esc cancel";
    for (const [key, label] of [["to", "To"], ["subject", "Subject"], ["text", "Message"]]) {
      const active = key === mail.field;
      let row = (active ? "› " : "  ") + label + "  ", cells = textWidth(row);
      const chars = Array.from(mail.draft[key]);
      for (let i = 0; i <= chars.length; i++) {
        const char = chars[i] || "";
        const span = charWidth(char && char !== "\n" ? char : " ");
        if (cells + span > room) { body.push(row); row = ""; cells = 0; }
        if (active && i === mail.cursor) {
          cursor = { row: body.length, col: cells };
          row += "\x1b[7m" + (char && char !== "\n" ? char : " ") + "\x1b[27m";
        } else if (char !== "\n") row += char;
        if (char === "\n") { body.push(row); row = ""; cells = 0; }
        else cells += span;
      }
      body.push(row);
    }
    start = Math.max(0, cursor.row - available + 1);
    state.cursorCell = { row: cursor.row - start + 3, col: cursor.col + 2 };
  } else {
    const review = mail.mode === "review";
    const row = review ? mail.draft : mail.current;
    hint = review ? "y send  ↑↓ scroll  Esc edit" : "r reply  ↑↓ scroll  Esc back";
    const incoming = !review && mail.folder === "inbox";
    paragraph("handle bold", (incoming ? "From  " : "To  ") + (review ? row.to : row.address));
    if (incoming && row.external) paragraph(row.verified ? "status" : "error", row.verified ? "Verified email" : "Unverified email");
    if (row.when) paragraph("muted", row.when);
    if (row.subject) paragraph("text bold", row.subject);
    body.push("");
    paragraph("text", row.text);
    for (const file of row.files || []) paragraph("soft", "Attachment  " + file);
    mail.scroll = Math.min(mail.scroll, Math.max(0, body.length - available));
    start = mail.scroll;
  }
  const rows = body.slice(start, start + available);
  while (rows.length < available) rows.push("");
  const status = mail.pending || mail.notice || (state.approval ? "Approval waiting · Esc to return" :
    mail.mode === "write" ? { to: "@handle, code or email", subject: "Optional", text: `${mail.draft.text.length}/500` }[mail.field] : "");
  return [header, "", ...rows, ink("status", clipText(status, room)), ink("soft", hint)]
    .map(row => (useColor ? color.ground : "") + fit(" " + row, width) + (useColor ? color.reset : "")).join("\n");
}

export function renderFrame(state, columns = 80, rows = 24, useColor = true) {
  const width = Math.max(32, columns);
  const height = Math.max(10, rows);
  const ground = useColor ? color.ground : "";
  const reset = useColor ? color.reset : "";

  if (state.amail) return amailFrame(state, width, height, useColor);
  if (state.chat?.open) return networkChatFrame(state, width, height, useColor);

  let headerCache;
  const header = () => headerCache ??= frameHeader(state, width, useColor);

  // Pro has no header band: four rows at the bottom — air, the bar, air, the
  // status line — and the rest is the conversation.
  const pro = proLayout(state) && !(state.desktop || state.desktopProsePrompt);
  // The shape is data — see layout.mjs — so the rows under the transcript are
  // whatever the layout says, in the order it says them.
  const shape = { bottom: ["gap", "bar", "gap", "status"], status: ["handle", "workspace", "media", "model", "activity"], bar: [95, 70, 135], prompt: "", separator: " · ", ...(state.layout || {}) };
  const egg = eggLabel(state);
  const reload = !pro && !state.approval && !state.settings && !state.about && !state.dropdown ? updateLabel(state.update) : "";
  const bubble = egg && !pro && state.chat && !state.settings && !state.about && !state.dropdown;
  const eggRows = (egg || reload ? 1 : 0) + (bubble ? 1 : 0);
  const transcriptRows = (pro ? height - shape.bottom.length : height - 5) - eggRows;
  // The QR code keeps its own column on the right, so the transcript is
  // narrowed rather than overdrawn. A code is an image, not text: it needs its
  // own black on white to be scannable, so a window with colour switched off or
  // too little room shows the scan URL instead and drops the code.
  // The code needs the rows it occupies and not one more. An earlier `+ 2`
  // asked for breathing room it never used, which put the cliff at 24 rows and
  // hid the code from a 23-row window for no reason a reader could see.
  // A running core's screen takes the same column, ahead of the code: one
  // picture at a time, and the one that is moving wins.
  const side = state.screen || state.qr;
  const qr =
    !state.about && useColor && side && width >= side.width + 24 && transcriptRows >= side.height
      ? side
      : null;
  const contentWidth = qr ? width - qr.width - 2 : width - 2;
  const identity = useColor && state.account?.startsWith("@") && state.handleColors?.length === state.account.length
    ? { account: state.account.toLowerCase(), colors: state.handleColors } : null;
  const linesFor = entry => entryLines(entry, contentWidth, useColor, pro ? "narrow" : "wide", identity);
  state.askHits = [];
  const latest = state.entries.findLast(entry => ["user", "assistant"].includes(entry.kind));
  const shaped = !state.busy && latest?.kind === "assistant" && /^\s*ask:/im.test(latest.text) ? utilitext.read(latest.text) : null;
  const question = state.question?.questions[state.question.index];
  const optionEntry = question ? state.question.entryId : shaped?.options.length ? latest.id : null;
  const options = question?.options || shaped?.options || [];
  const unruled = new Set();
  let intro = null;
  const transcript = state.about
    ? aboutMap().flatMap((line) => wrapText(line, contentWidth))
    : (() => {
        // In pro the line being worked on is the animation: while the machine
        // has the floor, the last thing typed runs a colour wave through its
        // letters, frame by frame on the dance clock, and settles when the
        // answer lands.
        // A run of typed lines is one bubble: what you said before the machine
        // answered, together, rather than a stack of pills.
        const grouped = pro ? state.entries.reduce((list, entry) => {
          const last = list[list.length - 1];
          if (entry.kind === "user" && last?.kind === "user") { last.text = `${last.text}\n${entry.text}`; return list; }
          list.push(entry.kind === "user" ? { ...entry } : entry);
          return list;
        }, []) : state.entries;
        const working = pro && state.busy ? grouped.reduce((found, entry, index) => (entry.kind === "user" ? index : found), -1) : -1;
        // Work backward only as far as the viewport needs. Reflowing invisible
        // history on every resize blocks input and animation on long threads.
        // Scrolling should be rare: the newest reply is set at the fullest
        // level that fits the window, stepping down toward the signal line as
        // the room shrinks. A reply you widened with /more or /less is left
        // as you asked, and an unshaped reply has nothing to fold.
        const fitIndex = grouped.findLastIndex((entry) => entry.kind === "assistant");
        let fitDetail = "", fitFold = 0;
        if (pro && fitIndex >= 0 && grouped[fitIndex] !== state.detailPin) {
          const reply = grouped[fitIndex];
          const feedReserve = state.busy ? Math.min(4, Math.max(1, Math.floor(height / 6))) : 0;
          let after = 0;
          for (let i = fitIndex + 1; i < grouped.length; i += 1) after += linesFor(grouped[i]).length;
          // What you asked stays on screen above the answer.
          const asked = grouped[fitIndex - 1]?.kind === "user"
            ? linesFor({ ...grouped[fitIndex - 1], kind: "typed" }).length : 0;
          const room = transcriptRows - feedReserve - after - asked - 1;
          if (SHAPED.test(reply.text || "")) {
            const levels = utilitext.LEVELS;
            for (let at = levels.indexOf(DETAIL); at >= 0; at -= 1) {
              fitDetail = levels[at];
              if (linesFor({ ...reply, detail: fitDetail }).length <= room) break;
            }
            if (fitDetail === DETAIL) fitDetail = "";
          }
          // Still taller than the room — a long plain reply, or a shaped one
          // at its signal — shows its first page and says how much is folded.
          // Not while it streams: the tail is what you are watching then.
          const rows = linesFor({ ...reply, ...(fitDetail ? { detail: fitDetail } : {}) }).length;
          if (!state.busy && room >= 4 && rows > room) fitFold = room - 1;
          // What /fit asks the model to write the answer into.
          state.fitRoom = fitFold ? room - 2 : 0;
        }
        // An unclosed code fence in the reply still streaming: its last row
        // wears a caret that blinks twice a second.
        const streamText = fitIndex >= 0 ? grouped[fitIndex].text || "" : "";
        const streamCaret = pro && state.busy && fitIndex === grouped.length - 1 && (streamText.match(/^[ \t]*```/gm) || []).length % 2 === 1
          ? 1 + (Math.floor((state.mascotMs || 0) / 500) % 2) : 0;
        // A question waiting for you breathes its marker, ● then ○, until it
        // is answered. The tick that drives it lives in the shell.
        const askPulse = pro && !state.busy && state.askPulse && fitIndex >= 0 && fitIndex === grouped.length - 1 && /^\s*ask:\s*\S/im.test(streamText) ? state.askPulse : 0;
        const chunks=[];
        let covered=0;
        const needed=transcriptRows+Math.max(0,state.scrollOffset||0);
        let index=grouped.length-1;
        for(;index>=0&&covered<needed;index--){
          const entry=index===fitIndex&&(fitDetail||fitFold||streamCaret||askPulse)?{...grouped[index],...(fitDetail?{detail:fitDetail}:{}),...(fitFold?{fold:fitFold}:{}),...(streamCaret?{caret:streamCaret}:{}),...(askPulse?{pulse:askPulse}:{})}:grouped[index];
          const lines = linesFor(pro && entry.kind === "user" ? { ...entry, kind: "typed", ...(index === working ? { wave: Math.floor((state.mascotMs || 0) / 120) } : {}) } : entry);
          // A cloud's rows are not ruled; the flag rides along with the row.
          if (pro && (entry.kind === "assistant" || entry.kind === "user")) for (const line of lines) unruled.add(line);
          if (optionEntry && entry.id === optionEntry && options.length && !state.settings && !state.approval && !state.dropdown && !state.walletPausedAt) {
            const text = question ? entry.text.split("\n")[0] : entry.text.replace(/^\s*options?:[^\n]*$/gim, "");
            const choiceLines = linesFor({...entry, text}).slice();
            options.forEach((option, index) => {
              const key = "ask-option:" + index;
              const detail = option.description || (option.does !== option.label && option.does) || "";
              const caption = (index + 1) + ". " + option.label + (detail ? " — " + detail : "");
              for (const part of wrapText(caption, contentWidth - 2)) {
                choiceLines.push({line:paint(useColor, state.hover === key ? "block bold" : "highlight", " " + part + " "), key, index, option, entryId:entry.id});
              }
            });
            if (question?.multiSelect) choiceLines.push("Enter submits selected options");
            chunks.push(choiceLines); covered += choiceLines.length;
          } else { chunks.push(lines); covered += lines.length; }
        }
        // Reached the start of the thread: the donkey stands at the top of
        // it and scrolls away with the history, like a letterhead.
        // The desktop app has its own chrome and draws no letterhead.
        if(index<0&&!state.desktop){intro=introRows(state,contentWidth,useColor);chunks.push(intro.rows);}
        return chunks.reverse().flat();
      })();
  // A pinned rolling feed: new work displaces old work without adding scrollback.
  const feedSize = Math.min(pro ? 4 : 3, Math.max(1, Math.floor(height / 6)));
  // A tool still running says how long it has been at it, once that is long
  // enough to wonder; parallel calls say how many are out at once.
  const now = Date.now();
  const feed = state.turnActivity?.feed || [];
  const running = feed.filter(item => item.status === 'running').length;
  const provisional = (state.desktop || state.desktopProsePrompt) && !pro && !state.about && !state.settings && state.busy
    ? feed.slice(-feedSize).map((item, index, shown) => {
        const mark = item.status === 'failed' ? '!' : item.status === 'done' ? '·' : '›';
        const tone = item.status === 'failed' ? 'error' : item.status === 'done' ? 'muted' : 'inbox';
        const seconds = item.status === 'running' && item.startedAt ? Math.floor((now - item.startedAt) / 1000) : 0;
        const after = [seconds >= 3 ? `${seconds}s` : '', index === shown.length - 1 && running > 1 ? `${running} running` : ''].filter(Boolean).join(' · ');
        const tail = after ? `  ${after}` : '';
        return paint(useColor, tone, clipText(`${mark} ${item.text}`, Math.max(8, contentWidth - textWidth(tail)))) + (tail ? paint(useColor, 'muted', tail) : '');
      }) : [];
  for (const row of provisional) unruled.add(row);
  const plan = !state.about && !state.settings ? planRows(state.plan, contentWidth, Math.max(2, Math.floor(height / 4)), useColor, now) : [];
  for (const row of plan) unruled.add(row);
  provisional.unshift(...plan);
  const tickets = !state.about && !state.settings ? ticketRows(state.raxBoard, contentWidth, Math.max(2, Math.floor(height / 4)), useColor, now) : [];
  for (const row of tickets) unruled.add(row);
  provisional.unshift(...tickets);
  const drawer=drawerRows(state,width,height,useColor);
  const availableRows=Math.max(0,transcriptRows-drawer.length-provisional.length);
  // On a fresh thread the score is set like a newspaper page in whatever room
  // the letterhead leaves: a masthead, a rule, then the score's first paragraph.
  // It gives way the moment anyone speaks and never pushes the thread off.
  if (intro && state.score && !state.about && !state.entries.some(scoreEnds)) {
    const room = availableRows - transcript.length;
    if (room >= 5) transcript.push(...newspaperRows(state.score, contentWidth, room, useColor));
  }
  const start = state.about ? Math.min(state.aboutScroll || 0, Math.max(0, transcript.length - transcriptRows))
    : Math.max(0, transcript.length - availableRows - (state.scrollOffset || 0));
  const visible = transcript.slice(start, start + availableRows);
  while (visible.length < availableRows) state.about ? visible.push("") : visible.unshift("");
  placeLetterhead(state, state.about ? null : intro, start, eggRows + Math.max(0, availableRows - (transcript.length - start)));

  visible.forEach((row, i) => {
    if (typeof row !== "object") return;
    state.askHits.push({...row, y:i + eggRows + 1, left:2, right:1 + paintedWidth(row.line)});
    visible[i] = row.line;
  });
  visible.push(...provisional, ...drawer);
  const walletAlert = state.walletPausedAt && !state.settings && !state.about && !state.approval && !state.dropdown;
  state.topUpHits = [];
  const body = walletAlert ? walletPauseRows(width, transcriptRows, now - state.walletPausedAt, useColor, state.walletChoices || [], state.nowMs ?? Date.now(), state.topUpHits, eggRows) : visible.map((line, index) => {
    const row = ` ${fit(line, contentWidth)}`;
    if (!qr) return row;
    const band = index - (transcriptRows - qr.height);
    return band >= 0 ? `${row} ${qr.lines[band]}` : row;
  });

  if (bubble) body.unshift(rightLabel(messageButtons(state, 0, width - 1, useColor).line, width));
  if (egg || reload) {
    const button = clipText(reload, Math.max(0,width-textWidth(egg)-3));
    body.unshift(paint(useColor,state.hover === "update" ? "block bold" : "highlight",button) + " ".repeat(Math.max(0,width-textWidth(egg)-textWidth(button)-1)) + eggLabel(state, useColor));
  }

  state.approvalHits = [];
  if (!pro && state.approval && !state.desktop) body.splice(0, body.length, ...approvalModal(state, width, transcriptRows + eggRows, useColor));
  if (pro) {
    // Codex's shape: the transcript, a bar to type in with a blank line on
    // either side, and one muted line under it saying who, where, which model.
    // Nothing sits between the words and the typing.
    const barBg = useColor ? followsSlab ? color.ground : bg(shape.bar) : "";
    const ink = (rgb) => (useColor ? fg(rgb) : "");
    let inner;
    state.cursorCell = null;
    if (state.approval) {
      const choices = cleanText(state.approval.choicesText || "y once  a session  n deny");
      const room = Math.max(4, width - textWidth("ALLOW ") - textWidth(choices) - 4);
      inner = `${ink(palette.highlight)}ALLOW${ink(palette.text)} ${clipText(state.approval.subject || "requested action", room)}  ${choices}`;
    } else {
      const input = Array.from(cleanText(state.input || ""));
      const cursor = Math.max(0, Math.min(state.cursor ?? input.length, input.length));
      // The file the next message is about, as a chip at the head of the
      // line: picked from the media list, sent with the message, then gone.
      const chip = state.subject ? `${state.subject.glyph} ${clipText(state.subject.name, Math.max(8, Math.floor(width / 4)))} › ` : "";
      const room = Math.max(1, width - 2 - textWidth(chip));
      const start = Math.max(0, cursor - room + 1);
      const shown = input.slice(start, start + room);
      const at = cursor - start;
      const under = shown[at] || " ";
      // The cursor is painted by hand: `paint` would hand the row back to the
      // ground after it, and the bar has to run to the edge.
      // No painted block: the terminal's own cursor stands here and blinks
      // the way it does everywhere else. The frame says where it goes.
      const lead = `${chip}${shape.prompt ? `${shape.prompt} ` : ""}${start > 0 ? "‹" : ""}`;
      inner = `${chip ? `${ink(palette.highlight)}${chip}${ink(palette.text)}` : ""}${shape.prompt ? `${ink(palette.prompt)}${shape.prompt}${ink(palette.text)} ` : ""}${start > 0 ? "‹" : ""}${shown.slice(0, at).join("")}[7m${at >= shown.length ? " " : under}[27m${shown.slice(at + 1).join("")}`;
      state.cursorCell = { row: height - shape.bottom.length + shape.bottom.indexOf("bar") + 1, col: 1 + textWidth(lead) + textWidth(shown.slice(0, at).join("")) };
    }
    // The words start on the bar's first cell: the purple is the margin.
    const bar = `${barBg}${ink(palette.text)}${fit(inner, width)}${reset}`;
    const account = state.account || "";
    const model = state.model || state.providerSettings?.model || "";
    const engine = state.providerSettings?.backend || "";
    const statusRow = height - shape.bottom.length + shape.bottom.indexOf('status');
    const statusBar = proStatus(state, width, useColor, shape,
      !state.approval && !state.settings && !state.about && shape.bottom.includes('status') ? {row:statusRow, rows:height} : null);
    const statusLine = statusBar.line;
    state.buildTicking = statusBar.ticking && shape.bottom.includes('status');
    const rows = {
      gap: () => "",
      bar: () => bar,
      status: () => statusLine,
      rule: () => paint(useColor, "muted", "─".repeat(width)),
      help: () => ` ${paint(useColor, "muted", clipText(state.busy ? "Ctrl-C interrupts" : "/help · /layout · /inbox · /mode · /ask · ctrl-c quit", width - 2))}`,
      header: () => header().header,
      path: () => header().pathLine,
    };
    // Notebook lines: a faint rule under the rest of every transcript row,
    // the way the GUI's page is ruled. Only the blank part of a row is
    // underlined, so the words sit on the line rather than under a bar.
    const ruled = !walletAlert && shape.lines === true && useColor ? body.map((row, index) => ((index < eggRows || unruled.has(visible[index - eggRows])) ? row : ruleRow(row, width))) : body;
    // The transcript as plain rows, for the selection to read and copy from.
    state.pageRows = body.map((row) => plainRow(row));
    // A question takes the page: what is asked, and three answers, nothing
    // else on screen until one is given.
    if (state.approval) {
      const modal = approvalModal(state, width, transcriptRows + eggRows, useColor);
      return [...modal, ...shape.bottom.map((name) => (name === "bar" ? `${useColor ? bg(shape.bar) : ""}${fit("", width)}${reset}` : rows[name]?.() ?? ""))].slice(0, height).map((line) => `${ground}${fit(line, width)}${reset}`).join("\n");
    }
    // A selection in progress or just made: those cells in reverse video, on
    // top of whatever the row was painting.
    const shown = state.selection
      ? ruled.map((row, index) => {
          const span = rowSpan(index + 1, state.selection, width);
          return span ? selectRow(state.pageRows[index], span, width, useColor) : row;
        })
      : ruled;
    // Conversation, composer and footer share the terminal's ground. Slab
    // already owns its light/dark and working/idle colors.
    const trayRows = shape.bottom.map((name) => name === "bar" ? bar : rows[name]?.() ?? "");
    return paintTipCard(paintScoreCard(paintDropdown([...shown, ...trayRows].slice(0, height), state, width, height, useColor, shape), state, width, height, useColor, shape), state, width, height, useColor, shape)
      .map((line) => `${ground}${fit(line, width)}${reset}`)
      .join("\n");
  }

  const controlsWidth = process.env.AESEL_DESKTOP ? Math.max(22,width-10) : width;
  let prompt;
  if (state.approval) {
    // The subject gets whatever the label and the three answers leave, measured
    // rather than guessed: a hand-counted margin was two columns short, and the
    // row it overflowed wrapped every approval into a scroll.
    const choices = "  y once  a session  n deny";
    const room = Math.max(4, controlsWidth - textWidth("ALLOW ") - textWidth(choices));
    const subject = clipText(state.approval.subject || "requested action", room);
    prompt = `${paint(useColor, "highlight bold", "ALLOW")} ${subject}  ${paint(useColor, "bold", cleanText(state.approval.choicesText || "y once  a session  n deny"))}`;
  } else {
    const input = Array.from(cleanText(state.input || ""));
    const cursor = Math.max(0, Math.min(state.cursor ?? input.length, input.length));
    const room = Math.max(1, width - 3);
    const start = Math.max(0, cursor - room + 1);
    const visibleInput = input.slice(start, start + room);
    const visibleCursor = cursor - start;
    const before = visibleInput.slice(0, visibleCursor).join("");
    const underCursor = visibleInput[visibleCursor] || " ";
    const after = visibleInput.slice(visibleCursor + 1).join("");
    const cursorCell = useColor ? paint(true, "block", underCursor) : underCursor;
    prompt = `${paint(useColor, "prompt bold", "›")} ${start > 0 ? "‹" : ""}${before}${cursorCell}${after}`;
  }

  if (state.desktopProsePrompt) prompt = "";

  const {header: titleLine, pathLine} = header();
  const rule = paint(useColor, "muted", "─".repeat(width));
  // The little guy keeps the far corner from the QR code. He is one row and he
  // does not move: an animated footer costs a full repaint every few seconds
  // for the rest of the session, and the entrance already showed he is alive.
  // He dances while the machine has the floor and stands while it is yours —
  // the one fact the interface would otherwise need a row and a word to say.
  const guy = paintedMascot(state, useColor);
  const helpText = state.quitUntil > Date.now() ? (state.busy ? " Esc again to stop" : " Esc again to quit") : state.settings ? " ↑ ↓ choose · Tab field · Enter select · Apply saves · Esc cancel" : state.about ? " Esc back · ↑/↓ scroll"
    : state.scrollOffset ? ` ${state.scrollOffset} lines above · End latest`
    : state.hover === "about" ? " aesel home · click"
    : state.hover === "profile" ? " Open profile in browser · click"
    : state.hover === "aesel" ? " Open aesthetic.computer/aesel · click"
    : state.hover === "workspace" ? " Open the folder · click"
    : state.hover === "score" ? " Open the score · click"
    : state.hover === "voice" ? " Pick a typing voice · click · /concert to play"
    : state.hover === "model" ? " Choose the model · click"
    : state.hover === "provider" ? " Choose the provider · click"
    : state.hover === "media" ? " Open this file · click · right-click for more"
    : state.hover === "printer" ? " Make a printer from this · click"
    : state.hover === "spend" ? ` ${spendHelp(state)}`
    : state.hover === "braincells" ? ` ${Math.max(0, Math.round(state.braincells ?? 0)).toLocaleString("en-US")} braincells left · click to top up`
    : state.hover === "usage" ? " Codex usage in the current windows · resets on its own"
    : state.hover === "activity" ? " Working · ctrl-c interrupts"
    : state.busy
    ? " Ctrl-C interrupts"
    : proLayout(state) ? " /help \u00b7 /inbox \u00b7 /mode \u00b7 /ask \u00b7 ctrl-c quit"
    : process.env.AESEL_DESKTOP ? "" : " /settings \u00b7 /login \u00b7 /publish \u00b7 /open \u00b7 /qr \u00b7 ctrl-c quit";
  const releaseFact = deploymentLabel(state) || buildLabel(state, width - MASCOT_ROW_WIDTH - 18);
  const footerRoom=width-MASCOT_ROW_WIDTH-3-(releaseFact ? releaseFact.length+1 : 0);
  const caption=clipText(helpText,Math.max(1,footerRoom));
  const help=state.desktopProsePrompt ? "" : ` ${paint(useColor,"muted",caption)}${" ".repeat(Math.max(1,footerRoom-textWidth(caption)+1))}${releaseFact ? paintBuild(releaseFact, state, useColor)+" " : ""}${process.env.AESEL_DESKTOP==='1'?' '.repeat(MASCOT_ROW_WIDTH):guy} `;
  // Bottom-heavy, so the top of the frame is nothing but scrollback. A preview
  // window or a prompt rock landing over these rows covers lines that have
  // already been read, rather than the title, the handle, the piece, the
  // status, or the thing being typed.
  const controls=modelControls(state,width);
  const controlLine=controls.length?' '+controls.map(c=>{
    const selected = c.selected || state.hover === c.action;
    const label = (state.settings || state.providerSettings)?.model;
    const text = useColor && c.action === 'settings:1' && label && c.text.includes(label)
      ? c.text.replace(label, () => modelInk(label, selected ? palette.block : pageBackground, selected ? color.block : "\x1b[49m" + color.ground + color.soft))
      : c.text;
    return paint(useColor,selected?'block bold':c.tone+' bold',text + ' '.repeat(Math.max(0,c.width-c.text.length)));
  }).join(''):pathLine;
  const desktop = state.desktop || state.desktopProsePrompt;
  const lines = [...body, desktop ? "" : rule, desktop ? "" : titleLine, desktop ? "" : controlLine, prompt, desktop ? "" : help];
  return lines
    .slice(0, height)
    .map((line,index) => {const fitted=fit(line,width);return `${ground}${useColor && !process.env.AESEL_DESKTOP && index>=height-4?woodgrain(fitted,index-(height-4)):fitted}${reset}`;})
    .join("\n");
}

// What the engine is called on the bottom line and in the title: the hosted
// bridge is Aesthetic Computer's own, so it says so.
export function providerLabel(engine) {
  return engine === "ac" ? "aesthetic" : engine === "open" ? "openrouter" : engine || "";
}

// A path the way fish's prompt shows it: every directory on the way is its
// first letter, the one you are in is whole — `~/a/c/aesel` — so the end,
// which is the part that tells you where you are, is never the part cut off.
export function fishPath(path, home = process.env.HOME || "") {
  if (!path) return "";
  let rest = path;
  let head = "";
  if (home && (path === home || path.startsWith(`${home}/`))) {
    head = "~";
    rest = path.slice(home.length);
  }
  const parts = rest.split("/").filter(Boolean);
  const short = parts.map((part, index) => (index === parts.length - 1 ? part : part.startsWith(".") ? part.slice(0, 2) : part[0]));
  return `${head}${short.length ? `/${short.join("/")}` : head ? "" : "/"}`;
}

// The window's title, in the menubar's own vocabulary — a mark, the name, the
// place, the provider, and what the machine is doing when it is doing
// something — so an Aesel tab reads like a Claude or Codex tab from across
// the room.
export function windowTitle(state) {
  const provider = providerLabel(state.providerSettings?.backend);
  const doing = state.approval ? "◉ approval" : state.busy ? "● working" : state.status === "connecting" ? "◌ connecting" : state.status === "offline" ? "○ offline" : "";
  const media = state.media ? `${state.media.glyph} ${state.media.name}` : "";
  return ["🫏 aesel", fishPath(state.workspace), media, provider, doing].filter(Boolean).join(" · ");
}

// A drop-down: a short list standing on the status line's fact that opened
// it — provider or model — with the current row marked. Where it sits and
// which rows are showing are computed once, here, so the frame that paints it
// and the click that lands on it agree to the cell.
export function dropdownGeometry(state, width, height, shape = state.layout || {}) {
  const drop = state.dropdown;
  if (!drop) return null;
  const bottom = shape.bottom || ["gap", "bar", "gap", "status"];
  const statusRow = bottom.lastIndexOf("status");
  // The anchor row is the status line; without one, the bar.
  const anchor = height - bottom.length + (statusRow >= 0 ? statusRow : Math.max(0, bottom.lastIndexOf("bar")));
  const facts = proStatus(state, width, false, shape).spans;
  const span = drop.kind === "media" ? facts.find((s) => s.name === "media") : facts.find((s) => s.name === "model") || facts.find((s) => s.name === "engine");
  const items = drop.loading ? [{ id: "", label: "loading…", detail: "" }] : drop.items.length ? drop.items : [{ id: "", label: "nothing to choose", detail: "" }];
  const count = Math.max(1, Math.min(items.length, 10, anchor - 2));
  const index = Math.max(0, Math.min(drop.index || 0, items.length - 1));
  const start = Math.max(0, Math.min(index - Math.floor(count / 2), items.length - count));
  const labelWidth = Math.max(...items.map((item) => textWidth(item.label)));
  const detailWidth = Math.max(...items.map((item) => textWidth(item.detail || "")));
  const boxWidth = Math.min(width - 2, 4 + labelWidth + (detailWidth ? 2 + detailWidth : 0) + 1);
  const x = Math.max(0, Math.min(span ? span.x : 1, width - boxWidth - 1));
  // Row 0 is the title; rows 1..count are the choices; all sit above the anchor.
  const top = anchor - count - 1;
  return { x, top, count, start, index, items, labelWidth, detailWidth, boxWidth, title: drop.title || "provider · model" };
}

function updateLabel(update) {
  if (!update || update.dismissed || update.kind === "behind") return "";
  if (update.kind === "installing") return "Updating " + Math.round(update.progress * 100) + "%";
  return "↻ Reload " + update.version;
}

// Tear strips from the last rendered frame as the saved thread reloads.
export function reloadFrame(rows, width, phase, useColor) {
  const plain = rows.map(plainRow);
  return plain.map((row, index) => {
    if ((index + phase) % 5 > 1) return rows[index];
    const shifted = " ".repeat(1 + (index + phase) % 4) + plain[(index + 1) % plain.length];
    return paint(useColor, (index + phase) % 2 ? "highlight" : "inbox", fit(shifted, width));
  }).join("\n");
}

// The score, abridged: its title, its first line, then its section headings.
// Shown above the page icon while the pointer is on it; it takes no clicks.
export function scoreBrief(source, room, rowsMax) {
  const lines = String(source || "").split("\n");
  const first = lines.findIndex((line) => /^\s{0,3}#\s+\S/.test(line));
  const title = first >= 0 ? lines[first].replace(/^\s{0,3}#\s+/, "").trim() : "Score";
  const body = unwrapParagraphs((first >= 0 ? lines.slice(first + 1) : lines).join("\n"));
  const summary = body.split(/\n\s*\n/).map((part) => part.trim()).find((part) => part && !/^#{1,6}\s/.test(part) && !/^```/.test(part)) || "";
  const sections = body.split("\n").filter((line) => /^\s{0,3}#{2,3}\s+\S/.test(line)).map((line) => line.replace(/^\s{0,3}#{2,3}\s+/, "").replace(/[*`_]/g, "").trim());
  const out = [{ text: title, tone: "highlight" }];
  if (summary && rowsMax >= 5) {
    const wrapped = wrapText(summary.replace(/\[([^\]]+)\]\([^)]*\)/g, "$1"), room);
    const kept = wrapped.slice(0, 2);
    if (wrapped.length > 2) kept[1] = clipText(`${kept[1]} …`, room);
    out.push(...kept.map((text) => ({ text, tone: "soft" })));
  }
  const left = rowsMax - out.length;
  const shown = sections.slice(0, Math.max(0, sections.length > left ? left - 1 : left));
  out.push(...shown.map((text) => ({ text: `· ${clipText(text, room - 2)}`, tone: "text" })));
  if (shown.length < sections.length) out.push({ text: `+ ${sections.length - shown.length} more · click opens`, tone: "muted" });
  return out.slice(0, rowsMax);
}

// What each fact on the bottom bar is, said in a line when the pointer rests
// on it. The model and provider say what they open; the meters say the number.
export function statusTip(state, name) {
  const n = (value) => Math.max(0, Math.round(Number(value) || 0)).toLocaleString("en-US");
  switch (name) {
    case "profile": return state.account?.startsWith("@") ? `${state.account} · open your profile` : "";
    case "workspace": return "the folder this session works in · click to open";
    case "media": return state.media ? `${state.media.name} · click to open · it stays beside the folder` : "";
    case "model": return "the model answering · click to change it";
    case "provider": return "the provider behind the model · click to change it";
    case "printer": return "make a printer from this · click";
    case "spend": return spendHelp(state);
    case "braincells": return `${n(state.braincells)} braincells · click to top up`;
    case "usage": return "Codex usage in its current windows · resets on its own";
    case "activity": return state.busy ? "working · ctrl-c interrupts" : "";
    default: return "";
  }
}

// One card standing on a fact of the status line: rows of {text, tone}, set
// above the fact, in the bar's own colour. Every hover card goes through here.
function standCard(rows, state, width, height, useColor, shape, spanName, brief, boxWidth) {
  const bottom = shape.bottom || ["gap", "bar", "gap", "status"];
  const statusRow = bottom.lastIndexOf("status");
  const anchor = height - bottom.length + (statusRow >= 0 ? statusRow : Math.max(0, bottom.lastIndexOf("bar")));
  const span = proStatus(state, width, false, shape).spans.find((s) => s.name === spanName);
  if (!span || !brief.length || anchor < 1) return rows;
  const shown = brief.slice(0, Math.max(1, anchor));
  const top = anchor - shown.length;
  const x = Math.max(0, Math.min(span.x, width - boxWidth - 1));
  const light = state.tray === "light";
  const ground = light ? [232, 232, 236] : state.tray === "dark" ? [28, 28, 32] : shape.bar || [95, 70, 135];
  const inks = light
    ? { text: [30, 28, 36], soft: [96, 90, 110], muted: [120, 114, 132], highlight: [200, 30, 100], error: [190, 30, 50], inbox: [30, 90, 190] }
    : { text: [242, 238, 250], soft: [196, 184, 220], muted: [160, 150, 180], highlight: [255, 170, 90], error: [255, 120, 130], inbox: [130, 200, 255] };
  shown.forEach((row, i) => {
    const value = fit(` ${row.text}`, boxWidth);
    const painted = useColor ? bg(ground) + surfacePaint(row.tone || "text", value, truecolor ? ground : terminalRGB(ground), inks) + color.reset + color.ground : value;
    rows[top + i] = `${fit(rows[top + i] ?? "", x)}${painted}`;
  });
  return rows;
}

const fewSeconds = (ms) => {
  const seconds = Math.max(0, Math.round(ms / 1000));
  return seconds >= 3600 ? `${Math.floor(seconds / 3600)}h ${Math.floor(seconds / 60) % 60}m` : seconds >= 60 ? `${Math.floor(seconds / 60)}m ${seconds % 60}s` : `${seconds}s`;
};
const ago = (when, now = Date.now()) => {
  const ms = now - Date.parse(when);
  if (!Number.isFinite(ms) || ms < 0) return "";
  const days = Math.floor(ms / 864e5);
  return days >= 1 ? `${days}d ago` : ms >= 36e5 ? `${Math.floor(ms / 36e5)}h ago` : ms >= 6e4 ? `${Math.floor(ms / 6e4)}m ago` : "just now";
};

// Who is signed in: the handle, their latest mood, where the profile lives.
export function handleCard(state, room) {
  const rows = [{ text: state.account, tone: "highlight" }];
  const mood = state.profileInfo?.mood;
  if (mood?.text) {
    for (const line of wrapText(`“${mood.text}”`, room).slice(0, 3)) rows.push({ text: line, tone: "soft" });
    const when = ago(mood.when);
    if (when) rows.push({ text: `mood · ${when}`, tone: "muted" });
  }
  if (state.handleColors?.length) rows.push({ text: `${state.handleColors.length} coloured letters`, tone: "muted" });
  rows.push({ text: `aesthetic.computer/${state.account} · click opens`, tone: "muted" });
  return rows;
}

// What the machine is doing: the clock, how long it has been quiet, the kinds
// of tool it has used, then the rolling feed. The work, kept out of the chat.
export function processCard(state, room, now = Date.now()) {
  const turn = state.turnActivity;
  const started = state.requestStartedAt || turn?.startedAt || now;
  const rows = [{ text: `working · ${fewSeconds(now - started)}`, tone: "highlight" }];
  const quiet = Math.floor((now - (state.lastRequestEventAt || started)) / 1000);
  rows.push({ text: `${String(state.status || "working")}${quiet >= 5 ? ` · quiet ${quiet}s` : ""}`, tone: "soft" });
  if (turn?.kinds?.size) rows.push({ text: clipText(toolTrail(turn.kinds), room), tone: "text" });
  for (const item of (turn?.feed || []).slice(-6)) {
    const mark = item.status === "failed" ? "!" : item.status === "done" ? "·" : "›";
    const secs = item.status === "running" && item.startedAt ? Math.floor((now - item.startedAt) / 1000) : 0;
    const tail = secs >= 3 ? `  ${secs}s` : "";
    rows.push({ text: clipText(`${mark} ${item.text}`, Math.max(8, room - textWidth(tail))) + tail, tone: item.status === "failed" ? "error" : item.status === "done" ? "muted" : "inbox" });
  }
  const bits = [turn?.metered ? `${compact(turn.tokens)} tokens` : "", turn?.reasoning > 0 ? `${compact(turn.reasoning)} reasoning` : "", turn?.usd > 0 ? `$${turn.usd < 0.01 ? turn.usd.toFixed(4) : turn.usd.toFixed(3)}` : ""].filter(Boolean);
  if (bits.length) rows.push({ text: bits.join(" · "), tone: "muted" });
  rows.push({ text: "ctrl-c interrupts", tone: "muted" });
  return rows;
}

function paintTipCard(rows, state, width, height, useColor, shape) {
  const name = state.hover;
  if (!name || name === "score" || state.dropdown || state.settings) return rows;
  const spanName = name === "profile" ? "handle" : name === "provider" ? "engine" : name;
  const room = Math.min(width - 4, 56);
  let brief;
  if (name === "profile" && state.account?.startsWith("@")) brief = handleCard(state, room);
  else if (name === "activity" && state.busy) brief = processCard(state, room);
  else { const tip = statusTip(state, name); brief = tip ? [{ text: clipText(tip, room), tone: "text" }] : []; }
  if (!brief.length) return rows;
  const boxWidth = Math.min(width - 2, Math.max(...brief.map((row) => textWidth(row.text))) + 3);
  return standCard(rows, state, width, height, useColor, shape, spanName, brief, boxWidth);
}

function paintScoreCard(rows, state, width, height, useColor, shape) {
  if (state.hover !== "score" || !state.scoreSource || state.dropdown) return rows;
  const boxWidth = Math.min(width - 2, 58);
  const bottom = shape.bottom || ["gap", "bar", "gap", "status"];
  const brief = scoreBrief(state.scoreSource, boxWidth - 3, Math.min(12, height - bottom.length - 1));
  return standCard(rows, state, width, height, useColor, shape, "score", brief, boxWidth);
}

function paintDropdown(rows, state, width, height, useColor, shape) {
  const g = dropdownGeometry(state, width, height, shape);
  if (!g || g.top < 0) return rows;
  // The picker hangs off the bar, so it wears the bar's ground: the tray's
  // light or dark when there is one, the purple otherwise. Its inks are fixed
  // for that ground rather than taken from the window, whose text colour a
  // light Slab theme turns dark — dark on the purple was unreadable.
  const light = state.tray === "light";
  const ground = light ? [232, 232, 236] : state.tray === "dark" ? [28, 28, 32] : shape.bar || [95, 70, 135];
  const inks = light
    ? { text: [30, 28, 36], soft: [96, 90, 110], muted: [120, 114, 132], highlight: [200, 30, 100] }
    : { text: [242, 238, 250], soft: [196, 184, 220], muted: [160, 150, 180], highlight: [255, 170, 90] };
  const bar = useColor ? bg(ground) : "";
  const reset = useColor ? color.reset : "";
  const cell = (text, tone, brand = null) => {
    const selected = tone === 'block', background = selected ? palette.block : ground;
    const value = fit(text,g.boxWidth);
    const ink = selected ? {text:palette.text} : inks;
    const against = truecolor?background:terminalRGB(background);
    // A provider's name in its maker's ink (brand.mjs) on an unselected row.
    const at = brand && !selected && tone === "text" ? value.indexOf(brand.name) : -1;
    const painted = at < 0 ? surfacePaint(selected?'text':tone,value,against,ink)
      : surfacePaint(tone,value.slice(0, at),against,ink)
        + (brand.chip ? `${bg([0, 0, 0])}${exact([255, 255, 255])}${brand.name}${bar}` : `${exact(readableRGB(brand.ink, against, {truecolor}))}${brand.name}`)
        + surfacePaint(tone,value.slice(at + brand.name.length),against,ink);
    return `${useColor ? (selected ? bg(background) : bar) + painted : value}${reset}${useColor ? color.ground : ''}`;
  };
  const place = (y, painted) => { if (y >= 0 && y < rows.length) rows[y] = `${fit(rows[y], g.x)}${painted}`; };
  place(g.top, cell(` ▾ ${g.title}`, "soft"));
  for (let j = 0; j < g.count; j += 1) {
    const item = g.items[g.start + j];
    const selected = g.start + j === g.index;
    const rowGround = selected ? palette.block : ground;
    const modelLabel = useColor && state.dropdown?.level === "model" && item.id
      ? modelInk(item.label, rowGround, bg(rowGround) + exact(selected ? palette.text : inks.text))
      : item.label;
    const label = modelLabel + " ".repeat(Math.max(0, g.labelWidth - item.label.length));
    const text = item.header ? ` ${label}${g.detailWidth ? `  ${item.detail || ""}` : ""}` : ` ${selected ? "›" : " "} ${label}${g.detailWidth ? `  ${item.detail || ""}` : ""}`;
    const brand = item.brand && engineBrand(item.brand);
    place(g.top + 1 + j, cell(text, selected ? "block" : item.header ? "highlight" : item.muted ? "muted" : "text", brand && { ...brand, name: item.brandName }));
  }
  return rows;
}

let CORNERS = "flat";
let TYPED_STYLE = "outline";
export function setCorners(style) { CORNERS = ["slant", "block", "flat"].includes(style) ? style : "flat"; }
// How your own lines are set: an outline box (the default), a filled pink
// bubble, or plain lines on the page.
export function setTypedStyle(style) { TYPED_STYLE = ["outline", "bubble", "lines"].includes(style) ? style : "outline"; }

// Your words in an outline; replies sit directly on the page beside them.
function outlineRows(rows, width, painted = false) {
  while (rows.length > 1 && !paintedWidth(rows[rows.length - 1])) rows.pop();
  while (rows.length > 1 && !paintedWidth(rows[0])) rows.shift();
  const inner = Math.min(width - 4, Math.max(1, ...rows.map((row) => paintedWidth(row))));
  const ink = paint(true, "prompt", "").replace(/\x1b\[0m.*$/, "");
  const line = (text) => `${ink}${text}${color.reset}${color.ground}`;
  // The words inside are set in the page's own ink, white on the ground —
  // the pink is the frame around them, not the words themselves.
  // Painted rows (the shimmer) keep their own inks; plain rows take the page's.
  const words = (row) => `${color.text}${fit(painted ? row : row.replace(new RegExp(ink.replace(/[[\]\\]/g, "\\$&"), "g"), color.text), inner)}`;
  return [line(`┌${"─".repeat(inner + 2)}┐`), ...rows.map((row) => `${line("│ ")}${words(row)}${line(" │")}`), line(`└${"─".repeat(inner + 2)}┘`)];
}
let LIGHT = false;
// On a light page the cloud is a light gray, not a white that would vanish.
export function setAppearance(mode) { LIGHT = mode === "light"; }
// How much of a shaped reply shows: signal, brief or full (see utilitext.mjs).
let DETAIL = "brief";
export function setDetail(level) { DETAIL = utilitext.LEVELS.includes(level) ? level : "brief"; }
export function getDetail() { return DETAIL; }
// A reply written as utilitext — a signal line, an `ask:`, points, and an
// <explain> block — is set as a signal in bold, the ask in the highlight with
// its options beneath, the points as a list, and the explain folded behind a
// marker until the person asks for more. Any other reply is left as written.
const SHAPED = /<explain>|^\s*ask:\s*\S/im;
export function shapeReply(text, level = DETAIL, pulse = 0) {
  if (!SHAPED.test(text)) return text;
  const r = utilitext.read(text);
  if (!r.signal && !r.ask) return text;
  const out = [];
  if (r.signal) out.push(`**${r.signal.replace(/\*\*/g, "")}**`);
  if (r.ask) out.push("", `**ask${pulse === 1 ? " ●" : pulse === 2 ? " ○" : ""}** ${r.ask}`);
  if (r.options.length) out.push(...r.options.map((o) => `- ${o.label}${o.does && o.does !== o.label ? ` — ${o.does}` : ""}`));
  const points = level === "signal" ? [] : level === "full" ? r.points : r.points.slice(0, 3);
  if (points.length) out.push("", ...points.map((p) => `- ${p}`));
  const folded = level === "signal" ? r.points.length > 0 || !!r.explain : false;
  if (level === "full" && r.explain) out.push("", r.explain);
  else if (r.explain || folded) out.push("", "> ▸ explain · /more");
  return out.join("\n");
}
const CLOUD_TINT_DARK = { bg: palette.cloud, ink: palette.cloudInk, soft: palette.cloudSoft, highlight: palette.cloudHighlight };
const CLOUD_TINT_LIGHT = { bg: [226, 220, 238], ink: palette.cloudInk, soft: palette.cloudSoft, highlight: palette.cloudHighlight };
const CLOUD_TINT = new Proxy({}, { get: (_, key) => (LIGHT ? CLOUD_TINT_LIGHT : CLOUD_TINT_DARK)[key] });
const TYPED_TINT = { bg: palette.typedCloud, ink: palette.typedInk, soft: [170, 80, 130], highlight: palette.cloudHighlight };
function cloudInk(role, value, tint = CLOUD_TINT) {
  const inks = { text: tint.ink, soft: tint.soft, muted: tint.soft, highlight: tint.highlight, error: palette.error, inbox: tint.soft, prompt: tint.ink };
  return `${bg(tint.bg)}${surfacePaint(role,value,truecolor?tint.bg:terminalRGB(tint.bg),inks)}`;
}

// Flat cards use only their text rows. Rounded styles add half-block caps.
// Code keeps its own dark ground inside the card.
function cloudRows(rows, width, tint = CLOUD_TINT) {
  // Air is the cloud's own; blank rows at either end are not kept.
  while (rows.length > 1 && !paintedWidth(rows[rows.length - 1])) rows.pop();
  while (rows.length > 1 && !paintedWidth(rows[0])) rows.shift();
  const inner = Math.min(width - 2, Math.max(1, ...rows.map((row) => paintedWidth(row))));
  const edge = fg(tint.bg);
  const ground = `${color.reset}${color.ground}`;
  const body = rows.map((row) => `${bg(tint.bg)}${fg(tint.ink)} ${fit(row.replace(/\x1b\[49m/g, bg(tint.bg)), inner)}${bg(tint.bg)} ${ground}`);
  if (CORNERS === "flat") return body;
  const ends = CORNERS === "slant" ? ["◢", "◣", "◥", "◤"] : ["▗", "▖", "▝", "▘"];
  const top = `${edge}${ends[0]}${"▄".repeat(inner)}${ends[1]}${ground}`;
  const bottom = `${edge}${ends[2]}${"▀".repeat(inner)}${ends[3]}${ground}`;
  return [top, ...body, bottom];
}

// A painted row without its escapes: the words as they stand on the screen.
function plainRow(row) {
  return String(row ?? "").replace(/\x1b(?:\[[0-?]*[ -/]*[@-~]|\][^\x07]*(?:\x07|\x1b\\))/g, "");
}

// A row with part of it selected: the plain words, the chosen cells in
// reverse video. Selected rows give up their colours for the moment, which is
// what a selection looks like everywhere else too.
function selectRow(plain, [from, to], width, useColor) {
  const chars = Array.from(fit(plain, width));
  const before = chars.slice(0, from - 1).join("");
  const chosen = chars.slice(from - 1, to).join("");
  const after = chars.slice(to).join("");
  if (!useColor) return `${before}${chosen}${after}`;
  return `${paint(true, "text", before)}\x1b[7m${paint(true, "text", chosen)}\x1b[27m${paint(true, "text", after)}`;
}

// The question, centred, with its three answers under it. The row in hand
// wears the block; y, a and n are written after each answer for the hand
// that knows them.
export function approvalModal(state, width, rows, useColor) {
  const inner = Math.min(width - 4, 76);
  const subject = wrapText(cleanText(state.approval.subject || "requested action"), inner);
  const choices = [["Allow once", "y"], ["Allow every time this session", "a"], ["Deny", "n"]].filter(([, key]) => !state.approval.keys || state.approval.keys.includes(key));
  const index = state.approvalIndex || 0;
  const lines = [
    paint(useColor, "highlight bold", "allow?"),
    "",
    ...subject.slice(0, Math.max(1, rows - choices.length - 3)).map((line) => paint(useColor, "text", line)),
    "",
    ...choices.map(([label, key], i) => ((state.hover?.startsWith("approval:") ? state.hover === "approval:" + key : i === index) ? paint(useColor, "block bold", ` ${label} `) : paint(useColor, "soft", ` ${label} `)) + paint(useColor, "muted", `  ${key}`)),
  ];
  const top = Math.max(0, Math.floor((rows - lines.length) / 2));
  const left = Math.max(0, Math.floor((width - inner) / 2));
  const out = Array.from({ length: rows }, () => "");
  state.approvalHits = choices.map(([label,key], i) => ({key:"approval:" + key, left:left + 1, right:Math.min(width,left + textWidth(label) + 5), y:top + lines.length - choices.length + i + 1}));
  lines.forEach((line, i) => { if (top + i < rows) out[top + i] = `${" ".repeat(left)}${line}`; });
  return out;
}

// The columns a painted row occupies, escapes not counted.
function paintedWidth(row) {
  return textWidth(String(row ?? "").replace(/\x1b(?:\[[0-?]*[ -/]*[@-~]|\][^\x07]*(?:\x07|\x1b\\))/g, ""));
}

// A transcript row on ruled paper: the words as they were, then the rest of
// the line underlined in the muted ink, faint enough to read as paper.
function ruleRow(row, width) {
  // The underline runs the whole row, words included, in the muted ink where
  // the terminal can colour an underline (SGR 58) and in the text's own ink
  // where it cannot. The ruled paper is the point; the words sit on it.
  const ink = truecolor ? `\x1b[58;2;${palette.muted.join(";")}m` : `\x1b[58;5;${cube(palette.muted)}m`;
  return `\x1b[4m${ink}${fit(row, width).replace(/\x1b\[0m/g, `\x1b[0m\x1b[4m${ink}`)}\x1b[59m\x1b[24m`;
}

// While the machine works the handle breathes: its colours slide toward the
// muted ink and back on a slow sine, a few seconds a cycle, so the pulse
// reads as breathing rather than blinking. Idle, the colours stand still.
// `28s…`, and `· quiet 20s` once nothing has arrived for a while.
export function workingTimer(state, now = Date.now()) {
  const started = state.requestStartedAt || now;
  // Tenths, so the count is visibly running rather than visibly waiting.
  const seconds = (Math.max(0, now - started) / 1000).toFixed(1);
  const quiet = Math.max(0, Math.floor((now - (state.lastRequestEventAt || started)) / 1000));
  return `${seconds}s…${quiet >= 15 && state.status !== "approval" ? ` · quiet ${quiet}s` : ""}`;
}
export const BREATH_MS = 3200;
export function breathingHandle(account, state) {
  const base = Array.isArray(state.handleColors) && state.handleColors.length === Array.from(account).length ? state.handleColors : handleCharacterColors(account);
  if (!state.busy) return base;
  const phase = 0.5 + 0.5 * Math.sin(((state.mascotMs || 0) / BREATH_MS) * Math.PI * 2);
  const k = 0.35 + 0.65 * phase;
  return base.map(([r, g, b]) => [r, g, b].map((v, i) => Math.round(palette.muted[i] + (v - palette.muted[i]) * k)));
}

// The status line under the bar, and where each fact on it starts, so the
// frame can paint it and a click can find the model on it.
function paintedMascot(state, useColor) {
  const pose = mascotRow(state.mascotMs ?? 0, Boolean(state.busy));
  if (!useColor) return pose;
  const ears = pageInk([255, 130, 200]), face = pageInk([120, 220, 255]), nose = pageInk([255, 218, 120]);
  return Array.from(pose).map((ch, i) => `${i < 2 || ch === '.' ? ears : ch === '>' ? nose : face}${ch}`).join('') + color.reset + color.ground;
}

// A word in its brand: the maker's ink, made readable on this page, or the
// black-and-white chip. A leading mark (an emoji) keeps its own colours.
function brandPaint(text, brand, tone) {
  if (!brand) return paint(true, tone, text);
  const mark = brand.mark && text.startsWith(`${brand.mark} `) ? `${brand.mark} ` : "";
  const word = text.slice(mark.length);
  // Exact even under Slab, whose page inks snap to its sixteen hues: Claude's
  // orange would come out yellow. Readable against the page where it is known.
  const ground = followsSlab ? pageBackground : palette.background;
  const ink = brand.chip ? `${bg([0, 0, 0])}${exact([255, 255, 255])}`
    : exact(ground ? readableRGB(brand.ink, ground, { truecolor }) : brand.ink);
  return `${mark}${ink}${word}${color.reset}${color.ground}`;
}

// Keep model IDs copyable. Only the maker's word takes its brand treatment.
function modelInk(label, ground, restore) {
  if (!/^(?:(?:openai|anthropic)\/)?(?:gpt|claude|opus|sonnet|haiku|fable)\b/i.test(label)) return label;
  const ink = rgb => exact(ground ? readableRGB(rgb, ground, {truecolor}) : rgb);
  return label.replace(/[a-z]+|\d+(?:[.-]\d+)*|[^a-z\d]+/gi, word => {
    if (/^gpt$/i.test(word)) return bg([0, 0, 0]) + exact([255, 255, 255]) + word + restore;
    if (/^claude$/i.test(word)) return ink(engineBrand("claude").ink) + word + restore;
    if (/^\d/.test(word)) return ink([110, 211, 238]) + word + restore;
    if (/^[a-z]/i.test(word) && !/^(openai|anthropic)$/i.test(word)) return ink([214, 165, 255]) + word + restore;
    return word;
  });
}

function statusFact(name, text, state, useColor) {
  if (!useColor) return text;
  if (name === "workspace" || name === "score") {
    return paint(true, "muted", text);
  }
  // The engine and the model in their maker's colours (brand.mjs).
  if (name === "model") {
    const styled = modelInk(text, followsSlab ? pageBackground : palette.background, "\x1b[49m" + color.ground + color.soft);
    const model = styled === text ? brandPaint(text, modelBrand(text), "soft") : paint(true, "soft", styled);
    return state.busy && (state.mascotMs || 0) % BREATH_MS < BREATH_MS / 2 ? "\x1b[1m" + model + "\x1b[22m" : model;
  }
  if (name === "engine") return brandPaint(text, engineBrand(state.providerSettings?.backend), "edit");
  const activity = state.status === "offline" ? "error"
    : state.recoveryNotice || state.connectionNotice || state.status === "connecting" ? "run" : "status";
  const tone = { engine: "edit", media: "handle", mode: state.mode === "local" ? "status" : "inbox", inbox: "run bold", activity }[name] || "soft";
  return paint(true, tone, text);
}

function spendHelp(state) {
  const { spend } = state;
  if (!spend?.tokens) return "Tokens used on this thread";
  return `${spend.tokens.toLocaleString("en-US")} tokens on this thread${spend.billed ? ` · $${spend.usd.toFixed(spend.usd < 0.01 ? 4 : 2)} billed` : ""}`;
}
function statusSpend(text, useColor) {
  return paint(useColor, "muted", text);
}

// The build's hash as the badge the prompt and Rax wear: its own colour on
// dark paper, the commit's words scrolling through its width.
const buildTicker = createBuildTicker();
const BADGE_PAPER = [0x14, 0x19, 0x1e];
function paintTicker(state, useColor) {
  const cells = buildTicker(state.buildCommit, state.buildNote, state.nowMs ?? Date.now(), true)
    .map((cell) => cell && textWidth(cell.ch) !== 1 ? { ...cell, ch: "•" } : cell);
  if (!useColor) return cells.map((cell) => cell?.ch || " ").join("");
  return bg(BADGE_PAPER) + cells.map((cell) => cell ? exact(cell.rgb) + cell.ch : " ").join("") + color.reset + color.ground;
}

function deploymentLabel(state) {
  const stage = ["", "preparing", "copying", "installing", "restarting", "verifying"][state.deployPhase];
  const release = state.release;
  const age = release ? Date.now() - release.at : Infinity;
  if (release && age < (["live", "failed"].includes(release.stage) ? 30000 : 900000)) {
    const step = { check: "checking", push: "pushing", deploy: stage || "deploying", verify: "verifying", live: "live", failed: "failed" }[release.stage];
    if (step) return "AC " + step + (release.stage === "live" ? " " + String(release.commit || "").slice(0, 7) : "");
  }
  return stage ? "AC " + stage : "";
}

// A little piano for the status bar: one cell a semitone, upper half-blocks for
// the sharps' row and lower for the naturals', lit while a note is held.
// "♪ Violin ▀▄▀▄…" — the name is the click target for the voice picker.
const KEYBOARD_NAMES = ["C", "C#", "D", "D#", "E", "F", "F#", "G", "G#", "A", "A#", "B"];
const SHARP_CELL = [false, true, false, true, false, false, true, false, true, false, true, false];
export function voiceStrip(state, width, useColor) {
  const held = state.heldNotes || new Set();
  const base = 12 * ((state.octave ?? 4) + 1);
  const cells = [];
  for (let i = 0; i < 12; i += 1) {
    const lit = held.has(base + i);
    const sharp = SHARP_CELL[i];
    if (!useColor) { cells.push(lit ? "*" : sharp ? "▀" : "▄"); continue; }
    const ink = lit ? "[38;2;255;100;0m" : sharp ? "[38;2;120;100;150m" : "[38;2;235;225;245m";
    cells.push(ink + (sharp ? "▀" : "▄") + color.reset + color.ground);
  }
  return { text: cells.join(""), width: 12, label: "♪" };
}
export function proStatus(state, width, useColor, shape = state.layout || {}, position = null) {
  // The score is a page icon beside the folder, wherever the folder sits.
  const listed = shape.status || ["handle", "workspace", "media", "model", "activity"];
  const scored = state.scorePath && !listed.includes("score")
    ? (listed.includes("workspace") ? listed.flatMap((n) => n === "workspace" ? [n, "score"] : [n]) : [...listed, "score"])
    : listed;
  // The voice rides after whatever the layout lists, unless the layout names it.
  const status = state.voiceAvailable === false || scored.includes("voice") ? scored : [...scored, "voice"];
  // Mail and Laer share the space before the meter, down to two icons.
  const showButtons = state.chatStatus !== undefined || messagesOnStatus(state);
  const live = state.liveChannel ? "LIVE" : "";
  const liveSpace = live ? textWidth(live) + 2 : 0;
  const buttonSpace = liveSpace + (showButtons ? textWidth(mailAndChat.at(-1).join("  ")) + 2 : 0);
  const printer = state.canPrinter ? "🖨️" : "";
  // RAX: the cockpit for flying your drone in rax (rax-cockpit.mjs), a tag
  // flush right beside the printer, there whenever the floor is free.
  const rax = state.canRax && width >= 48 ? "◈" : "";
  const update = updateLabel(state.update);
  // At rest the build is a ticker in the hash's own width (build-ticker.mjs),
  // when the build came with its commit's words; otherwise the hash and its age.
  const ticking = !update && !deploymentLabel(state) && state.buildCommit && state.buildNote?.hash === state.buildCommit;
  const release = ticking ? state.buildCommit : clipText(update || deploymentLabel(state) || buildLabel(state, width - 25), Math.max(8, width - 16));
  const releaseSpace = release ? textWidth(release) + 1 : 0;
  const printerSpace = (printer ? textWidth(printer) + 1 : 0) + (rax ? textWidth(rax) + 1 : 0);
  const separator = shape.separator ?? " · ";
  const account = state.account || "";
  const model = state.modelLabel || state.model || state.providerSettings?.model || "";
  const engine = state.providerSettings?.backend || "";
  const queuedInbox = (state.queued || []).filter((line) => line?.inbox).length;
  // The handle becomes the piece's route once there is one: @jeffrey/jumpo.
  const slug = state.pieceSlug || (state.profile?.name !== "pro" && state.medium === "piece" && state.piece ? String(state.piece).replace(/\.[a-z0-9]+$/, "") : "");
  const route = account.startsWith("@") && slug ? `/${slug}` : "";
  // The saved revision rides right after the piece's name, here on the line
  // you look at rather than up on the preview card.
  const version = route && state.pieceVersion ? ` v${state.pieceVersion}` : "";
  // 🤖 while an agent is linked to the handle (agent-link.mjs), as the prompt
  // and rax mark it.
  const agent = state.agents > 0 && account.startsWith("@") ? ` ${AGENT_MARK}` : "";
  const plain = {
    handle: account + route + version + agent,
    workspace: state.workspace ? `📁 ${clipText(fishPath(state.workspace), Math.max(8, Math.floor(width / 3)))}` : "",
    score: state.scorePath ? (shape.scoreIcon || "📄") : "",
    model,
    engine: engine ? `${engineBrand(engine)?.mark ? `${engineBrand(engine).mark} ` : ""}${providerLabel(engine)}` : "",
    mode: state.mode === "local" ? "local" : "remote",
    // The media file the session has its hands on, by its own name.
    media: state.media ? `${state.media.glyph} ${clipText(state.media.name, Math.max(12, Math.floor(width / 3)))}` : "",
    // The little guy dances on the line while the machine has the floor, and
    // beside him the seconds, the way Claude Code counts them.
      activity: state.quitUntil > Date.now() ? (state.busy ? "Esc again to stop" : "Esc again to quit") : state.recoveryNotice || state.connectionNotice || (state.busy ? mascotRow(state.mascotMs ?? 0, true) : state.selection && !state.selection.active ? "selected · Enter copies · Esc clears" : state.flash && state.flash.until > Date.now() ? state.flash.text : state.status === "connecting" ? "connecting…" : state.status === "offline" ? "offline" : state.scrollOffset ? `${state.scrollOffset} lines above · End latest` : ""),
    inbox: queuedInbox ? `${queuedInbox} inbox queued` : "",
    // The typing voice and its keys. Shown once a voice or concert mode is chosen, and offered as ♪ before.
    voice: state.concert ? `♪ ${state.voice?.name || "voice"} · oct ${state.octave} ${"x".repeat(12)}` : state.voiceAvailable === false ? "" : state.voice ? `♪ ${clipText(state.voice.name, 18)} ${"x".repeat(12)}` : "♪",
    // The open room's word (networkChatFrame): a notice, or how to post.
    chat: state.chatStatus ? clipText(cleanText(state.chatStatus), Math.max(12, width - 20)) : "",
  };
  const muted = (text) => paint(useColor, "muted", text);
  // When the line is short of room, the facts that matter least go first —
  // the engine, then the place, then the model, then the handle — so what
  // the machine is doing is the last thing to be cut.
  const keep = new Set(status);
  // The thread's cost holds its corner; the place and the engine give way first.
  const meter = state.recoveryNotice ? [] : spendParts(state, width - 5);
  const spend = meter.map((part) => part.text).join(" · ");
  const reserve = (spend ? textWidth(spend) + 3 : 0) + buttonSpace + printerSpace + releaseSpace;
  const measure = () => [...keep].reduce((n, name) => (plain[name] ? n + textWidth(plain[name]) + (n ? textWidth(separator) : 0) : n), 1) + reserve;
  // The file in focus is never cut: it is what the card is showing.
  for (const name of ["engine", "score", "workspace", "model", "mode", "inbox", ...(state.chatStatus ? ["media"] : []), "chat", ...(printer && !state.recoveryNotice ? [] : ["handle"])]) {
    if (measure() <= width - 1) break;
    keep.delete(name);
  }
  // On a narrow live terminal, give up whole cells before cutting a
  // control in half. The cost can still move out of the way below.
  if (live) {
    for (const name of ["voice", "handle", "media", "activity"]) {
      if (measure() - (spend ? textWidth(spend) + 3 : 0) <= width - 1) break;
      keep.delete(name);
    }
  }
  const spans = [];
  let line = " ";
  let x = 1;
  for (const name of status) {
    if (!keep.has(name)) continue;
    const text = plain[name] || "";
    if (!text) continue;
    if (spans.length) {
      // The page icon hugs the folder it belongs to.
      const gap = name === "score" ? " " : separator;
      line += muted(gap);
      x += textWidth(gap);
    }
    spans.push({ name, x, width: textWidth(text) });
    // The controls underline under the mouse: the model, and the media file.
    const hovered = (name === "handle" && state.hover === "profile") || (name === "model" && state.hover === "model") || (name === "engine" && state.hover === "provider") || (name === "media" && state.hover === "media") || (name === "score" && state.hover === "score") || (name === "activity" && state.hover === "activity");
    // While the machine works the handle breathes: bright, then muted, on the
    // dance clock — a pulse you can see from across the room.
    let fact;
    if (name === "voice") {
      // ♪ and the voice by name, then the strip of keys.
      const strip = voiceStrip(state, 12, useColor), words = text.slice(0, text.length - 12 - (text.length > 1 ? 0 : 0));
      fact = text === "♪" ? paint(useColor, state.hover === "voice" ? "highlight" : "soft", "♪") : paint(useColor, state.concert ? "highlight" : "soft", text.slice(0, -12)) + strip.text;
    } else if (name === "activity" && !(state.quitUntil > Date.now()) && state.busy && !state.recoveryNotice && !state.connectionNotice) {
      fact = paintedMascot(state, useColor) + statusFact(name, text.slice(MASCOT_ROW_WIDTH), state, useColor);
    } else if (name === "handle" && text.startsWith("@")) {
      fact = coloredHandle(account, breathingHandle(account, state), useColor)
        + (route ? paint(useColor, "highlight", route) : "")
        + (version ? paint(useColor, "muted", version) : "") + agent;
    } else {
      fact = statusFact(name, text, state, useColor);
    }
    line += hovered && useColor ? `\x1b[4m${fact.replace(/\x1b\[0m/g, "\x1b[0m\x1b[4m")}\x1b[24m` : fact;
    x += textWidth(text);
  }
  // What this thread has cost, flush right: tokens always, dollars when the
  // provider billed them.
  const meterEnd = width - 1 - printerSpace - releaseSpace;
  const spendFits = spend && x + 3 + buttonSpace + textWidth(spend) <= meterEnd;
  const buttonsEnd = spendFits ? meterEnd - textWidth(spend) - 2 : meterEnd;
  // Keep LIVE visible even if a long activity or media name fills the row.
  if (live && x + liveSpace > buttonsEnd) {
    x = Math.max(0, buttonsEnd - liveSpace);
    line = fit(line, x);
    while (spans.length && spans.at(-1).x + spans.at(-1).width > x) spans.pop();
  }
  const buttons = showButtons && messageButtons(state, x + 2 + liveSpace, buttonsEnd, useColor);
  if (live) {
    const at = (buttons ? buttons.spans[0].x - 2 : buttonsEnd) - textWidth(live);
    const red = [210, 16, 54], white = [255, 255, 255];
    const over = state.hover === "broadcast";
    const badge = useColor ? bg(over ? white : red) + exact(over ? red : white)
      + "\x1b[1m" + live + color.reset + color.ground : live;
    line += " ".repeat(at - x) + badge;
    spans.push({ name: "broadcast", x: at, width: textWidth(live) });
    x = at + textWidth(live);
  }
  if (buttons) {
    line += " ".repeat(buttons.spans[0].x - x) + buttons.line;
    spans.push(...buttons.spans);
    x = buttonsEnd;
  }
  if (spendFits) {
    line += " ".repeat(meterEnd - x - textWidth(spend));
    let at = meterEnd - textWidth(spend);
    meter.forEach((part, index) => {
      if (index) { line += statusSpend(" · ", useColor); at += 3; }
      const lit = state.hover === part.name;
      const fact = statusSpend(part.text, useColor);
      line += lit && useColor ? `\x1b[4m${fact.replace(/\x1b\[0m/g, "\x1b[0m\x1b[4m")}\x1b[24m` : fact;
      spans.push({ name: part.name, x: at, width: textWidth(part.text) });
      at += textWidth(part.text);
    });
    x = meterEnd;
  }
  let controlsStart = meterEnd;
  if (release) {
    // Keep live status visible even when a long activity line fills the row.
    if (x > meterEnd) {
      line = fit(line, meterEnd);
      x = paintedWidth(line);
      while (spans.length && spans.at(-1).x + spans.at(-1).width > x) spans.pop();
    }
    line += " ".repeat(Math.max(1, meterEnd + 1 - x)) + (update ? paint(useColor, "highlight", release) : ticking ? paintTicker(state, useColor) : paintBuild(release, state, useColor));
    if (update && state.update.kind !== "installing") spans.push({ name: "update", x: meterEnd + 1, width: textWidth(release) });
    controlsStart += releaseSpace;
    x = controlsStart;
  }
  if (rax && x <= controlsStart) {
    const accent = state.hover === "rax" ? [255, 95, 175] : [0, 175, 150];
    const badge = useColor ? exact(accent) + rax + color.reset + color.ground : rax;
    line += " ".repeat(controlsStart + 1 - x) + badge;
    spans.push({name: "rax", x: controlsStart + 1, width: textWidth(rax)});
    x = controlsStart + 1 + textWidth(rax);
  }
  const printerAt = controlsStart + (rax ? textWidth(rax) + 1 : 0);
  if (printer && x <= printerAt) {
    line += " ".repeat(printerAt + 1 - x) + paint(useColor, state.hover === "printer" ? "block bold" : "highlight bold", printer);
    spans.push({name: "printer", x: printerAt + 1, width: textWidth(printer)});
  }
  // `ticking`: the build ticker is on this line, so the frame wants drawing again soon (tui.mjs).
  return { line, spans, ticking: Boolean(ticking && release) };
}

const compact = (n) => n >= 1e6 ? `${(n / 1e6).toFixed(1)}M` : n >= 1e3 ? `${(n / 1e3).toFixed(1)}k` : `${n}`;
// These are percentages used, not remaining. Use the reported durations;
// accounts need not have the same quota windows. An expired reading is unknown.
function codexUsageText(limits) {
  const windows = [limits?.primary, limits?.secondary].flatMap((window, index) => {
    if (!Number.isFinite(window?.usedPercent) || (Number.isFinite(window.resetsAt) && window.resetsAt * 1000 <= Date.now())) return [];
    const minutes = window.windowDurationMins;
    const label = !Number.isFinite(minutes) || minutes <= 0 ? (index ? "secondary" : "primary")
      : minutes % 1440 === 0 ? `${minutes / 1440}d`
      : minutes % 60 === 0 ? `${minutes / 60}h` : `${minutes}m`;
    return [`${label} ${Math.max(0, Math.round(window.usedPercent))}%`];
  });
  return windows.length ? `codex ${windows.join(" · ")} used` : "codex usage unavailable";
}

// The thread's meter as named parts, so each can be pointed at: the tokens
// (and dollars) spent, and the account's braincells.
function spendParts(state, width) {
  const { spend, braincells, codexRateLimits, providerSettings } = state;
  const parts = [];
  if (spend?.tokens) {
    const usd = spend.usd;
    parts.push({ name: "spend", text: spend.billed ? `${compact(spend.tokens)} tok · $${usd < 0.01 ? usd.toFixed(4) : usd < 1 ? usd.toFixed(3) : usd.toFixed(2)}` : `${compact(spend.tokens)} tok` });
  }
  const backend = providerSettings?.backend;
  const account = backend === "codex" ? { name: "usage", text: codexUsageText(codexRateLimits) }
    : backend === "ac" && Number.isFinite(braincells) ? { name: "braincells", text: `${Math.max(0, Math.round(braincells)).toLocaleString("en-US")} 🧠` } : null;
  if (account) {
    // Keep the account meter when the terminal cannot fit both counters.
    if (textWidth([...parts, account].map((part) => part.text).join(" · ")) > width) return [account];
    parts.push(account);
  }
  return parts;
}
const spendText = (state, width) => spendParts(state, width).map((part) => part.text).join(" · ");

export function transcriptLineCount(state, columns = 80, rows = 24, useColor = true) {
  const width = Math.max(32, columns), height = Math.max(10, rows);
  const side = state.screen || state.qr;
  const qr = useColor && side && width >= side.width + 24 && height - 5 >= side.height ? side : null;
  return state.entries.reduce((count, entry) => count + entryLines(entry, qr ? width - qr.width - 2 : width - 2, false).length, 0);
}

// What a press on the status bar's row reaches: the handle opens the profile,
// the model its settings, the engine the provider menu, the meter the wallet.
function statusAction(state, columns, x, shape) {
  const hit = proStatus(state, Math.max(32, columns), false, shape).spans.find((span) => (["voice", "update", "printer", "rax", "broadcast", "amail", "messages", "handle", "model", "engine", "media", "score", "spend", "braincells", "usage"].includes(span.name) || (span.name === "activity" && state.busy)) && x >= span.x + 1 && x <= span.x + (span.name === 'handle' ? textWidth(state.account || '') : span.width));
  return hit ? (hit.name === 'handle' ? state.account?.startsWith('@') ? 'profile' : '' : hit.name === "engine" ? "provider" : hit.name) : "";
}

// Terminal mouse coordinates are one-based, like the displayed header row.
export function headerAction(state, columns, rows, x, y) {
  if (state.amail || columns < 32 || rows < 10) return "";
  if (state.chat && !proLayout(state) && !state.chat.open && !state.settings && !state.about && !state.dropdown && !state.approval && state.eggName &&
      y === 2) {
    const buttons = messageButtons(state, 0, columns - 1, false);
    return buttons.spans.find(span => x > span.x && x <= span.x + span.width)?.name || "";
  }
  if (state.chat?.open) {
    if (y === 2) {
      const tab = roomTabs(state.chat).find(tab => x >= tab.x && x < tab.x + tab.label.length);
      if (tab) return "room:" + tab.room;
    }
    const link = state.chatHits?.find(hit => hit.y === y && x >= hit.left && x <= hit.right);
    if (link) return "open:" + link.url;
    // The status bar keeps its places to click under the room too.
    const shape = chatShape(state);
    const statusRow = rows - (shape.bottom.length - 1 - shape.bottom.lastIndexOf("status"));
    return y === statusRow ? statusAction({ ...state, chatStatus: chatStatus(state) }, columns, x, shape) : "";
  }
  if (state.approval) return state.approvalHits?.find(hit => hit.y === y && x >= hit.left && x <= hit.right)?.key || "";
  if (state.walletPausedAt && !state.settings && !state.about && !state.dropdown && state.topUpHits?.some(hit => hit.y === y && x >= hit.left && x <= hit.right)) return "braincells";
  if (!state.settings && !state.about && !state.dropdown) {
    const option = state.askHits?.find(hit => hit.y === y && x >= hit.left && x <= hit.right);
    if (option) return option.key;
  }
  const egg = eggLabel(state);
  const button = clipText(updateLabel(state.update), Math.max(0, columns - textWidth(egg) - 3));
  if ((!proLayout(state) || state.desktop || state.desktopProsePrompt) && button && state.update.kind !== "installing" && !state.about && !state.settings && !state.dropdown && y === 1 && x >= 1 && x <= textWidth(button)) return "update";
  if (egg && !state.dropdown && y === 1 && x >= columns - textWidth(egg) && x < columns) return "session-id";
  // Pro draws no header and no model controls. The one thing to click is the
  // model on the status line, which opens the settings drawer.
  if (proLayout(state)) {
    const shape = { bottom: ["gap", "bar", "gap", "status"], ...(state.layout || {}) };
    // An open drop-down owns the mouse: a row of it picks, anywhere else closes.
    const g = dropdownGeometry(state, Math.max(32, columns), Math.max(10, rows), shape);
    if (g) {
      const row = y - 1 - g.top - 1;
      if (row >= 0 && row < g.count && x >= g.x + 1 && x <= g.x + g.boxWidth) return `pick:${g.start + row}`;
      return "dismiss";
    }
    const letterhead = letterheadAction(state, x, y);
    if (letterhead) return letterhead;
    const row = shape.bottom.lastIndexOf("status");
    if (row < 0 || y !== rows - (shape.bottom.length - 1 - row)) return "";
    return statusAction(state, columns, x, shape);
  }
  if(y===rows-2){const hit=modelControls(state,columns).find(c=>x>=c.x&&x<c.x+c.width);return hit?.action||"";}
  if(!state.settings){const letterhead=letterheadAction(state,x,y);if(letterhead)return letterhead;}
  if(state.settings){
    const {count,start}=drawerWindow(state.settings,rows);
    const first=rows-5-count+1;
    if(y>=first&&y<first+count&&x>=2&&x<columns)return `choice:${start+y-first}`;
  }
  if(y!==rows-3)return "";
  const mode = state.mode === "local" ? "LOCAL" : "REMOTE";
  const rightWidth = textWidth(`${mode} · ${String(state.status || "ready").toUpperCase()}`);
  const room = Math.max(0, columns - 3 - rightWidth);
  const titleWidth = textWidth(TITLE);
  if (room >= titleWidth && x >= 2 && x < 2 + titleWidth) return "about";
  const account = state.account || "";
  const handleAt = 2 + titleWidth + 2;
  if (account.startsWith("@") && textWidth(`${TITLE}  ${account}`) <= room
      && x >= handleAt && x < handleAt + textWidth(account)) return "profile";
  return "";
}
