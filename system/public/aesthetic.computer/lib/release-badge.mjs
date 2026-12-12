import { glyphs, ascent } from "./chunky-font.mjs";

// Pixel positions for the same little release badge on the prompt and in Rax.
export const deploySteps = ["preparing", "copying", "installing", "restarting", "verifying"];

function ageOf(date, now) {
  const minutes = Math.floor((now - Date.parse(date)) / 60000);
  if (!Number.isFinite(minutes)) return "";
  if (minutes < 1) return "just now";
  if (minutes < 60) return minutes + "m ago";
  if (minutes < 1440) return Math.floor(minutes / 60) + "h ago";
  return Math.floor(minutes / 1440) + "d ago";
}

const colors = {
  age: [0x83dae0, 0x21606c],
  count: [0xc8f56a, 0x3f6a10],
  author: [0xffa6da, 0x843764],
  subject: [0xffeac2, 0x493b30],
};

export function createReleaseBadge() {
  const pause = 1800, msPerPixel = 75;
  let previousHash, scrolling = false, glyphs = [], length = 0, started = 0;
  return function paint(hash, commit, width, time, advance, draw, dark = true) {
    if (commit?.hash !== hash) commit = null;
    const changed = hash !== previousHash || Boolean(commit) !== scrolling;
    const lap = pause + length * msPerPixel;
    if (changed || (scrolling && time - started >= lap)) {
      // Refresh the age and message at the hash. Changing their widths while
      // scrolling moves all the following letters under the reader's eye.
      started = changed ? time : time - ((time - started) % lap);
      previousHash = hash;
      scrolling = Boolean(commit);
      glyphs = [];
      length = 0;
      const add = (run, role) => {
        for (const ch of run) {
          const w = advance(ch);
          glyphs.push({ ch, x: length, w, role });
          length += w;
        }
      };
      add(hash, "hash");
      if (commit) {
        const age = ageOf(commit.date, Date.now());
        const name = (commit.author || "").replace(/^https?:\/\//, "").replace(/^prompt\.ac\/(?=@)/, "");
        // How many updates went out in the last 24 hours, this one included.
        if (commit.today > 1) add("  " + commit.today + " today", "count");
        if (age) add((commit.today > 1 ? " " : "  ") + age, "age");
        if (name) add(" " + (name === "Jeffrey Alan Scudder" ? "@jeffrey" : name), "author");
        if (commit.message) add(" " + commit.message.trim().slice(0, 180), "subject");
        length += 10;
      }
    }
    // Pause on the hash each lap. The next copy enters before the last leaves.
    const t = (time - started) % (pause + length * msPerPixel);
    const offset = commit ? Math.max(0, Math.floor((t - pause) / msPerPixel)) : 0;
    for (const start of offset ? [-offset, length - offset] : [0]) {
      for (const { ch, x, w, role } of glyphs) {
        const left = start + x;
        if (left >= width) break;
        if (left + w > 0 && ch !== " ") draw(ch, left, colors[role]?.[dark ? 0 : 1], x);
      }
    }
  };
}

// The hash's own colour: its first six hex digits as a hue, each letter
// shaded on a slow wave with a bright band passing across. `i` is where the
// letter stands in the line (the marquee's fourth word to `draw`), so the
// band travels with the text. A terminal draws the same ink a cell at a time
// (aesel/src/build-ticker.mjs).
export function hashInk(hash, lit = true) {
  const hex = (hash || "").replace(/[^0-9a-f]/gi, "").padEnd(6, "8").slice(0, 6);
  const rgb = [0, 2, 4].map(i => parseInt(hex.slice(i, i + 2), 16));
  const peak = Math.max(...rgb, 1);
  const base = rgb.map(v => lit ? 110 + Math.round(v / peak * 120) : 18 + Math.round(v / peak * 92));
  return function ink(i, time) {
    const band = Math.max(0, Math.cos((i * .9 - time / 160) * .5)) ** 6;
    const shade = .7 + .3 * Math.sin(i * 1.7 + time / 900);
    const [r, g, b] = base.map(v => Math.round(v * shade + ((lit ? 255 : Math.min(255, v * 2.1)) - v * shade) * band));
    return (r << 16) | (g << 8) | b;
  };
}

export const badgeHeight = 11;
const glyphOf = ch => glyphs[ch] || glyphs["?"];
const advance = ch => glyphOf(ch)[4];
export const badgeWidth = text => 4 + Array.from(text).reduce((n, ch) => n + advance(ch), 0);
export const updateLabel = (phase, label) => label || deploySteps[phase - 1] || "updating";
export const updateSlotWidth = Math.max(...[...deploySteps, "update ready", "reloading"].map(badgeWidth));

// All surfaces draw the same MatrixChunky8 rows. Rectangles use top-left
// coordinates. Depth orders the outline, paper, shadow and face on the Rax HUD.
export function createVersionBadge() {
  const marquee = createReleaseBadge();
  return function paint({ text, hash = text, commit, time, dark = true, behind, hover }, rect) {
    const width = badgeWidth(text), lit = dark || behind || hover;
    const border = behind ? (hover ? 0xffa532 : 0xdc821e) : hover ? 0x465464 : dark ? 0x28323c : 0x606878;
    const paper = behind ? (hover ? 0x6e4619 : 0x50320f) : hover ? 0x232a32 : dark ? 0x14191e : 0xfffdec;
    rect(0, 0, width, badgeHeight, border, 3);
    rect(1, 1, width - 2, badgeHeight - 2, paper, 2);
    const tint = hashInk(hash, Boolean(lit));
    function letter(ch, left, ink, i) {
      const face = ink ?? tint(i, time);
      const [w, h, dx, dy, , rows] = glyphOf(ch);
      for (let row = 0; row < h; row++) {
        const y = 2 + ascent - h - dy + row;
        for (let col = 0; col < w;) {
          if (!(rows[row] & (128 >> col))) { col++; continue; }
          const start = col++;
          while (col < w && (rows[row] & (128 >> col))) col++;
          const x = 2 + left + dx + start, end = x + col - start;
          for (const shift of [1, 0]) {
            const from = Math.max(2, x + shift), to = Math.min(width - 2, end + shift);
            if (from < to && y + shift < badgeHeight - 1)
              rect(from, y + shift, to - from, 1, shift ? (lit ? 0x05070a : 0xffffff) : face, shift);
          }
        }
      }
    }
    marquee(text, commit, width - 4, time, advance, letter, lit);
  };
}
