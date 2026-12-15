// apps — Aesthetic Computer downloads
import { glyphs, ascent } from "../lib/chunky-font.mjs";

export const nohud = true;
const source = "https://tangled.org/aesthetic.computer/core/tree/main/apple";
const store = id => "https://apps.apple.com/app/id" + id;
const aesel = platform => "https://aesthetic.computer/api/download?app=aesel&latest=" + platform;

// Nine pixels square, drawn at 2x. The same icon follows an app across platforms.
const computer = [[255, 174, 214], [0x0fe,0x101,0x145,0x101,0x139,0x101,0x0fe,0x010,0x07c]];
const donkey = [[164, 211, 255], [0x082,0x0c6,0x0ee,0x07c,0x054,0x07c,0x082,0x0aa,0x07c]];
const piano = [[255, 223, 124], [0,0x1ff,0x155,0x155,0x155,0x101,0x145,0x1ff,0]];
const slab = [[185, 165, 255], [0,0x01e,0x073,0x1c7,0x11d,0x175,0x1d8,0x070,0]];
const paintbrush = [[161, 237, 176], [0x003,0x007,0x00e,0x01c,0x038,0x040,0x0e0,0x0e0,0x1c0]];
const quilt = [[255, 174, 126], [0x0ee,0x1ff,0x1bb,0x1ff,0x0ee,0x1ff,0x1bb,0x1ff,0x0ee]];
const fighter = [[255, 152, 159], [0x010,0x038,0x010,0x093,0x07c,0x010,0x028,0x044,0x0c6]];
const choir = [[131, 228, 229], [0x0fe,0x101,0x101,0x155,0x101,0x0fe,0x028,0x030,0x020]];

const apps = [
  [computer, "AC Desktop", "Mac / universal", "desktop"],
  [computer, "AC Native", "Mac / Swift source", source],
  [computer, "AC Native", "iPhone + iPad / App Store", store(6450940883)],
  [computer, "AC Mobile", "Android / debug APK", "https://github.com/whistlegraph/aesthetic-computer/releases/tag/android-v1.1.0"],
  [computer, "AC OS", "PC / USB image", "os"],
  [computer, "AC Tapes", "Apple TV / source", source + "/tvos-tapes"],
  [donkey, "Aesel", "Mac / Apple silicon", aesel("mac")],
  [donkey, "Aesel", "Windows x64 / unsigned beta", aesel("windows")],
  [donkey, "Aesel Terminal", "Mac + Linux + Windows", "https://aesel.app/#install"],
  [donkey, "Aesel", "iPhone / Swift source", source + "/aesel"],
  [piano, "Menu Band", "Mac / App Store", store(6767311903)],
  [slab, "Slab", "Mac / download", "https://aesthetic.computer/slab"],
  [paintbrush, "No Paint", "iPhone + iPad / App Store", store(1107427275)],
  [quilt, "Finger Quilt", "iPhone / App Store", store(1153451161)],
  [fighter, "oskiewar", "iPhone + iPad / App Store", store(6802477398)],
  [choir, "Choir", "iPhone / App Store", store(6822165424)],
];

const row = 29, gap = 4;
let scroll, active, press, columns, left, top, width, height, limit;

export function boot() {
  scroll = 0;
  active = -1;
  press = null;
}

function clamp(n) {
  return Math.max(0, Math.min(limit, Math.round(n)));
}

const back = -2;
function hit({ x, y }) {
  if (x >= left && x < left + 46 && y >= top - 18 && y < top) return back;
  const col = Math.floor((x - left) / (width + gap));
  const dy = y - top + scroll;
  if (y < top || y >= top + height || col < 0 || col >= columns ||
      (x - left) % (width + gap) >= width || dy % row >= row - gap) return -1;
  const index = Math.floor(dy / row) * columns + col;
  return index < apps.length ? index : -1;
}

export function paint({ screen, display, ink, wipe }) {
  const paper = [27, 20, 42];
  wipe(...paper);
  columns = screen.width >= 320 ? 2 : 1;
  width = Math.min(180, Math.floor((screen.width - 10 + gap) / columns) - gap);
  left = Math.floor((screen.width - columns * (width + gap) + gap) / 2);
  const content = Math.ceil(apps.length / columns) * row - gap;
  top = (display?.safeTop || 0) + 18;
  height = Math.max(1, screen.height - top - 5 - (display?.safeBottom || 0));
  limit = Math.max(0, content - height);
  top += Math.max(0, Math.floor((height - content) / 2));
  scroll = clamp(scroll);
  apps.forEach(([[color, icon], title, detail], index) => {
    const x = left + (index % columns) * (width + gap);
    const hot = active === index;
    const y = top + row * Math.floor(index / columns) - scroll + (hot && press ? 1 : 0);
    if (y + row <= top || y >= top + height) return;
    const w = width, h = row - gap;
    ink(...(hot ? [255, 255, 255] : color))
      .box(x + 2, y, w - 4, h, "fill")
      .box(x, y + 2, w, h - 4, "fill")
      .box(x + 1, y + 1, w - 2, h - 2, "fill");
    const pen = ink(...paper);
    const inset = width >= 136 ? 28 : 4;
    for (let j = 0; inset === 28 && j < icon.length; j++) {
      for (let i = 0; i < 9; i++) {
        if (icon[j] & (256 >> i)) pen.box(x + 5 + i * 2, y + 4 + j * 2, 2, 2, "fill");
      }
    }
    pen.write(title, { x: x + inset, y: y + 4 });
    // Use the badge font's exact advances so the letters stay separated.
    let cursor = x + inset;
    const small = ink(61, 39, 77);
    for (const ch of detail) {
      const [w, h, dx, dy, advance, rows] = glyphs[ch];
      for (let j = 0; j < h; j++) {
        for (let i = 0; i < w; i++) {
          if (rows[j] & (128 >> i)) small.box(cursor + dx + i, y + 14 + ascent - h - dy + j, 1, 1, "fill");
        }
      }
      cursor += advance;
    }
    if (width >= 145) for (let i = -3; i <= 3; i++) ink(...paper).box(x + w - 6 - Math.abs(i), y + 12 + i, 2, 1, "fill");
  });
  if (limit) {
    ink(...paper).box(0, 0, screen.width, top, "fill")
      .box(0, top + height, screen.width, screen.height - top - height, "fill");
    const thumb = Math.max(5, Math.floor(height * height / content));
    ink(255, 174, 214).box(screen.width - 3, top + Math.round(scroll / limit * (height - thumb)), 2, thumb, "fill");
  }
  const link = ink(...(active === back ? [255, 174, 214] : [255, 255, 255]));
  for (let i = -3; i <= 3; i++) link.box(left + Math.abs(i), top - 10 + i, 2, 1, "fill");
  link.write("apps", { x: left + 9, y: top - 14 });
  return false;
}

export function act({ event: e, jump, needsPaint }) {
  const last = active, offset = scroll, down = press;
  function open(index) {
    if (index === back) return jump("prompt");
    const target = apps[index][3];
    jump(target.startsWith("https:") ? "out:" + target : target);
  }
  if (e.is("move") && !press) active = hit(e);
  if (e.is("touch")) {
    active = hit(e);
    press = { x: e.x, y: e.y, scroll, index: active };
  }
  if (e.is("draw") && press) {
    if (Math.hypot(e.x - press.x, e.y - press.y) > 3) press.index = -1;
    if (press.index === -1) {
      active = -1;
      scroll = clamp(press.scroll + press.y - e.y);
    }
  }
  if (e.is("lift") && press) {
    const index = press.index;
    press = null;
    active = -1;
    if (index !== -1 && hit(e) === index) open(index);
  }
  if (e.is("scroll")) {
    scroll = clamp(scroll + e.y);
    press = null;
    active = -1;
  }
  if (e.is("keyboard:down:escape") || e.is("keyboard:down:backspace")) jump("prompt");
  if (e.is("keyboard:down:enter") && active >= 0) open(active);
  const step = e.is("keyboard:down:arrowdown") ? columns : e.is("keyboard:down:arrowup") ? -columns :
    e.is("keyboard:down:arrowright") ? 1 : e.is("keyboard:down:arrowleft") ? -1 : 0;
  if (step) {
    active = active < 0 ? 0 : Math.max(0, Math.min(active + step, apps.length - 1));
    const y = Math.floor(active / columns) * row;
    scroll = clamp(Math.min(y, Math.max(scroll, y + row - gap - height)));
  }
  if (last !== active || offset !== scroll || down !== press || e.is("reframed")) needsPaint();
}

export function meta() {
  return { title: "Apps", desc: "Get Aesthetic Computer, Aesel and other apps." };
}
