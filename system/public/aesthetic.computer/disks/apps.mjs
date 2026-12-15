// apps — Aesthetic Computer downloads
import { glyphs, ascent } from "../lib/chunky-font.mjs";

const source = "https://tangled.org/aesthetic.computer/core/tree/main/apple";
const store = id => "https://apps.apple.com/app/id" + id;
const aesel = platform => "https://aesthetic.computer/api/download?app=aesel&latest=" + platform;

// Nine pixels square, drawn at integer scales. The same icon follows an app across platforms.
const computer = [[255, 174, 214], [0x0fe,0x101,0x145,0x101,0x139,0x101,0x0fe,0x010,0x07c]];
const mobile = [computer[0], [0x07c,0x082,0x092,0x082,0x0aa,0x082,0x0ba,0x082,0x07c]];
const usb = [computer[0], [0x07c,0x054,0x07c,0x0fe,0x082,0x0aa,0x082,0x082,0x07c]];
const tapes = [computer[0], [0x044,0x028,0x0fe,0x101,0x121,0x139,0x121,0x101,0x0fe]];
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
  [mobile, "AC Native", "iPhone + iPad / App Store", store(6450940883)],
  [mobile, "AC Mobile", "Android / debug APK", "https://github.com/whistlegraph/aesthetic-computer/releases/tag/android-v1.1.0"],
  [usb, "AC OS", "PC / USB image", "os"],
  [tapes, "AC Tapes", "Apple TV / source", source + "/tvos-tapes"],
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

const { floor, min, max } = Math;
const darkInk = [24, 18, 39];
let scroll, active, press, columns, left, top, width, height, limit, row, gap;

export function boot() {
  scroll = 0;
  active = -1;
  press = null;
  columns = 0;
}

function clamp(n) {
  return max(0, min(limit, Math.round(n)));
}

function hit({ x, y }) {
  const col = floor((x - left) / (width + gap));
  const dy = y - top + scroll;
  if (y < top || y >= top + height || col < 0 || col >= columns ||
      (x - left) % (width + gap) >= width || dy % row >= row - gap) return -1;
  const index = floor(dy / row) * columns + col;
  return index < apps.length ? index : -1;
}

function measure(text) {
  let width = 0;
  for (const ch of text) width += glyphs[ch][4];
  return width;
}

function chunky(pen, text, x, y, scale = 1) {
  for (const ch of text) {
    const [w, h, dx, dy, advance, rows] = glyphs[ch];
    for (let j = 0; j < h; j++) {
      for (let i = 0; i < w; i++) {
        if (rows[j] & (128 >> i)) pen.box(x + (dx + i) * scale, y + (ascent - h - dy + j) * scale, scale, scale, "fill");
      }
    }
    x += advance * scale;
  }
}

function layout(screen, display) {
  // Keep the first visible app in view across rotations and changes of density.
  const first = columns ? floor(scroll / row) * columns : 0;
  const previous = columns, stride = row;
  const margin = screen.width >= 564 ? 8 : 5;
  columns = screen.width >= 564 ? 4 : screen.width >= 280 ? 2 : 1;
  const rows = Math.ceil(apps.length / columns);
  // The prompt HUD's back hint reaches y=30. Leave the bottom corner clear too.
  top = (display?.safeTop || 0) + (screen.width >= 120 && screen.height >= 80 ? 33 : 18);
  // Compact rows can sit beside the bottom-right HUD when the text ends early.
  const besideCorner = screen.width / columns >= 174 && screen.height / rows < 60;
  const bottom = (display?.safeBottom || 0) + (besideCorner ? 5 : min(30, floor(screen.height / 6)));
  height = max(1, screen.height - top - bottom);
  const available = floor((height + 2) / rows);
  gap = available >= 40 ? 6 : available >= 28 ? 4 : 2;
  width = min(244, floor((screen.width - 2 * margin + gap) / columns) - gap);
  left = floor((screen.width - columns * (width + gap) + gap) / 2);
  row = max(width < 112 ? 36 : 24, min(116, available));
  const content = rows * row - gap;
  limit = max(0, content - height);
  top += max(0, floor((height - content) / 2));
  if (columns !== previous || row !== stride) {
    scroll = floor((active >= 0 ? active : first) / columns) * row;
    press = null;
  }
  scroll = clamp(scroll);
  return content;
}

export function paint({ screen, display, ink, wipe, dark }) {
  const paper = dark ? [16, 16, 24] : [240, 240, 245];
  const detailInk = dark ? [192, 193, 212] : [68, 66, 90];
  wipe(...paper);
  const content = layout(screen, display);
  const h = row - gap;
  const stacked = h >= 60 && width >= 112;
  const large = stacked && h >= 78;
  const labelHeight = large ? 32 : stacked ? 23 : width < 112 ? 28 : 18;
  const scale = stacked
    ? min(6, floor((h - labelHeight - 2) / 11))
    : h >= 37 && width >= 160 ? 3 : 2;
  const side = scale * 11;
  apps.forEach(([[color, icon], title, detail], index) => {
    const x = left + (index % columns) * (width + gap);
    const hot = active === index;
    const y = top + row * floor(index / columns) - scroll + (hot && press ? 1 : 0);
    if (y + h <= top || y >= top + height) return;
    const cx = x + floor(width / 2);
    if (hot) ink(...color).box(x, y, width, h, "fill");
    const drawIcon = stacked || width >= 132;
    const iy = y + floor((h - side - (stacked ? labelHeight : 0)) / 2);
    if (drawIcon) {
      const ix = stacked ? cx - floor(side / 2) : x;
      const tile = ink(...(hot ? darkInk : color));
      tile.box(ix + 2, iy, side - 4, side, "fill")
        .box(ix, iy + 2, side, side - 4, "fill")
        .box(ix + 1, iy + 1, side - 2, side - 2, "fill");
      const pen = ink(...(hot ? color : darkInk));
      for (let j = 0; j < icon.length; j++) {
        for (let i = 0; i < 9; i++) {
          if (icon[j] & (256 >> i)) pen.box(ix + (1 + i) * scale, iy + (1 + j) * scale, scale, scale, "fill");
        }
      }
    }
    const tx = x + (drawIcon ? side + 5 : 2);
    const ty = stacked ? iy + side + 4 : y + floor((h - labelHeight) / 2);
    const titleInk = ink(...(dark && !hot ? color : darkInk));
    if (large) chunky(titleInk, title, cx - measure(title), ty, 2);
    else if (width < 90) chunky(titleInk, title, tx, ty);
    else titleInk.write(title, { x: stacked ? cx - title.length * 3 : tx, y: ty });
    const detailY = ty + (large ? 19 : 10);
    const pen = ink(...(hot ? darkInk : detailInk));
    if (width < 112) {
      const lines = detail.replace("Mac + Linux + Windows", "Mac + Linux / Windows").split(" / ");
      lines.forEach((line, i) => chunky(pen, line, tx, detailY + i * 10));
    } else {
      chunky(pen, detail, stacked ? cx - floor(measure(detail) / 2) : tx, detailY);
    }
  });
  if (limit) {
    ink(...paper).box(0, 0, screen.width, top, "fill")
      .box(0, top + height, screen.width, screen.height - top - height, "fill");
    const thumb = max(5, floor(height * height / content));
    ink(...detailInk).box(screen.width - 3, top + Math.round(scroll / limit * (height - thumb)), 2, thumb, "fill");
  }
  return false;
}

export function act({ event: e, jump, needsPaint }) {
  const last = active, offset = scroll, down = press;
  function open(index) {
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
