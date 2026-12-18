// No Paint Classic used two 64 × 16 targets on desktop and two
// 128 × 64 targets on touch. Use CSS pixels for the minimum hit sizes
// while keeping the layout, hit tests and bitmap in the same AC grid.
export function noPaintLayout({ width, height }, painting, display = {}) {
  const touch = display.coarsePointer;
  const unit = display.subdivisions > 0 ? display.subdivisions : 2;
  const px = n => Math.ceil(n / unit);
  const clamp = (n, lo, hi) => Math.min(hi, Math.max(lo, Math.round(n)));
  const landscape = width >= height * 1.25;
  const wanted = touch
    ? landscape ? px(60) : clamp(width / 4, px(80), px(144))
    : clamp(height / 18, px(36), px(60));
  const bottom = Math.max(1, Math.min(wanted, Math.floor(height / 4)));
  const side = clamp(height / 4, px(84), Math.min(px(144), Math.floor(width / 5)));
  const fit = (w, h) => painting ? Math.min(w / painting.width, h / painting.height) : w * h;
  // On a phone turned sideways, move the targets to the right if it
  // buys more room. A wide existing painting can still prefer the bottom.
  const rail = touch && landscape && side > 0 &&
    fit(width - side, height) > fit(width, height - bottom);
  const surface = { x: 0, y: 0, w: Math.max(1, width - (rail ? side : 0)),
    h: Math.max(1, height - (rail ? 0 : bottom)) };
  const bar = rail ? { x: surface.w, y: 0, w: side, h: height }
    : { x: 0, y: surface.h, w: width, h: bottom };
  const length = rail ? bar.h : touch ? width : Math.min(width, bottom * 8);
  const gap = length > 8 ? Math.min(4, Math.max(1, px(4))) : 0;
  const half = Math.floor((length - gap) / 2);
  const x = Math.floor((width - length) / 2);
  const no = rail ? { ...bar, h: half } : { x, y: bar.y, w: half, h: bottom };
  const paint = rail ? { ...bar, y: half + gap, h: length - half - gap }
    : { ...no, x: x + half + gap, w: length - half - gap };
  // Round only the final bounds. A 1.9× fit should not drop back to 1×.
  const scale = painting ? fit(surface.w, surface.h) : 1;
  const w = painting ? clamp(painting.width * scale, 1, surface.w) : surface.w;
  const h = painting ? clamp(painting.height * scale, 1, surface.h) : surface.h;
  const stage = { x: Math.floor((surface.w - w) / 2), y: Math.floor((surface.h - h) / 2), w, h };
  return { surface, bar, stage, scale, no, paint, rail: Boolean(rail) };
}

// Rasterize the shared AC letters once, then scale their pixels and strokes
// together. Both buttons use the same whole-pixel scale.
const buttonLabelBitmaps = new Map();

function buttonLabelBitmap($, label) {
  const key = `${$.typeface.name}:${label}`;
  if (!buttonLabelBitmaps.has(key)) {
    if (![...label].every((letter) => (letter.trim() === "" || $.typeface.glyphs[letter]))) return null;
    buttonLabelBitmaps.set(key, $.painting(
      $.text.width(label) + 2, $.typeface.blockHeight + 2,
      (p) => p.wipe(0, 0, 0, 0).ink(255).write(label, { x: 1, y: 1 }),
    ));
  }
  return buttonLabelBitmaps.get(key);
}

export function buttonLabelSize($, button, label) {
  return Math.max(1, Math.floor(Math.min(
    button.box.h * 0.72 / ($.typeface.blockHeight + 2),
    button.box.w * 0.94 / ($.text.width(label) + 2),
  )));
}

export function paintDecisionButton($, button, label, flavor = "no", labelSize) {
  const active = button.down || button.over;
  const fill = flavor === "paint" || flavor === "done"
    ? active ? [18, 103, 46] : [26, 127, 58]
    : flavor === "back"
      ? active ? [146, 62, 6] : [175, 78, 10]
      : active ? [155, 20, 34] : [185, 30, 43];
  // AC's outline sits *outside* the hit box. At a window edge that pixel
  // is clipped. Inset the color instead, keeping both fills on the GPU.
  const { x, y, w, h } = button.box;
  $.ink(255).box(button.box, "fill");
  if (w < 3 || h < 3) return;
  $.ink(fill).box(x + 1, y + 1, w - 2, h - 2, "fill");
  const bitmap = buttonLabelBitmap($, label);
  if (!bitmap) return;
  $.paste(bitmap,
    Math.round(button.box.x + (button.box.w - bitmap.width * labelSize) / 2),
    Math.round(button.box.y + (button.box.h - bitmap.height * labelSize) / 2),
    labelSize);
}


// The brush owns its display name (e.g. rect is Box). Media brushes have
// addresses instead. Keep the credit and selection legible in a small bar.
export function noPaintToolName({ label, slug }) {
  if (!slug.startsWith("np:")) return label || slug;
  const [, source, type, number, frame, step] = slug.split(":");
  if (source.startsWith("@")) {
    const kind = type === "loop" ? "Loop" : "Stamp";
    return [kind, [number, frame].filter(Boolean).join("."), source].filter(Boolean).join(" ");
  }
  if (source === "ac") return (frame === "loop" ? "Loop " : "Painting ") + "#" + number + (step ? " " + step : "");
  return [type, number, frame].filter(Boolean).join(" ");
}

export function paintDecisionText($, layout, tool, status) {
  const { bar, surface, no, paint, rail } = layout;
  const height = $.typeface.blockHeight;
  const space = 6;
  // The runtime's pause glyph occupies the first 12 columns at bottom left.
  const left = 16, right = surface.w - space;
  const statusWidth = $.text.width(status);
  const inBar = !rail && bar.h >= height + 2;
  // Keep a long artist credit with the tool whenever it fits. A narrow
  // desktop still has room for the selected brush and its frame number.
  const available = inBar ? no.x - left - space : surface.w - space * 2;
  if (tool && $.text.width(tool) > available && tool.includes(" @")) {
    const short = tool.split(" @")[0];
    if ($.text.width(short) <= available || $.text.width(tool) > surface.w - space * 2) tool = short;
  }
  const toolWidth = tool ? $.text.width(tool) : 0;
  const y = bar.y + Math.floor((bar.h - height) / 2);
  const text = (label, x, y, overlay = false) => {
    if (overlay) {
      $.ink(0, 0, 0, 175).box(x - 3, y - 2, $.text.width(label) + 6, height + 4, "fill");
    }
    $.ink(255).write(label, { x, y });
  };
  // Never let saving, a nudge or the pause glyph displace the brush.
  const room = inBar && left + toolWidth + space <= no.x;
  const above = surface.h - height - space;
  const toolX = room || rail ? left : space;
  if (tool) text(tool, toolX, room ? y : above, !room);
  if (inBar && right - statusWidth >= paint.x + paint.w + space) {
    text(status, right - statusWidth, y);
  } else if (!tool && room && left + statusWidth + space <= no.x) {
    text(status, left, y);
  } else {
    const beside = !room && right - statusWidth >= (tool ? toolX + toolWidth + 2 * space : left);
    text(status, beside ? right - statusWidth : space, beside ? above : space + 3, true);
  }
}
