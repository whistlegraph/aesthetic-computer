// Lay out a piece's rows in its own framebuffer. Bounds are document-relative
// AC pixels and can also position native controls through dom.placeControls.
const buttonKinds = new Set(["play", "download", "share", "upload", "button", "danger", "nav"]);
const colors = {
  bg: [25, 24, 30], text: [255, 244, 222], muted: [194, 184, 197], rule: [89, 82, 97],
  play: [163, 237, 175], download: [185, 215, 255], share: [223, 196, 255],
  upload: [255, 206, 120], danger: [255, 181, 182], focus: [255, 255, 255],
};

function wrap(value, width, measure) {
  const lines = [];
  for (const part of value.split(/\r?\n/)) {
    let line = "";
    for (const word of part.split(/\s+/)) {
      if (line && measure(line + " " + word) <= width) { line += " " + word; continue; }
      if (line) lines.push(line);
      line = "";
      for (const char of word) {
        if (line && measure(line + char) > width) { lines.push(line); line = ""; }
        line += char;
      }
    }
    lines.push(line);
  }
  return lines;
}

export function layoutPixelControls({ text, screen }, doc) {
  const width = Math.min(screen.width, doc.width);
  const pad = Math.max(4, Math.min(12, Math.floor(width / 24)));
  const column = Math.max(1, Math.min(440, width - 2 * pad));
  const left = Math.floor((width - column) / 2), right = left + column;
  const scale = Math.max(1, Math.round(doc.em / 9));
  const boxes = [];
  let y = pad;
  for (const row of doc.lines) {
    const first = row[0].kind;
    if (first === "file" || first === "heading" || first === "title") y += 6;
    let x = left, height = 0;
    for (const entry of row) {
      const { kind } = entry;
      const button = buttonKinds.has(kind), bar = kind === "seek" || kind === "meter";
      const size = scale * (kind === "title" ? 2 : 1);
      const measure = str => text.width(str) * size;
      const inset = button ? 5 * scale : 0;
      const glyph = (kind === "play" || kind === "download") ? 9 * scale : 0;
      const available = Math.max(1, column - 2 * inset - glyph);
      const lines = wrap(entry.text, available, measure);
      const textWidth = Math.max(0, ...lines.map(measure));
      const w = bar || kind === "file" || kind === "title" ? column :
        Math.min(column, Math.max(button ? doc.target : 1, textWidth + 2 * inset + glyph));
      const lineH = 11 * size;
      const interactive = button || kind === "link" || kind === "file" || kind === "seek";
      const h = Math.max(interactive ? doc.target : 1, bar ? 6 : lines.length * lineH + (button ? 4 : 0));
      if (x > left && x + w > right) { x = left; y += height + 4; height = 0; }
      boxes.push({ ...entry, x, y, w, h, lines, size, lineH, glyph, inset });
      x += w + 5; height = Math.max(height, h);
    }
    y += height + (first === "muted" ? 2 : 4);
  }
  return { boxes, height: y + pad, left, column };
}

export function paintPixelDocument({ ink, wipe, screen }, layout, doc, view) {
  const system = doc?.colors;
  const bg = system?.[0] || colors.bg, fg = system?.[1] || colors.text;
  const focus = system?.[2] || colors.focus;
  wipe(...bg);
  if (!layout) {
    ink(...fg).write("Loading...", { x: 8, y: 22 });
    return;
  }
  for (const box of layout.boxes) {
    const { x, w, h, kind, key, lines, size, lineH, glyph, inset } = box;
    const y = box.y - view.scroll;
    if (y + h + 4 < 0 || y - 4 >= screen.height) continue;
    const button = buttonKinds.has(kind);
    const accent = system?.[1] || colors[kind] || fg;
    let color = fg;
    if (kind === "file") ink(...(system?.[1] || colors.rule)).box(x, y - 4, w, 1);
    if (kind === "seek" || kind === "meter") {
      const cy = y + Math.floor(h / 2);
      const inset = kind === "seek" ? 3 : 0;
      const length = Math.max(0, w - 2 * inset - 1);
      const fill = Math.round(length * Math.min(1, Math.max(0, box.fraction || 0)));
      ink(...(system?.[1] || colors.muted)).box(x + inset, cy - 1, length + 1, 3);
      ink(...(system?.[2] || colors.play)).box(x + inset, cy - 1, fill, 3);
      if (kind === "seek") ink(...(system?.[2] || colors.play)).box(x + fill, cy - 4, 7, 9);
    } else {
      if (button) {
        ink(...accent).box(x, y, w, h);
        const filled = kind === "play" || kind === "upload";
        if (!filled) ink(...bg).box(x + 1, y + 1, w - 2, h - 2);
        color = filled ? bg : accent;
      } else if (kind === "muted") color = system?.[1] || colors.muted;
      else if (kind === "error") color = system?.[1] || colors.danger;
      else if (kind === "link") color = system?.[1] || colors.download;
      const ty = y + Math.max(0, Math.floor((h - lines.length * lineH) / 2));
      if (glyph) {
        const gx = x + inset, gy = y + Math.floor(h / 2) - 3;
        const icon = ink(...color);
        if (kind === "download") icon.box(gx + 2, gy, 1, 4).box(gx + 1, gy + 3, 3, 1).box(gx + 2, gy + 4, 1, 1).box(gx, gy + 6, 5, 1);
        else if (box.text === "Pause") icon.box(gx, gy, 2, 6).box(gx + 3, gy, 2, 6);
        else icon.box(gx, gy, 1, 7).box(gx + 1, gy + 1, 1, 5).box(gx + 2, gy + 2, 1, 3).box(gx + 3, gy + 3, 1, 1);
      }
      for (let i = 0; i < lines.length; i++) {
        ink(...color).write(lines[i], { x: x + inset + glyph, y: ty + i * lineH, size });
      }
    }
    if (key === view.focus) ink(...focus).box(x - 2, y - 2, w + 4, h + 4, "outline");
  }
  if (layout.height > screen.height) {
    const h = Math.max(4, Math.floor(screen.height * screen.height / layout.height));
    const top = Math.round((screen.height - h) * view.scroll / (layout.height - screen.height));
    ink(...(system?.[1] || colors.muted)).box(screen.width - 2, top, 2, h);
  }
}
