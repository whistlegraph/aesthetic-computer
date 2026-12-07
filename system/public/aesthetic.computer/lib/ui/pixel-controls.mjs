// Lay out a piece's rows in its own framebuffer. Bounds are document-relative
// AC pixels and can also position native controls through dom.placeControls.
const buttonKinds = new Set(["play", "download", "share", "upload", "button", "danger", "nav"]);
export const pixelControlColors = {
  bg: [25, 24, 30], text: [255, 244, 222], muted: [194, 184, 197], rule: [89, 82, 97],
  play: [163, 237, 175], download: [185, 215, 255], share: [223, 196, 255],
  upload: [255, 206, 120], danger: [255, 181, 182], focus: [255, 255, 255],
};

function wrap(value, width, measure) {
  if (!value.includes("\n") && measure(value) <= width) return [value];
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
  const pad = Math.max(8, Math.min(16, Math.floor(width / 18)));
  const column = Math.max(1, Math.min(440, width - 2 * pad));
  const left = Math.floor((width - column) / 2), right = left + column;
  const scale = Math.max(1, Math.round(doc.em / 9));
  const boxes = [];
  function measureBox(entry, availableWidth) {
    const { kind } = entry;
    const button = buttonKinds.has(kind), bar = kind === "seek" || kind === "meter";
    const size = scale * (kind === "title" ? 2 : 1);
    const measure = str => text.width(str) * size;
    const inset = button ? 5 * scale : 0;
    const glyph = (kind === "play" || kind === "download") ? 9 * scale : kind === "nav" && entry.text === "Sack" ? 14 * scale : 0;
    const lines = wrap(entry.text, Math.max(1, availableWidth - 2 * inset - glyph), measure);
    const natural = Math.max(0, ...lines.map(measure)) + 2 * inset + glyph;
    const w = bar || kind === "file" || kind === "title" ? availableWidth :
      Math.min(availableWidth, Math.max(button ? doc.target : 1, natural));
    const lineH = 11 * size;
    const interactive = button || kind === "link" || kind === "file" || kind === "seek";
    const h = Math.max(interactive ? doc.target : 1, bar ? 6 : lines.length * lineH + (button ? 4 : 0));
    return { ...entry, w, h, lines, size, lineH, glyph, inset };
  }
  function rowAt(entries, startY) {
    let x = left, y = startY, height = 0, start = boxes.length;
    const align = () => {
      for (let i = start; i < boxes.length; i++) boxes[i].y = y + Math.floor((height - boxes[i].h) / 2);
    };
    for (const entry of entries) {
      const box = measureBox(entry, column);
      if (x > left && x + box.w > right) {
        align(); x = left; y += height + 4; height = 0; start = boxes.length;
      }
      if (entry.kind === "nav" && x > left && entry === entries.at(-1)) x = right - box.w;
      boxes.push({ ...box, x, y });
      x += box.w + 5; height = Math.max(height, box.h);
    }
    align();
    return y + height;
  }

  let y = pad;
  for (let i = 0; i < doc.lines.length; i++) {
    const row = doc.lines[i], first = row[0].kind;
    if (first === "file" || first === "heading" || first === "title") y += first === "file" ? 6 : 9;
    // A file's name and byte count share the row with its actions when both fit.
    if (first === "file" && doc.lines[i + 1]?.[0].kind === "muted" && doc.lines[i + 2]?.every(e => buttonKinds.has(e.kind))) {
      const actions = doc.lines[i + 2].map(e => measureBox(e, column));
      const actionWidth = actions.reduce((w, box) => w + box.w, 0) + 5 * (actions.length - 1);
      const nameWidth = column - actionWidth - 12;
      if (nameWidth >= Math.max(110 * scale, column * 0.37)) {
        const file = measureBox(row[0], nameWidth), details = measureBox(doc.lines[i + 1][0], nameWidth);
        boxes.push({ ...file, x: left, y }, { ...details, x: left, y: y + file.h });
        const height = Math.max(file.h + details.h, ...actions.map(box => box.h));
        let x = right - actionWidth;
        for (const box of actions) {
          boxes.push({ ...box, x, y: y + Math.floor((height - box.h) / 2) });
          x += box.w + 5;
        }
        y += height + 5; i += 2; continue;
      }
    }
    y = rowAt(row, y) + (first === "muted" ? 2 : 4);
  }
  return { boxes, height: y + pad, left, column };
}

export function paintPixelDocument({ ink, wipe, screen }, layout, doc, view, palette = pixelControlColors, topInset = 0) {
  const colors = palette;
  const system = doc?.colors;
  const bg = system?.[0] || palette.bg, fg = system?.[1] || colors.text;
  const focus = system?.[2] || colors.focus;
  wipe(...(system?.[0] || palette.ground || bg));
  if (!layout) {
    ink(...fg).write("Loading...", { x: 8, y: Math.max(22, topInset) });
    return;
  }
  const edge = layout.left - 5;
  ink(...bg).box(edge, 0, layout.column + 10, screen.height);
  if (!system && palette.stripe) {
    ink(...palette.stripe).box(edge - 2, 0, 1, screen.height).box(edge + layout.column + 11, 0, 1, screen.height);
  }
  for (const box of layout.boxes) {
    const { x, w, h, kind, key, lines, size, lineH, glyph, inset } = box;
    const y = topInset + box.y - view.scroll;
    if (y + h + 4 < topInset || y - 4 >= screen.height) continue;
    const button = buttonKinds.has(kind);
    const accent = system?.[1] || colors[kind] || fg;
    let color = fg;
    if (kind === "file") {
      ink(...(system?.[1] || palette.rule)).box(layout.left, y - 4, layout.column, 1);
      if (box.playing) ink(...(system?.[1] || colors.play)).box(x - 4, y, 2, h);
    }
    if (kind === "seek" || kind === "meter") {
      const cy = y + Math.floor(h / 2);
      const inset = kind === "seek" ? 3 : 0;
      const length = Math.max(0, w - 2 * inset - 1);
      const fill = Math.round(length * Math.min(1, Math.max(0, box.fraction || 0)));
      ink(...(system?.[1] || colors.muted)).box(x + inset, cy - 1, length + 1, 3);
      ink(...(system?.[2] || colors.play)).box(x + inset, cy - 1, fill, 3);
      if (kind === "seek") ink(...(system?.[2] || colors.play)).box(x + fill, cy - 4, 7, 9);
    } else {
      if (kind === "nav") {
        color = system?.[1] || colors.upload;
        ink(...(system?.[1] || palette.rule)).box(layout.left, y + h + 2, layout.column, 1);
      } else if (button) {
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
        if (kind === "nav") icon.box(gx, gy - 1, 5, 2).box(gx, gy + 1, 10, 6);
        else if (kind === "download") icon.box(gx + 2, gy, 1, 4).box(gx + 1, gy + 3, 3, 1).box(gx + 2, gy + 4, 1, 1).box(gx, gy + 6, 5, 1);
        else if (box.text === "Pause") icon.box(gx, gy, 2, 6).box(gx + 3, gy, 2, 6);
        else icon.box(gx, gy, 1, 7).box(gx + 1, gy + 1, 1, 5).box(gx + 2, gy + 2, 1, 3).box(gx + 3, gy + 3, 1, 1);
      }
      for (let i = 0; i < lines.length; i++) {
        ink(...color).write(lines[i], { x: x + inset + glyph, y: ty + i * lineH, size });
      }
    }
    if (key === view.hover && key !== view.focus && button) ink(...accent).box(x + 2, y + h + 1, w - 4, 1);
    if (key === view.focus) ink(...focus).box(x - 2, y - 2, w + 4, h + 4, "outline");
  }
  if (topInset) ink(...(system?.[0] || palette.ground || bg)).box(0, 0, screen.width, topInset);
  const visibleHeight = screen.height - topInset;
  if (layout.height > visibleHeight) {
    const h = Math.max(4, Math.floor(visibleHeight * visibleHeight / layout.height));
    const top = topInset + Math.round((visibleHeight - h) * view.scroll / (layout.height - visibleHeight));
    ink(...(system?.[1] || colors.muted)).box(screen.width - 2, top, 2, h);
  }
}
