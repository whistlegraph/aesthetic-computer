// Lay out a piece's rows in its own framebuffer. Bounds are document-relative
// AC pixels and can also position native controls through dom.placeControls.
const buttonKinds = new Set(["play", "download", "share", "upload", "button", "danger", "nav"]);
export const pixelControlColors = {
  bg: [25, 24, 30], text: [255, 244, 222], muted: [194, 184, 197], rule: [89, 82, 97],
  play: [163, 237, 175], download: [185, 215, 255], share: [223, 196, 255],
  upload: [255, 206, 120], danger: [255, 181, 182], focus: [255, 255, 255],
};

// Folded cloth, a gold drawstring and two hanging cord ends.
const pouch = [
  "....cc..cc..c...", ".....ccsccscc...", "......ccsccc....", ".....gggggggg...",
  "...gg..gggg..gg.", "...g..cccccc..g.", "..g..ccccsscc..g", "....cccccssscc..",
  "...cccccccssscc.", "..ccccccccssscc.", "..ccsccccccsscc.", "..ccsccccccsscc.",
  "..ccssccccssssc.", "...ccsssssssscc.", "....cccccccccc..", "......cccccc....",
];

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
  const left = pad, column = Math.max(1, width - 2 * pad);
  const scale = Math.max(1, Math.round(doc.em / 9));
  const gap = 10;
  const columns = Math.max(1, Math.floor((column + gap) / (260 * scale + gap)));
  const cards = [], boxes = [];
  function measureBox(entry, availableWidth) {
    const { kind } = entry;
    const button = buttonKinds.has(kind), bar = kind === "seek" || kind === "meter";
    const size = scale * (kind === "title" ? 2 : 1);
    const measure = str => text.width(str) * size;
    const inset = button ? 5 * scale : 0;
    const glyph = (kind === "play" || kind === "download") ? 9 * scale : kind === "nav" ? 16 * scale : 0;
    const lines = wrap(entry.text, Math.max(1, availableWidth - 2 * inset - glyph), measure);
    const natural = Math.max(0, ...lines.map(measure)) + 2 * inset + glyph;
    const w = bar || kind === "file" || kind === "title" ? availableWidth :
      Math.min(availableWidth, Math.max(button ? doc.target : 1, natural));
    const lineH = 11 * size;
    const interactive = button || kind === "link" || kind === "file" || kind === "seek";
    const h = Math.max(interactive ? doc.target : 1, bar ? 6 : lines.length * lineH + (button ? 4 : 0));
    return { ...entry, w, h, lines, size, lineH, glyph, inset };
  }
  function rowAt(entries, startY, left, width) {
    let x = left, y = startY, height = 0, start = boxes.length;
    const align = () => {
      for (let i = start; i < boxes.length; i++) boxes[i].y = y + Math.floor((height - boxes[i].h) / 2);
    };
    for (const entry of entries) {
      const remaining = left + width - x;
      const box = measureBox(entry, entry.kind === "title" && remaining >= 48 * scale ? remaining : width);
      if (x > left && x + box.w > left + width) {
        align(); x = left; y += height + 4; height = 0; start = boxes.length;
      }
      boxes.push({ ...box, x, y });
      x += box.w + 5; height = Math.max(height, box.h);
    }
    align();
    return y + height;
  }

  function fileListItem(lines, y) {
    const [name, detail, actions] = lines;
    const buttons = actions.map(entry => measureBox(entry, column));
    const actionWidth = buttons.reduce((w, box) => w + box.w, 0) + 5 * (buttons.length - 1);
    const nameWidth = column - actionWidth - 12;
    if (nameWidth >= Math.max(110 * scale, column * 0.37)) {
      const file = measureBox(name[0], nameWidth), info = measureBox(detail[0], nameWidth);
      boxes.push({ ...file, x: left, y }, { ...info, x: left, y: y + file.h });
      const height = Math.max(file.h + info.h, ...buttons.map(box => box.h));
      let x = left + column - actionWidth;
      for (const box of buttons) {
        boxes.push({ ...box, x, y: y + Math.floor((height - box.h) / 2) });
        x += box.w + 5;
      }
      y += height + 5;
      lines = lines.slice(3);
    }
    for (const row of lines) y = rowAt(row, y, left, column) + (row[0].kind === "muted" ? 2 : 4);
    return y;
  }

  function fileGridRow(files, y) {
    const inset = 8, span = (column + gap) / columns;
    let actionsY = y;
    const tiles = files.map(([name, detail], index) => {
      const x = left + Math.floor(index * span);
      const w = left + Math.floor((index + 1) * span) - gap - x;
      const innerWidth = w - 2 * inset;
      const detailsY = rowAt(name, y + inset, x + inset, innerWidth);
      actionsY = Math.max(actionsY, rowAt(detail, detailsY, x + inset, innerWidth) + 5);
      return { x, y, w, waveform: name[0].waveform, peaks: name[0].peaks, playing: name[0].playing };
    });
    const waveY = actionsY;
    if (tiles.some(tile => tile.waveform)) actionsY += 22;
    let bottom = actionsY;
    for (const [index, tile] of tiles.entries()) {
      let nextY = actionsY;
      for (const row of files[index].slice(2)) {
        nextY = rowAt(row, nextY, tile.x + inset, tile.w - 2 * inset) + 4;
      }
      bottom = Math.max(bottom, nextY);
    }
    for (const tile of tiles) cards.push({ ...tile, waveY, h: bottom - y + inset - 4 });
    return bottom + inset - 4 + gap;
  }

  let y = pad;
  for (let i = 0; i < doc.lines.length;) {
    const row = doc.lines[i], first = row[0];
    if (first.kind === "file" && first.rowCount) {
      const files = [];
      while (files.length < columns && doc.lines[i]?.[0].rowCount) {
        const count = doc.lines[i][0].rowCount;
        files.push(doc.lines.slice(i, i + count));
        i += count;
      }
      y = columns === 1 ? fileListItem(files[0], y + 6) : fileGridRow(files, y + 2);
    } else {
      if (first.kind === "heading" || first.kind === "title") y += 9;
      y = rowAt(row, y, left, Math.min(column, 600 * scale)) + (first.kind === "muted" ? 2 : 4);
      i++;
    }
  }
  return { boxes, cards, height: y + pad, left, column };
}

export function paintPixelDocument({ ink, wipe, screen }, layout, doc, view, palette = pixelControlColors, topInset = 0) {
  const colors = palette;
  const system = doc?.colors;
  const bg = system?.[0] || palette.bg, fg = system?.[1] || colors.text;
  const focus = system?.[2] || colors.focus;
  wipe(...bg);
  if (!layout) {
    ink(...fg).write("Loading...", { x: 8, y: Math.max(22, topInset) });
    return;
  }
  for (const card of layout.cards) {
    const y = topInset + card.y - view.scroll;
    if (y + card.h < topInset || y >= screen.height) continue;
    ink(...(system?.[1] || palette.rule)).box(card.x, y, card.w, card.h, "outline");
    if (card.peaks?.length) {
      const center = topInset + card.waveY - view.scroll + 9;
      const width = card.w - 16, n = card.peaks.length;
      const wave = ink(...(system?.[1] || colors.play));
      for (let i = 0; i < n; i++) {
        const x = Math.floor(i * width / n), next = Math.floor((i + 1) * width / n);
        const half = Math.round(Math.sqrt(card.peaks[i] / 255) * 8);
        wave.box(card.x + 8 + x, center - half, Math.max(1, next - x - 1), half * 2 + 1);
      }
    }
    if (card.playing) ink(...(system?.[2] || colors.play)).box(card.x, y, 2, card.h);
  }
  for (const box of layout.boxes) {
    const { x, w, h, kind, key, lines, size, lineH, glyph, inset } = box;
    const y = topInset + box.y - view.scroll;
    if (y + h + 4 < topInset || y - 4 >= screen.height) continue;
    const button = buttonKinds.has(kind);
    const accent = system?.[1] || colors[kind] || fg;
    let color = fg;
    if (kind === "file" && !layout.cards.length) {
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
      } else if (button) {
        ink(...accent).box(x, y, w, h);
        const filled = kind === "play" || kind === "upload";
        if (!filled) ink(...bg).box(x + 1, y + 1, w - 2, h - 2);
        color = filled ? bg : accent;
      } else if (kind === "muted") color = system?.[1] || colors.muted;
      else if (kind === "error") color = system?.[1] || colors.danger;
      else if (kind === "link") color = system?.[1] || colors.download;
      const ty = y + Math.max(0, Math.floor((h - lines.length * lineH + (button ? 3 * size : 0)) / 2));
      if (glyph) {
        const gx = x + inset, gy = y + Math.floor((h - 7) / 2);
        const icon = ink(...color);
        if (kind === "nav") {
          const dot = Math.max(1, Math.floor(glyph / 16));
          const left = x + Math.floor((w - 16 * dot) / 2), top = y + Math.floor((h - 16 * dot) / 2);
          const threads = { c: system?.[1] || colors.play, s: system?.[1] || colors.muted, g: system?.[2] || colors.upload };
          for (const [row, pixels] of pouch.entries()) {
            for (let col = 0; col < pixels.length; col++) {
              const thread = threads[pixels[col]];
              if (thread) ink(...thread).box(left + col * dot, top + row * dot, dot, dot);
            }
          }
        } else if (kind === "download") icon.box(gx + 2, gy, 1, 4).box(gx + 1, gy + 3, 3, 1).box(gx + 2, gy + 4, 1, 1).box(gx, gy + 6, 5, 1);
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
  if (topInset) ink(...bg).box(0, 0, screen.width, topInset);
  const visibleHeight = screen.height - topInset;
  if (layout.height > visibleHeight) {
    const h = Math.max(4, Math.floor(visibleHeight * visibleHeight / layout.height));
    const top = topInset + Math.round((visibleHeight - h) * view.scroll / (layout.height - visibleHeight));
    ink(...(system?.[1] || colors.muted)).box(screen.width - 2, top, 2, h);
  }
}
