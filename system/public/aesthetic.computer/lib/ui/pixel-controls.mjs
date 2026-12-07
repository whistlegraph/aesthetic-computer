// Paint the faces of native controls using the piece's integer AC coordinates.
// Text, event handling and layout stay with the control in the browser.
const inkColor = [25, 24, 30];
const playColor = [163, 237, 175];
const downloadColor = [185, 215, 255];
const paper = [255, 244, 222];

export function paintPixelControls({ ink }, controls) {
  for (const { kind, x, y, w, h, focused, fraction, showPause, iconX, iconY } of controls) {
    if (focused) ink(255).box(x - 2, y - 2, w + 4, h + 4, "outline");
    if (kind === "seek") {
      const cy = y + Math.floor(h / 2);
      const inset = Math.min(3, Math.floor(w / 2));
      const start = x + inset, length = w - 2 * inset;
      const thumb = start + Math.round(length * fraction);
      ink(...paper).box(start, cy - 1, length, 3);
      ink(...playColor).box(start, cy - 1, thumb - start, 3);
      ink(...playColor).box(thumb - inset, cy - 4, 2 * inset + 1, 9);
      continue;
    }
    const isPlay = kind === "play";
    const edge = isPlay ? playColor : kind === "download" ? downloadColor : paper;
    ink(...edge).box(x, y, w, h);
    if (!isPlay) ink(...inkColor).box(x + 1, y + 1, w - 2, h - 2);
    if (iconX === undefined) continue;
    if (isPlay && showPause) {
      ink(...inkColor).box(iconX - 2, iconY - 2, 2, 5).box(iconX + 1, iconY - 2, 2, 5);
    } else if (isPlay) {
      ink(...inkColor).box(iconX - 2, iconY - 3, 1, 7).box(iconX - 1, iconY - 2, 2, 5)
        .box(iconX + 1, iconY - 1, 1, 3).box(iconX + 2, iconY, 1, 1);
    } else {
      ink(...edge).box(iconX, iconY - 3, 1, 4).box(iconX - 1, iconY, 3, 1)
        .box(iconX, iconY + 1, 1, 1).box(iconX - 2, iconY + 3, 5, 1);
    }
  }
}
