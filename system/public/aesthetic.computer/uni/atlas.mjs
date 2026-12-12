import { glyphRows } from "../lib/pixel-font-data.mjs";

const width = 192, height = 30;
// The spare cell after printable ASCII holds the navigation degree mark.
const glyphIndex = ch => ch==="°" ? 95 : ch.charCodeAt(0)-32;

export function makeAtlas() {
  const pixels = new Uint8Array(width * height * 4);

  for (const [char, rows] of Object.entries({...glyphRows,"°":[0,6,9,6]})) {
    const code = glyphIndex(char);
    if (code < 0 || code > 95) continue;
    const u = (code % 32)*6, v = Math.floor(code/32)*10;
    rows.forEach((row,y) => {
      for (let x=0; x<6; x++) if (row & (1<<x)) {
        const i = ((v+y)*width+u+x)*4;
        pixels.fill(255,i,i+4);
      }
    });
  }
  return {width, height, pixels};
}

export function label(frame, text, x, y, color, scale = 1) {
  frame.ink(...color);
  for (const ch of text) {
    const code = glyphIndex(ch);
    if (code > 0 && code <= 95) frame.image(Math.round(x),Math.round(y),6*scale,10*scale,
      (code%32)*6, Math.floor(code/32)*10,6,10);
    x += 6*scale;
  }
}
// The corner label and the hints sit on the sky with a one-pixel shadow, as AC's own label does.
export function shadowed(frame, text, x, y, color, shade) {
  label(frame, text, x+1, y+1, shade);
  label(frame, text, x, y, color);
}
export const rgb = c => [c>>16, (c>>8)&255, c&255];
