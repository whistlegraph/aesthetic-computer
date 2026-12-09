// The Aesthetic Computer app icon as the Mac Dock draws it
// (apple/aesthetic.computer/DockIcon.swift + RunningDockIcon): a rounded
// plate on Apple's icon grid, tinted by light/dark and the accent color, with
// one frame of the turning pals (ac-electron/build/icons/pals-spin) on top.
// Pure Cairo, so `gjs -m test.js` can render it outside the shell.

import Cairo from 'cairo';

export const FRAMES = 60; // frames across the pals-spin sheet
export const FPS = 15; // the Mac Dock tile's rate

const NIGHT = [0.102, 0.102, 0.180];
const PAPER = [0.957, 0.945, 0.969];
// libadwaita's accent colors, by the names org.gnome.desktop.interface uses.
const ACCENTS = {
  blue: '#3584e4', teal: '#2190a4', green: '#3a944a', yellow: '#c88800',
  orange: '#ed5b00', red: '#e62d42', pink: '#d56199', purple: '#9141ac',
  slate: '#6f8396',
};

const hex = (h) => [1, 3, 5].map((i) => parseInt(h.slice(i, i + 2), 16) / 255);
const mix = (a, b, t) => a.map((v, i) => v + (b[i] - v) * t);

// Same blend as DockIcon.look: the base takes 14% (dark) or 8% (light) accent.
export function look(dark, accentName) {
  const accent = hex(ACCENTS[accentName] ?? ACCENTS.blue);
  const plate = mix(dark ? NIGHT : PAPER, accent, dark ? 0.14 : 0.08);
  return { plate, lift: mix(plate, [1, 1, 1], 0.1) };
}

export function loadSheet(paths) {
  for (const path of paths) {
    try {
      const sheet = Cairo.ImageSurface.createFromPNG(path);
      if (sheet.getWidth() > 0) return sheet;
    } catch {}
  }
  return null;
}

function roundedSquare(cr, x, y, side, r) {
  cr.newSubPath();
  cr.arc(x + side - r, y + r, r, -Math.PI / 2, 0);
  cr.arc(x + side - r, y + side - r, r, 0, Math.PI / 2);
  cr.arc(x + r, y + side - r, r, Math.PI / 2, Math.PI);
  cr.arc(x + r, y + r, r, Math.PI, (3 * Math.PI) / 2);
  cr.closePath();
}

// Draws into a `size` square: an 824/1024 plate, then the pals frame at 67%.
export function drawIcon(cr, size, { plate, lift }, sheet, frame) {
  const u = size / 1024;
  const side = 824 * u;
  const x = size / 2 - side / 2;
  const y = size / 2 - side / 2;

  roundedSquare(cr, x, y + 10 * u, side, 185 * u); // drop shadow
  cr.setSourceRGBA(0, 0, 0, 0.22);
  cr.fill();

  roundedSquare(cr, x, y, side, 185 * u);
  const fade = new Cairo.LinearGradient(0, y + side, 0, y); // plate up to lift
  fade.addColorStopRGB(0, ...plate);
  fade.addColorStopRGB(1, ...lift);
  cr.setSource(fade);
  cr.fill();

  if (!sheet) return;
  const fw = sheet.getWidth() / FRAMES;
  const fh = sheet.getHeight();
  const w = size * 0.67;
  const k = w / fw;
  cr.save();
  cr.translate(size / 2 - w / 2, size / 2 - (fh * k) / 2);
  cr.scale(k, k);
  cr.rectangle(0, 0, fw, fh);
  cr.clip();
  cr.setSourceSurface(sheet, -(frame % FRAMES) * fw, 0);
  cr.paint();
  cr.restore();
}
