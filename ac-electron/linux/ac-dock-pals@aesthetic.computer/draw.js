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

// 🪪 Which AC window an icon stands for (2026-12-12, @jeffrey: "3 open but all
// icons are the same … show identity better"). A window's title is
// "piece · site"; the piece names it. Its ink is a hue of its own, always the
// same for the same name, and its label the name cut to what a dock icon holds.
export function identity(title) {
  const name = String(title ?? '').split(' · ')[0].trim().replace(/^[@$]/, '');
  if (!/[\p{L}\p{N}]/u.test(name)) return null; // ("(...)", nothing loaded yet: the plain icon)
  let hash = 2166136261;
  for (const ch of name.toLowerCase()) hash = Math.imul(hash ^ ch.codePointAt(0), 16777619) >>> 0;
  const hue = (hash % 360) / 360, s = 0.62, l = 0.5;
  const q = l + s - l * s, p = 2 * l - q;
  const channel = (t) => {
    t = (t + 1) % 1;
    return t < 1 / 6 ? p + (q - p) * 6 * t : t < 1 / 2 ? q : t < 2 / 3 ? p + (q - p) * (2 / 3 - t) * 6 : p;
  };
  const chars = [...name];
  return { name, label: chars.length > 6 ? chars.slice(0, 6).join('') : name, ink: [channel(hue + 1 / 3), channel(hue), channel(hue - 1 / 3)] };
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
// `who` (identity) tints the plate and writes the window's name along its foot.
export function drawIcon(cr, size, { plate, lift }, sheet, frame, who = null) {
  if (who) { plate = mix(plate, who.ink, 0.42); lift = mix(lift, who.ink, 0.3); }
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

  if (who) drawLabel(cr, x, y, side, u, who);
  if (!sheet) return;
  const fw = sheet.getWidth() / FRAMES;
  const fh = sheet.getHeight();
  const w = size * 0.67;
  const k = w / fw;
  cr.save();
  cr.translate(size / 2 - w / 2, size / 2 - (fh * k) / 2 - (who ? 70 * u : 0)); // (named: the pals stand clear of the label)
  cr.scale(k, k);
  cr.rectangle(0, 0, fw, fh);
  cr.clip();
  cr.setSourceSurface(sheet, -(frame % FRAMES) * fw, 0);
  cr.paint();
  cr.restore();
}

// The name on a band across the plate's foot, as large as fits.
function drawLabel(cr, x, y, side, u, who) {
  const band = side * 0.3;
  cr.save();
  roundedSquare(cr, x, y, side, 185 * u);
  cr.clip();
  cr.rectangle(x, y + side - band, side, band);
  cr.setSourceRGBA(...mix(who.ink, [0, 0, 0], 0.55), 0.94);
  cr.fill();
  cr.selectFontFace('monospace', Cairo.FontSlant.NORMAL, Cairo.FontWeight.BOLD);
  let px = band * 0.74;
  cr.setFontSize(px);
  const wide = cr.textExtents(who.label).xAdvance;
  if (wide > side * 0.86) { px *= (side * 0.86) / wide; cr.setFontSize(px); }
  const box = cr.textExtents(who.label);
  cr.moveTo(x + side / 2 - box.xAdvance / 2, y + side - band / 2 + px * 0.34);
  cr.setSourceRGB(1, 1, 1);
  cr.showText(who.label);
  cr.restore();
}
