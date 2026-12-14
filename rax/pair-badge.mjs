// The drone as the room shows it, its golden eye (guest-eye.mjs) and its
// six-column font_1 name, descenders included. No box behind it: the name takes
// the page's own text colour, so it reads on a light or a dark sign-in
// (2026-12-14, @jeffrey: "i dont like those icons being on black"). Kept to its
// arguments: Auth0's template inlines this function as text (auth0-branding/build.mjs).
export function paintDroneBadge(drone, name, glyphRows, sprite) {
  if (!drone || !name || !/^[a-z0-9-]{1,24}$/i.test(name)) return;
  const glyphs = Array.from(name, c => glyphRows[c] || glyphRows['?']);
  const side = sprite.reduce((m, [x, y]) => Math.max(m, x + 1, y + 1), 0);
  const cell = 4, x0 = side + 3, height = Math.max(side, 12), width = x0 + glyphs.length * 6;
  drone.width = width * cell;
  drone.height = height * cell;
  const ctx = drone.getContext('2d');
  ctx.scale(cell, cell);
  sprite.forEach(([x, y, ink]) => {
    ctx.fillStyle = '#' + ink.toString(16).padStart(6, '0');
    ctx.fillRect(x, (height - side) / 2 + y, 1, 1);
  });
  ctx.fillStyle = getComputedStyle(drone).color || '#e7bedf';
  const top = Math.round((height - 10) / 2);
  glyphs.forEach((rows, i) => rows.forEach((bits, y) => {
    for (let x = 0; x < 6; x++) if (bits & (1 << x)) ctx.fillRect(x0 + i * 6 + x, top + y, 1, 1);
  }));
  drone.setAttribute('aria-label', 'Drone ' + name);
  drone.hidden = false;
}
