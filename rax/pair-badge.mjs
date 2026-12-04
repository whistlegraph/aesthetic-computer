// Match the room's drone sprite and six-column font_1 name, including descenders.
export function paintDroneBadge(drone, name, glyphRows, sprite) {
  if (!drone || !name || !/^[a-z0-9-]{1,24}$/i.test(name)) return;
  const glyphs = Array.from(name, c => glyphRows[c] || glyphRows['?']);
  const cell = 4, x0 = 15, width = x0 + glyphs.length * 6 + 2;
  drone.width = width * cell;
  drone.height = 14 * cell;
  const ctx = drone.getContext('2d');
  ctx.scale(cell, cell);
  ctx.fillStyle = '#141720';
  ctx.fillRect(0, 0, width, 14);
  sprite.forEach(([x, y, ink]) => {
    ctx.fillStyle = '#' + ink.toString(16).padStart(6, '0');
    ctx.fillRect(3 + x, 3 + y, 1, 1);
  });
  ctx.fillStyle = '#e7bedf';
  glyphs.forEach((rows, i) => rows.forEach((bits, y) => {
    for (let x = 0; x < 6; x++) if (bits & (1 << x)) ctx.fillRect(x0 + i * 6 + x, 2 + y, 1, 1);
  }));
  drone.setAttribute('aria-label', 'Drone ' + name);
  drone.hidden = false;
}
