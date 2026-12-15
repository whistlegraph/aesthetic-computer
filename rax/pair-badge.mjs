// The action and the TV name share the room's six-column font and baseline.
export function paintPairLabel(canvas, text, glyphRows) {
  draw(canvas, text, glyphRows, []);
}

export function paintDroneBadge(drone, name, glyphRows, sprite) {
  if (!drone || !name || !/^[a-z0-9-]{1,24}$/i.test(name)) return;
  draw(drone, name, glyphRows, sprite);
  drone.setAttribute('aria-label', 'Drone ' + name);
  drone.hidden = false;
}

function draw(canvas, name, glyphRows, sprite) {
  const glyphs = Array.from(name, c => glyphRows[c] || glyphRows['?']);
  const side = sprite.reduce((m, [x, y]) => Math.max(m, x + 1, y + 1), 0);
  const cell = 4, x0 = side ? side + 3 : 0, height = Math.max(side, 12), width = x0 + glyphs.length * 6;
  canvas.width = width * cell;
  canvas.height = height * cell;
  const ctx = canvas.getContext('2d');
  ctx.scale(cell, cell);
  sprite.forEach(([x, y, ink]) => {
    ctx.fillStyle = '#' + ink.toString(16).padStart(6, '0');
    ctx.fillRect(x, (height - side) / 2 + y, 1, 1);
  });
  ctx.fillStyle = getComputedStyle(canvas).color || '#e7bedf';
  const top = Math.round((height - 10) / 2);
  glyphs.forEach((rows, i) => rows.forEach((bits, y) => {
    for (let x = 0; x < 6; x++) if (bits & (1 << x)) ctx.fillRect(x0 + i * 6 + x, top + y, 1, 1);
  }));
}
