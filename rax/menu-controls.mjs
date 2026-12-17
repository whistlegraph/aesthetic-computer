// Direction moves focus only. Held axes must return to center before the next
// step so opening a menu while swimming never chooses or confirms an option.
export function menuStick() {
  let armed = false;
  return input => {
    const {right:x=0, fwd:y=0} = input;
    const reach = Math.max(Math.abs(x),Math.abs(y));
    if (reach < .32) armed = true;
    const pad = input.dleft ? 'Left' : input.dright ? 'Right' : input.dup ? 'Up' : input.ddown ? 'Down' : null;
    if (pad) { armed = false; return pad; }
    if (!armed || reach < .65) return null;
    armed = false;
    return Math.abs(x) > Math.abs(y) ? x < 0 ? 'Left' : 'Right' : y < 0 ? 'Down' : 'Up';
  };
}

// Rows run from top to bottom. A wide action preserves the last column
// when moving back to a grid. Do not wrap across a row or submit on move.
export function menuStep(rows, current, direction, column = 0) {
  const r = rows.findIndex(row => row.includes(current));
  if (r < 0) return rows[0]?.[0];
  const i = rows[r].indexOf(current);
  if (direction === 'Left' || direction === 'Right') {
    return rows[r][i+(direction === 'Left' ? -1 : 1)] ?? current;
  }
  const next = rows[r+(direction === 'Up' ? -1 : 1)];
  return next?.[Math.min(next.length-1,rows[r].length === 1 ? column : i)] ?? current;
}
