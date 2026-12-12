// focus-ring — the pointer's things, by keyboard. A machine with no mouse
// (AC OS, a bare console) still has to reach what a click reaches: the handle,
// the model, the place, Messages. Tab walks them, the bottom line first;
// Shift-Tab and the left and right arrows walk too; Enter presses the one in
// focus; Esc, or typing, leaves. The ring finds its targets by asking the
// interface's own hit test what each cell does, and presses by sending the
// click a terminal would, so a thing added to the screen joins it unasked.

// Rows that hold things to press: the lines at the bottom, then the corner
// of the letterhead. The transcript between them is for reading.
const BOTTOM = 4, TOP = 3;

export function focusTargets(hit, columns, rows) {
  const targets = [], seen = new Set();
  const lines = [];
  for (let y = rows; y > Math.max(TOP, rows - BOTTOM); y--) lines.push(y);
  for (let y = 1; y <= Math.min(TOP, rows); y++) lines.push(y);
  for (const y of lines) {
    for (let x = 1; x <= columns; x++) {
      const action = hit(x, y);
      if (!action || action === "dismiss" || seen.has(action)) continue;
      seen.add(action);
      // Press a cell inside the thing, not its first edge.
      targets.push({ action, x: hit(x + 1, y) === action ? x + 1 : x, y });
    }
  }
  return targets;
}

export const isTab = (input) => input === "\t" || input === "\x1b[Z";

// What a key does to the ring. Returns { ring, press, handled }: the ring
// after the key (null when it is left), the target to press if Enter chose
// one, and whether the key was the ring's (a key that is not goes on to the
// prompt, as if the ring had never been open).
export function focusKey(ring, input, find) {
  if (!ring) {
    if (!isTab(input)) return { ring: null, handled: false };
    const targets = find();
    if (!targets.length) return { ring: null, handled: true };
    return { ring: { targets, index: input === "\t" ? 0 : targets.length - 1 }, handled: true };
  }
  const count = ring.targets.length;
  if (input === "\t" || input === "\x1b[C") return { ring: { ...ring, index: (ring.index + 1) % count }, handled: true };
  if (input === "\x1b[Z" || input === "\x1b[D") return { ring: { ...ring, index: (ring.index + count - 1) % count }, handled: true };
  if (input === "\r" || input === "\n") return { ring: null, press: ring.targets[ring.index], handled: true };
  return { ring: null, handled: input === "\x1b" };
}

// The click a terminal reports for the left button going down and up there.
export const clickAt = ({ x, y }) => `\x1b[<0;${x};${y}M\x1b[<0;${x};${y}m`;
