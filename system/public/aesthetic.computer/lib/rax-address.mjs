// A bare point is in origin. Named rooms qualify a point with their name.
export function raxAddress(line) {
  const text = line.trim().toLowerCase();
  if (text === "origin" || text === "plaza") return text;
  const pin = /^(?:([a-z][a-z0-9-]{0,31})\s*@\s*|(origin|plaza)\s+)?(-?\d{1,6}(?:\.\d+)?)\s*,\s*(-?\d{1,6}(?:\.\d+)?)\s*,\s*(-?\d{1,6}(?:\.\d+)?)$/.exec(text);
  if (!pin) return null;
  return { room: pin[1] || pin[2] || "origin", point: { x: Number(pin[3]), y: Number(pin[4]), z: Number(pin[5]) } };
}
