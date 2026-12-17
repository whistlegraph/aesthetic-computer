// Independent unordered poses. Keep the scales in sync with net.mjs bodyRows.
// Little-endian v1: version:u8, epoch:u32, tick:u32, roomBytes:u8, UTF-8 room,
// count:u8, then count fixed-size rows. A missed packet needs no repair.
export const BODY_PACKET_VERSION = 1;
const HEADER = 11, ROW = 35, MAX_ROWS = 8;
const encoder = new TextEncoder(), decoder = new TextDecoder('utf-8', { fatal: true, ignoreBOM: true });
// Most sends in a tick share the same room. Keep only the last encoded name.
let lastRoom, lastName;
const uint = (n, max = 0xffffffff) => Number.isInteger(n) && n >= 0 && n <= max;

// Reject any value that would overflow or change precision. The sender can
// still carry the original rows in the JSON format for that tick.
function fixed(n, scale, min, max) {
  const i = Math.round(n * scale);
  return i >= min && i <= max && i / scale === n ? i : NaN;
}
export function encodeBodyPacket(epoch, room, tick, bodies) {
  if (!uint(epoch) || !epoch || !uint(tick) || typeof room !== 'string' || !room.length || room.length > 255 ||
      !Array.isArray(bodies) || !bodies.length || bodies.length > MAX_ROWS) return null;
  if (room !== lastRoom) {
    const name = encoder.encode(room);
    if (name.length > 255 || decoder.decode(name) !== room) return null;
    lastRoom = room;
    lastName = name;
  }
  const name = lastName;
  const view = new DataView(new ArrayBuffer(HEADER + name.length + ROW * bodies.length));
  view.setUint8(0, BODY_PACKET_VERSION);
  view.setUint32(1, epoch, true);
  view.setUint32(5, tick, true);
  view.setUint8(9, name.length);
  new Uint8Array(view.buffer, 10, name.length).set(name);
  view.setUint8(10 + name.length, bodies.length);
  let at = HEADER + name.length;
  for (const row of bodies) {
    if (!Array.isArray(row) || row.length !== 13 || !uint(row[0], 63) || !uint(row[1]) ||
        !uint(row[11], 3) || !uint(row[12])) return null;
    view.setUint8(at, row[0]);
    view.setUint32(at + 1, row[1], true);
    for (let i = 0; i < 3; i++) {
      const position = fixed(row[2 + i], 1000, -0x80000000, 0x7fffffff);
      const velocity = fixed(row[5 + i], 100, -32768, 32767);
      if (!Number.isFinite(position) || !Number.isFinite(velocity)) return null;
      view.setInt32(at + 5 + 4 * i, position, true);
      view.setInt16(at + 17 + 2 * i, velocity, true);
    }
    const yaw = fixed(row[8], 10, -0x80000000, 0x7fffffff);
    const pitch = fixed(row[9], 10, -32768, 32767);
    const crouch = fixed(row[10], 100, 0, 100);
    if (!Number.isFinite(yaw) || !Number.isFinite(pitch) || !Number.isFinite(crouch)) return null;
    view.setInt32(at + 23, yaw, true);
    view.setInt16(at + 27, pitch, true);
    view.setUint8(at + 29, crouch);
    view.setUint8(at + 30, row[11]);
    view.setUint32(at + 31, row[12], true);
    at += ROW;
  }
  return view.buffer;
}

export function decodeBodyPacket(data) {
  const view = ArrayBuffer.isView(data) ? new DataView(data.buffer, data.byteOffset, data.byteLength)
    : data instanceof ArrayBuffer ? new DataView(data) : null;
  if (!view || view.byteLength < HEADER || view.getUint8(0) !== BODY_PACKET_VERSION) return null;
  const epoch = view.getUint32(1, true), tick = view.getUint32(5, true), n = view.getUint8(9);
  if (!epoch || !n || view.byteLength < HEADER + n) return null;
  const count = view.getUint8(10 + n);
  if (!count || count > MAX_ROWS || view.byteLength !== HEADER + n + count * ROW) return null;
  let room;
  try { room = decoder.decode(new Uint8Array(view.buffer, view.byteOffset + 10, n)); }
  catch { return null; }
  const bodies = [];
  for (let at = HEADER + n; at < view.byteLength; at += ROW) {
    const seat = view.getUint8(at), crouch = view.getUint8(at + 29), flags = view.getUint8(at + 30);
    if (seat > 63 || crouch > 100 || flags > 3) return null;
    bodies.push([seat, view.getUint32(at + 1, true),
      view.getInt32(at + 5, true) / 1000, view.getInt32(at + 9, true) / 1000, view.getInt32(at + 13, true) / 1000,
      view.getInt16(at + 17, true) / 100, view.getInt16(at + 19, true) / 100, view.getInt16(at + 21, true) / 100,
      view.getInt32(at + 23, true) / 10, view.getInt16(at + 27, true) / 10, crouch / 100, flags,
      view.getUint32(at + 31, true)]);
  }
  return { epoch, room, tick, bodies };
}
