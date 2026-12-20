// Offline protocol for $roz:128. Each table is 128² little-endian u32s.
export const side = 128;
export const spins = Object.freeze([-2, -1, 1, 2]);
const pixels = side * side;
const bytes = pixels * 4;
export const requestSize = bytes * (1 + spins.length);
export const responseSize = bytes * spins.length;

// The browser checks these against its own rasterizer in validateRozFrameMaps.
export function frameMaps(packet) {
  if (!(packet instanceof ArrayBuffer) || packet.byteLength !== responseSize) throw new Error("Wrong table packet size");
  const maps = {};
  for (const [slot, n] of spins.entries()) {
    maps["spin:" + n] = new Uint32Array(packet, slot * bytes, pixels);
  }
  return maps;
}

export function encodeTables(maps) {
  const data = Buffer.alloc(requestSize);
  const names = ["zoom", ...spins.map(n => "spin:" + n)];
  for (const [slot, name] of names.entries()) {
    const table = maps[name];
    if (!(table instanceof Uint32Array) || table.length !== pixels) throw new Error("Invalid table " + name);
    for (const [i, value] of table.entries()) {
      if (value >= pixels) throw new RangeError(`${name}[${i}] is outside the image`);
      data.writeUInt32LE(value, slot * bytes + i * 4);
    }
  }
  return data;
}

// Check every address against two successive gathers before sending it to a GPU.
export function checkTables(input, output) {
  if (input.length !== requestSize || output.length !== responseSize) throw new Error("Wrong table packet size");
  const maps = {}, reversedDifferences = {};
  for (const [slot, steps] of spins.entries()) {
    const spin = i => input.readUInt32LE((slot + 1) * bytes + i * 4);
    const zoom = i => input.readUInt32LE(i * 4);
    const table = new Uint32Array(pixels);
    let changed = 0;
    for (let i = 0; i < pixels; i++) {
      if (zoom(i) >= pixels || spin(i) >= pixels) throw new RangeError("Input outside the image");
      const value = output.readUInt32LE(slot * bytes + i * 4);
      if (value !== spin(zoom(i))) throw new Error(`Wrong source address for spin ${steps} at ${i}`);
      if (value !== zoom(spin(i))) changed++;
      table[i] = value;
    }
    maps["spin:" + steps] = table;
    reversedDifferences[steps] = changed;
  }
  return { maps, reversedDifferences };
}
