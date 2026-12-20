// Bounded commands accepted by the specialized shaders. Validate the entire
// frame before encoding so a rejected command cannot advance feedback state.
export function validateRozNodes(nodes) {
  if (!Array.isArray(nodes) || nodes.length > 6) throw new TypeError("Invalid graph node budget");
  const byte = n => Number.isInteger(n) && n >= 0 && n <= 255;
  for (const n of nodes) {
    let valid = !!n;
    switch (n?.op) {
      case "line": valid &&= Array.isArray(n.color) && n.color.length === 4 && n.color.every(byte); break;
      case "circle": valid &&= [2,4,8].includes(n.radius) && Array.isArray(n.color) && n.color.length === 4 && n.color[3] === 8 && n.color.slice(0,3).every(v => v === 0 || v === 255); break;
      case "spin": valid &&= [-2,-1,1,2].includes(n.value); break;
      case "zoom": valid &&= n.value === 1.1; break;
      case "contrast": valid &&= n.value === 1.05; break;
      case "scroll": valid &&= [n.x,n.y].every(v => Number.isInteger(v) && Math.abs(v) <= 1); break;
      default: valid = false;
    }
    if (!valid) throw new TypeError("Unsupported GPU graph node or parameter");
  }
  return nodes;
}

// Only the pinned order permits one read from the previous frame per pixel.
// Missing spin/contrast/scroll nodes mean identity at that step.
export function resolveRozFrame(nodes) {
  validateRozNodes(nodes);
  let i = 0;
  const take = op => nodes[i]?.op === op ? nodes[i++] : null;
  const line = take("line"), spin = take("spin"), zoom = take("zoom");
  const contrast = take("contrast"), scroll = take("scroll"), circle = take("circle");
  if (!line || !zoom || !circle || i !== nodes.length || ![24,64].includes(line.color[3])) {
    throw new TypeError("Expected the pinned $roz drawing order and ink");
  }
  return {
    table: (spin ? "spin:" + spin.value : "zoom") + "/" + circle.radius,
    line: line.color, circle: circle.color, contrast: !!contrast,
    x: scroll?.x ?? 0, y: scroll?.y ?? 0,
  };
}

// Check every composed address once on the host, before allocating GPU buffers.
export function validateRozFrameMaps(assets, combined) {
  const { width, height, maps } = assets;
  if (width !== 128 || height !== 128) throw new RangeError("Expected $roz:128 tables");
  const count = width * height;
  const result = { zoom: maps.zoom };
  for (const n of [-2,-1,1,2]) {
    const key = "spin:" + n, table = combined[key];
    if (!(table instanceof Uint32Array) || table.length !== count ||
        !table.every((v, i) => v < count && v === maps[key][maps.zoom[i]])) {
      throw new RangeError("Invalid composed $roz map " + key);
    }
    result[key] = table;
  }
  return result;
}
