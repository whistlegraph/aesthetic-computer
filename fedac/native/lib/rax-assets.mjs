// Rax accepts named box geometry in rax/objects.mjs. Drafts use game units,
// RGB integers and box centres; the USB keeps the same JSON Rax reads.
export const kinds = ["gun", "enemy"];
export const draftPath = (kind) => "/mnt/rax-" + kind + ".json";

export function starter(kind) {
  const box = (x, y, z, w, h, d, color) => ({ x, y, z, w, h, d, color });
  if (kind === "gun")
    return {
      name: "Comet blaster",
      boxes: [
        box(0, 0.55, 0, 0.48, 0.42, 1.2, 0x8454fe),
        box(0, 0.58, 0.78, 0.32, 0.32, 0.55, 0x54eadf),
        box(0, 0.23, -0.32, 0.28, 0.46, 0.3, 0x352656),
        box(0, 0.82, -0.23, 0.22, 0.14, 0.23, 0xffde70),
      ],
    };
  if (kind === "enemy")
    return {
      name: "Lantern moth",
      boxes: [
        box(0, 1.0, 0, 0.65, 0.72, 0.6, 0xffa329),
        box(-0.64, 1.22, 0, 0.66, 0.22, 0.55, 0xf276d4),
        box(0.64, 1.22, 0, 0.66, 0.22, 0.55, 0xf276d4),
        box(0, 1.08, 0.34, 0.44, 0.15, 0.1, 0x442752),
      ],
    };
  throw Error("Unknown Rax draft");
}

export const draftInstructions = (kind) =>
  "You are designing a fictional " +
  kind +
  " model for the game Rax. Use write_piece to save the whole draft as JSON. " +
  "Keep this format: {name,boxes:[{x,y,z,w,h,d,color}]}. Use a short name, 1 to 32 axis-aligned boxes, finite centre coordinates between -6 and 6, positive dimensions up to 6, and integer RGB colors from 0 to 16777215. Y is up. The current draft is supplied with each turn. Change its appearance as requested. This editor saves local visual assets.";

export function parseDraft(source) {
  if (typeof source !== "string" || source.length > 32768)
    throw Error("Draft exceeds 32 KB");
  const raw = JSON.parse(source);
  if (
    typeof raw?.name !== "string" ||
    !raw.name.trim() ||
    !/^[a-zA-Z0-9 -]{1,32}$/.test(raw.name) ||
    !Array.isArray(raw.boxes) ||
    !raw.boxes.length ||
    raw.boxes.length > 32
  )
    throw Error("Expected a name and 1–32 boxes");
  for (const b of raw.boxes) {
    if (
      !b ||
      !["x", "y", "z"].every(
        (k) => Number.isFinite(b[k]) && Math.abs(b[k]) <= 6,
      ) ||
      !["w", "h", "d"].every(
        (k) => Number.isFinite(b[k]) && b[k] > 0 && b[k] <= 6,
      ) ||
      !Number.isInteger(b.color) ||
      b.color < 0 ||
      b.color > 0xffffff
    )
      throw Error("Invalid Rax box");
  }
  return {
    name: raw.name.trim(),
    boxes: raw.boxes.map(({ x, y, z, w, h, d, color }) => ({
      x,
      y,
      z,
      w,
      h,
      d,
      color,
    })),
  };
}

// Rax object source represents boxes by opposite corners. Match the minimum
// dimension of the multiplayer geometry loader when rounding to game units.
export function objectSource(draft) {
  const lines = ["; " + draft.name];
  for (const { x, y, z, w, h, d, color } of draft.boxes) {
    const corners = [];
    for (const side of [-0.5, 0.5]) {
      corners.push(
        x + side * Math.max(0.005, w),
        y + side * Math.max(0.005, h),
        z + side * Math.max(0.005, d),
      );
    }
    lines.push(`(ink ${color >> 16} ${(color >> 8) & 255} ${color & 255})`);
    lines.push(`(slab ${corners.map((v) => Number(v.toFixed(4))).join(" ")})`);
  }
  return lines.join("\n") + "\n";
}

// Isometric orthographic projection, with the three visible faces painted
// back to front. Each quad is convex, so a horizontal span fills each row.
export function drawDraft(api, draft, width, height) {
  const { ink, line } = api;
  const project = (x, y, z) => [
    x * 0.82 - z * 0.57,
    x * 0.27 + z * 0.39 - y * 0.88,
  ];
  const faces = [];
  let left = Infinity,
    right = -Infinity,
    top = Infinity,
    bottom = -Infinity;
  for (const b of draft.boxes) {
    const p = [];
    for (let i = 0; i < 8; i++) {
      const x = b.x + ((i & 1 ? 1 : -1) * b.w) / 2,
        y = b.y + ((i & 2 ? 1 : -1) * b.h) / 2,
        z = b.z + ((i & 4 ? 1 : -1) * b.d) / 2;
      const uv = project(x, y, z);
      p.push(uv);
      left = Math.min(left, uv[0]);
      right = Math.max(right, uv[0]);
      top = Math.min(top, uv[1]);
      bottom = Math.max(bottom, uv[1]);
    }
    const depth = b.x * 0.5 + b.z * 0.72 + b.y * 0.47,
      c = b.color;
    for (const [ids, shade, offset] of [
      [[1, 3, 7, 5], 0.66, b.w * 0.25],
      [[4, 5, 7, 6], 0.82, b.d * 0.36],
      [[2, 3, 7, 6], 1, b.h * 0.235],
    ]) {
      faces.push({
        p: ids.map((i) => p[i]),
        depth: depth + offset,
        rgb: [c >> 16, (c >> 8) & 255, c & 255].map((v) =>
          Math.round(v * shade),
        ),
      });
    }
  }
  const scale =
    0.8 * Math.min(width / (right - left || 1), height / (bottom - top || 1));
  for (const f of faces.sort((a, b) => a.depth - b.depth)) {
    const q = f.p.map(([x, y]) => [
      (x - (left + right) / 2) * scale + width / 2,
      (y - (top + bottom) / 2) * scale + height / 2,
    ]);
    ink(...f.rgb);
    for (
      let y = Math.ceil(Math.min(...q.map((p) => p[1])));
      y < Math.max(...q.map((p) => p[1]));
      y++
    ) {
      const xs = [];
      for (let i = 0; i < 4; i++) {
        const a = q[i],
          b = q[(i + 1) % 4];
        if ((a[1] <= y && y < b[1]) || (b[1] <= y && y < a[1]))
          xs.push(a[0] + ((y - a[1]) * (b[0] - a[0])) / (b[1] - a[1]));
      }
      if (xs.length === 2)
        line(Math.round(Math.min(...xs)), y, Math.round(Math.max(...xs)), y);
    }
  }
}
