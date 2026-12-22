// Read the public spectator messages used by rax/client.mjs. The observer
// takes no seat and sends no look, identity, input or account messages.
export const originQuery = "room=origin&protocol=rax-6&watch=1";
export const originSocket = "wss://aesthetic.computer/rax/play?" + originQuery;
const label = (value) =>
  typeof value === "string"
    ? value.replace(/[^ A-Za-z0-9_@.-]/g, "").slice(0, 36)
    : "";
const placed = (p) => p && Number.isFinite(p.x) && Number.isFinite(p.z);
export function originState() {
  return {
    names: new Map(),
    members: [],
    models: new Map(),
    standing: [],
    players: [],
    drones: [],
    bots: [],
    objects: [],
    tick: null,
    lastSnapshot: 0,
    lastEyes: 0,
    frames: 0,
  };
}
export function hearOrigin(state, raw, now) {
  if (!/^\{"type":"(?:presence|snapshot|beyond|objects)"/.test(raw)) return;
  let data;
  try {
    data = JSON.parse(raw);
  } catch {
    return;
  }
  if (data.type === "objects" && Array.isArray(data.objects)) {
    state.models.clear();
    state.standing = [];
    for (const o of data.objects) {
      const boxes = o?.geometry?.boxes;
      if (!Array.isArray(boxes)) continue;
      state.models.set(o.id, boxes);
      if (!o.item && placed(o))
        state.standing.push({ x: o.x, y: o.y, z: o.z, boxes });
    }
    return;
  }
  if (data.type === "presence" && Array.isArray(data.members)) {
    state.members = data.members;
    state.names = new Map(
      data.members
        .filter((m) => m?.seat >= 0)
        .map((m) => [m.seat, m.handle ? "@" + label(m.handle) : label(m.name)]),
    );
  }
  if (data.type === "beyond" && Array.isArray(data.drones)) {
    state.drones = data.drones
      .filter(Array.isArray)
      .map(([id, name, x, y, z, yaw, , , room, lostFans]) => ({
        id,
        y,
        kind: "drone",
        name: label(name) || "drone",
        x,
        z,
        yaw,
        room,
        lostFans,
      }))
      .filter((p) => placed(p) && (!p.room || p.room === "origin"));
    state.lastEyes = now;
  }
  if (
    data.type !== "snapshot" ||
    !Array.isArray(data.players) ||
    !Number.isFinite(data.tick)
  )
    return;
  state.tick = data.tick;
  state.lastSnapshot = now;
  state.frames++;
  state.players = data.players.flatMap((p, seat) =>
    placed(p) && p.alive !== false
      ? [
          {
            kind: "player",
            id: "seat-" + seat,
            seat,
            x: p.x,
            y: p.y,
            z: p.z,
            yaw: p.yaw,
          },
        ]
      : [],
  );
  state.bots = [...(data.friendlyDrones || []), data.practiceDrone]
    .filter(Array.isArray)
    .map(([id, x, y, z, yaw, , , , , , , name]) => ({
      kind: "drone",
      id,
      y,
      name: label(name) || "drone",
      x,
      z,
      yaw,
    }))
    .filter(placed);
  for (const d of data.drones || [])
    if (Number.isFinite(d?.x))
      state.bots.push({
        kind: "drone",
        id: d.id,
        y: d.y,
        name: "drone",
        x: d.x,
        z: d.z ?? 0,
      });
  state.objects = [];
  const add = (p, size, color) => {
    if (placed(p))
      state.objects.push({ x: p.x, y: p.y, z: p.z, w: size, d: size, color });
  };
  for (const item of data.items || []) {
    if (item.holder >= 0 || item.away || !placed(item)) continue;
    if (item.kind === "shoot") {
      const symbol = item.rail
        ? "railgun"
        : item.scatter
          ? "shotgun"
          : item.auto
            ? "smg"
            : "pistol";
      state.objects.push({
        ...item,
        boxes: state.models.get(item.id),
        symbol,
        color: 0xffcc63,
      });
    } else
      state.objects.push({ ...item, boxes: state.models.get(item.id) || [] });
  }
  for (const b of data.bullets || []) add(b, 0.15, 0xfff39a);
  for (const [, x, y, z, , kind] of data.heads || [])
    if (placed({ x, z }))
      state.objects.push({ x, y, z, symbol: kind || "head", color: 0xff6769 });
}
export function originActors(state, now) {
  if (!state.lastSnapshot || now - state.lastSnapshot > 2000) return [];
  return [
    ...state.players.map((p) => ({
      ...p,
      name: state.names.get(p.seat) || "player " + (p.seat + 1),
    })),
    ...state.bots,
    ...(now - state.lastEyes < 1600 ? state.drones : []),
  ];
}
