// Map and perspective spectator views of the Rax room served to native clients.
import { draftPath, drawDraft, kinds, parseDraft } from "../lib/rax-assets.mjs";

import {
  hearOrigin,
  originActors,
  originSocket,
  originState,
} from "../lib/rax-origin.mjs";
import { utf8 } from "../lib/aesel-ac.mjs";

import { AXIS, SYMBOLS, symbolSquares } from "../lib/rax-symbols.mjs";
import { flagstones } from "../lib/rax-flagstones.mjs";
import { BOWL_COURT, bowlHeight } from "../lib/rax-skate-bowl.mjs";
import {
  newEye,
  moveEye,
  projection,
  packStage,
  cameraParameters,
  submitBatch,
  drawOccupants,
} from "../lib/rax-perspective.mjs";
let perspective,
  eye,
  mesh,
  meshScene,
  staticFaces,
  cameraStamp,
  hardware,
  projectedCount;
const mapURL = "https://aesthetic.computer/rax/map";
let mode, draft, error, scene, background, width, height, zoom, panX, panZ;
let nextScene, fetchingScene, nextConnect, origin, nextReport, roomSocket;
const scenePath = "/tmp/rax-origin-map.json";
let stones, stageKey, stoneRadius, focusId, active;

export function boot({ system }) {
  mode = system.readFile("/tmp/rax-view")?.trim() || "room";
  system.deleteFile("/tmp/rax-view");
  perspective = mode === "3d";
  eye = newEye();
  mesh = meshScene = null;
  cameraStamp = "";
  hardware = false;
  error = "";
  draft = null;
  scene = background = null;
  origin = originState();
  fetchingScene = false;
  nextConnect = nextScene = nextReport = 0;
  zoom = 0.92;
  stones = null;
  stageKey = "";
  stoneRadius = 0;
  focusId = null;
  active = [];
  panX = panZ = 0;
  if (kinds.includes(mode)) {
    try {
      draft = parseDraft(system.readFile(draftPath(mode)));
    } catch (e) {
      error = String(e.message);
    }
  } else {
    mode = "room";
    roomSocket = system.ws;
    system.ws.connect(originSocket);
    nextConnect = Date.now() + 3000;
  }
}

function poll(system, now) {
  if (!system.ws.connected && !system.ws.connecting && now >= nextConnect) {
    origin = originState();
    system.ws.connect(originSocket);
    nextConnect = now + 3000;
  }
  for (const message of system.ws.messages || [])
    hearOrigin(origin, message, now);
  if (fetchingScene && system.fetchBinaryDone) {
    fetchingScene = false;
    try {
      if (!system.fetchBinaryOk) throw Error("Rax scenery unavailable");
      const bytes = system.readFileBytes(scenePath);
      if (!bytes || bytes.byteLength > 1024 * 1024)
        throw Error("Invalid Rax feed size");
      const stage = JSON.parse(utf8(new Uint8Array(bytes))).stage;
      if (
        stage?.room !== "origin" ||
        !Array.isArray(stage.shapes) ||
        !(stage.half > 0 && stage.half <= 128)
      )
        throw Error("Invalid Origin map");
      const key = JSON.stringify([stage.half, stage.shapes]);
      if (key !== stageKey) {
        scene = {
          shapes: stage.shapes.slice().sort((a, b) => a.y1 - b.y1),
          half: stage.half,
        };
        const roof = scene.shapes.find((b) => b.role === "roof");
        if (roof?.round && stage.half !== stoneRadius) {
          stones = flagstones(
            stage.half,
            (x, z) => bowlHeight(x, z, stage.half),
            { court: BOWL_COURT },
          );
          stoneRadius = stage.half;
        }
        if (!roof?.round) {
          stones = null;
          stoneRadius = 0;
        }
        stageKey = key;
        background = null;
      }
      error = "";
    } catch (e) {
      error = String(e.message);
    }
    nextScene = now + (error ? 5000 : 30000);
  }
  if (!fetchingScene && now >= nextScene) {
    system.fetchBinary(mapURL, scenePath);
    fetchingScene = true;
  }
}

export function leave() {
  roomSocket?.close();
  roomSocket = null;
}

function screenX(x) {
  return Math.round(width / 2 + (x - panX) * scale());
}
function screenY(z) {
  return Math.round(height / 2 - (z - panZ) * scale());
}
function scale() {
  return (Math.min(width, height) / 35) * zoom;
}
function ink(api, color) {
  api.ink(color >> 16, (color >> 8) & 255, color & 255);
}

function symbol(api, name, x, y, size, color) {
  const rows = SYMBOLS[name] || SYMBOLS.head;
  const left = x - Math.floor((rows[0].length * size) / 2);
  const top = y - Math.floor((rows.length * size) / 2);
  symbolSquares(SYMBOLS[name] ? name : "head", color, (col, row, c) => {
    ink(api, c);
    api.box(left + col * size, top + row * size, size, size);
  });
}

// Draw each triangle directly into the static page. Panning and zooming
// reuse the game's mesh; a live snapshot never rebuilds the floor.
function drawStones(buffer, tris) {
  const pixels = new Uint32Array(buffer.pixels.buffer);
  const stride = pixels.length / height;
  for (const [a, b, c, inks] of tris) {
    const pts = [a, b, c]
      .map(([x, , z]) => [
        width / 2 + (x - panX) * scale(),
        height / 2 - (z - panZ) * scale(),
      ])
      .sort((a, b) => a[1] - b[1]);
    const [top, mid, bot] = pts;
    const shade = (channel) =>
      Math.round(inks.reduce((sum, v) => sum + ((v >> channel) & 255), 0) / 3);
    const pixel =
      (0xff000000 | (shade(16) << 16) | (shade(8) << 8) | shade(0)) >>> 0;
    const edge = (p, q, y) =>
      p[0] + ((q[0] - p[0]) * (y - p[1])) / (q[1] - p[1]);
    for (
      let y = Math.max(0, Math.ceil(top[1] - 0.5));
      y < Math.min(height, bot[1] - 0.5);
      y++
    ) {
      const row = y + 0.5,
        l = edge(top, bot, row),
        r = row < mid[1] ? edge(top, mid, row) : edge(mid, bot, row);
      const x0 = Math.max(0, Math.ceil(Math.min(l, r) - 0.5)),
        x1 = Math.min(width, Math.ceil(Math.max(l, r) - 0.5));
      if (x0 < x1) pixels.fill(pixel, y * stride + x0, y * stride + x1);
    }
  }
}
function drawStage(api, page) {
  for (const b of scene.shapes) {
    if (b.k !== "box" || ![b.x0, b.x1, b.z0, b.z1].every(Number.isFinite))
      continue;
    const x = screenX(b.x0),
      y = screenY(b.z1);
    ink(
      api,
      b.color ??
        { street: 0x191c23, tower: 0x323741, roof: 0x777a7c }[b.role] ??
        0x606877,
    );
    if (b.round > 0) {
      api.circle(
        screenX((b.x0 + b.x1) / 2),
        screenY((b.z0 + b.z1) / 2),
        Math.round(b.round * scale()),
        true,
      );
      if (b.role === "roof") drawStones(page, stones);
    } else
      api.box(
        x,
        y,
        Math.max(1, screenX(b.x1) - x),
        Math.max(1, screenY(b.z0) - y),
      );
  }
}
function drawObject(api, o, size) {
  const x = screenX(o.x),
    y = screenY(o.z);
  if (o.symbol) {
    symbol(api, o.symbol, x, y, size, o.color);
    return;
  }
  if (o.boxes) {
    for (const b of o.boxes) {
      ink(api, b.color ?? 0xc0c0c0);
      api.box(
        screenX(o.x + b.x - b.w / 2),
        screenY(o.z + b.z + b.d / 2),
        Math.max(1, Math.round(b.w * scale())),
        Math.max(1, Math.round(b.d * scale())),
      );
    }
    return;
  }
  ink(api, o.color);
  api.box(
    x,
    y,
    Math.max(1, Math.round(o.w * scale())),
    Math.max(1, Math.round(o.d * scale())),
  );
}

// Give neighbouring drones separate labels even when their markers nearly overlap.
function drawActors(api, actors, size) {
  const clamp = (n, lo, hi) => Math.max(lo, Math.min(hi, n));
  const occupied = [];
  for (const actor of actors) {
    const x = clamp(screenX(actor.x), 6 * size, width - 6 * size);
    const y = clamp(screenY(actor.z), 20 * size, height - 20 * size);
    const drone = actor.kind === "drone";
    const rgb = drone ? [88, 236, 238] : [255, 173, 69];
    const name = actor.name,
      w = (6 * name.length + 4) * size,
      h = 12 * size;
    let left = clamp(
      x < width / 2 ? x - 8 * size - w : x + 8 * size,
      0,
      width - w,
    );
    let top = clamp(y - h / 2, 16 * size, height - 16 * size - h);
    for (let i = 0; i < occupied.length + 1; i++) {
      const other = occupied.find(
        (r) =>
          left < r.x + r.w &&
          left + w > r.x &&
          top < r.y + r.h &&
          top + h > r.y,
      );
      if (!other) break;
      top = other.y + other.h + size;
      if (top + h > height - 16 * size) {
        top = 16 * size;
        left = clamp(left + w + size, 0, width - w);
      }
    }
    occupied.push({ x: left, y: top, w, h });
    api.ink(...rgb);
    api.line(x, y, clamp(x, left, left + w), clamp(y, top, top + h));
    symbol(
      api,
      drone ? "drone" : "soldier",
      x,
      y,
      size,
      drone ? 0x7fd4ff : 0xffa44c,
    );
    api.ink(22, 26, 38);
    api.box(left, top, w, h);
    api.ink(...rgb);
    api.write(name, { x: left + 2 * size, y: top + size, size, font: "6x10" });
  }
}

function draw3d(api, actors, now, size) {
  moveEye(eye, now);
  if (meshScene !== scene || !mesh) {
    mesh = packStage(scene, stones);
    staticFaces = new Float32Array(mesh.length * 2);
    meshScene = scene;
    cameraStamp = "";
  }
  const stamp = [eye.x, eye.y, eye.z, eye.yaw, eye.pitch, width, height].join(
    "|",
  );
  const project = projection(eye, width, height, api.triangle3d);
  if (stamp !== cameraStamp) {
    projectedCount = 0;
    if (mesh.length && api.projectMesh3d) {
      const cam = cameraParameters(eye, width, height);
      projectedCount = api.projectMesh3d(
        mesh.buffer,
        staticFaces.buffer,
        cam.buffer,
      );
    } else {
      // USB overlays can run on older images without the batch binding.
      const camera = projection(eye, width, height, (...tri) => {
        staticFaces.set(tri, projectedCount++ * 12);
      });
      for (let i = 0; i < mesh.length; i += 12)
        camera.face(
          mesh.subarray(i, i + 3),
          mesh.subarray(i + 3, i + 6),
          mesh.subarray(i + 6, i + 9),
          (mesh[i + 9] << 16) | (mesh[i + 10] << 8) | mesh[i + 11],
        );
    }
    cameraStamp = stamp;
  }
  api.wipe(43, 55, 77);
  hardware = !!api.gpuBegin?.(43, 55, 77);
  try {
    submitBatch(staticFaces, projectedCount, api.triangle3d);
    if (now - origin.lastSnapshot < 2000)
      drawOccupants(
        project,
        actors,
        [...origin.standing, ...origin.objects],
        now,
      );
  } finally {
    if (hardware) api.gpuEnd();
  }
  const labels = [];
  for (const p of actors) {
    if (!Number.isFinite(p.y)) continue;
    const at = project.point([p.x, p.y + 0.45, p.z]);
    if (
      !at ||
      at[0] < 0 ||
      at[0] > width ||
      at[1] < 18 * size ||
      at[1] > height - 18 * size
    )
      continue;
    const w = p.name.length * 6 * size,
      x = Math.round(at[0] - w / 2);
    let y = Math.round(at[1] - 10 * size);
    for (const r of labels.slice().sort((a, b) => b.y - a.y))
      if (x < r.x + r.w && x + w > r.x && Math.abs(y - r.y) < 13 * size)
        y = r.y - 13 * size;
    labels.push({ x, y, w });
    api.ink(22, 26, 38);
    api.box(x - size, y - size, w + 2 * size, 12 * size);
    api.ink(...(p.kind === "drone" ? [88, 236, 238] : [255, 173, 69]));
    api.write(p.name, { x, y, size, font: "6x10" });
  }
}

export function paint(api) {
  const { system, screen, wipe, ink, box, write } = api;
  const now = Date.now();
  if (width !== screen.width || height !== screen.height) background = null;
  width = screen.width;
  height = screen.height;
  const size = width >= 560 && height >= 340 ? 2 : 1;
  wipe(15, 15, 28);
  if (mode === "room") {
    poll(system, now);
    const actors = originActors(origin, now);
    active = actors;
    if (perspective) draw3d(api, actors, now, size);
    else {
      if (scene && !background) {
        background = api.painting(width, height);
        api.page(background);
        wipe(15, 15, 28);
        drawStage(api, background);
        api.page();
      }
      if (background) api.paste(background, 0, 0);
      if (now - origin.lastSnapshot < 2000) {
        for (const o of origin.standing) drawObject(api, o, size);
        for (const o of origin.objects) drawObject(api, o, size);
      }
      drawActors(api, actors, size);
    }
    if (now >= nextReport) {
      system.writeFile(
        "/tmp/rax-state.json",
        JSON.stringify({
          at: now,
          eye: perspective ? [eye.x, eye.y, eye.z] : undefined,
          view: perspective ? "3d" : "map",
          backend: perspective ? (hardware ? "gles" : "cpu") : "map",
          submitted: perspective ? projectedCount : undefined,
          tick: origin.tick,
          frames: origin.frames,
          lastSnapshot: origin.lastSnapshot,
          actors: actors.map((a) => a.name),
          shapes: scene?.shapes.length || 0,
          triangles: stones?.length || 0,
        }),
        false,
      );
      nextReport = now + 1000;
    }
  } else if (draft) {
    if (!background) {
      background = api.painting(width, height);
      api.page(background);
      try {
        wipe(15, 15, 28);
        drawDraft(api, draft, width, height);
      } finally {
        api.page();
      }
    }
    api.paste(background, 0, 0);
  }
  const title = draft?.name || mode;
  ink(16, 15, 27);
  box(0, 0, width, 16 * size);
  box(0, height - 16 * size, width, 16 * size);
  ink(224, 228, 245);
  const hud = { y: 3 * size, size, font: "6x10" };
  if (mode === "room") {
    const focus = perspective
      ? { ...eye, name: "eye" }
      : active.find((p) => p.id === focusId) || active[0];
    if (focus) {
      let x = 4 * size;
      for (const axis of ["x", "y", "z"]) {
        if (axis !== "x") {
          ink(132, 139, 151);
          write(",", { ...hud, x });
          x += 6 * size;
        }
        const coord = Number.isFinite(focus[axis])
          ? focus[axis].toFixed(1)
          : "—";
        ink(AXIS[axis] >> 16, (AXIS[axis] >> 8) & 255, AXIS[axis] & 255);
        write(coord, { ...hud, x });
        x += coord.length * 6 * size;
      }
      ink(219, 224, 233);
      write(focus.name, { ...hud, x: x + 6 * size });
    }
    const status =
      now - origin.lastSnapshot < 2000
        ? perspective
          ? "origin 3d"
          : "origin live"
        : "connecting";
    ink(219, 224, 233);
    write(status, { ...hud, x: width - (status.length * 6 + 4) * size });
  } else write(title, { ...hud, x: 4 * size });
  const controls =
    mode === "room"
      ? perspective
        ? "WASD fly   arrows look   esc Aesel"
        : "arrows pan   +/- zoom   tab coords   esc Aesel"
      : "esc Aesel";
  write(error || controls, {
    x: 4 * size,
    y: height - 13 * size,
    size,
    font: "font_1",
  });
}

export function act({ event, system }) {
  if (perspective && event.is("keyboard:up")) {
    eye.keys.delete(event.key);
    return;
  }
  if (!event.is("keyboard:down")) return;
  if (event.key === "escape") {
    system.jump("aesel");
    return;
  }
  if (mode !== "room") return;
  if (perspective) {
    eye.keys.add(event.key);
    return;
  }
  const step = 3 / zoom;
  switch (event.key) {
    case "tab": {
      if (active.length) {
        const selected = Math.max(
          0,
          active.findIndex((p) => p.id === focusId),
        );
        focusId = active[(selected + 1) % active.length].id;
      }
      return;
    }
    case "arrowleft":
      panX -= step;
      break;
    case "arrowright":
      panX += step;
      break;
    case "arrowup":
      panZ += step;
      break;
    case "arrowdown":
      panZ -= step;
      break;
    case "+":
    case "=":
      zoom = Math.min(6, zoom * 1.25);
      break;
    case "-":
      zoom = Math.max(0.25, zoom / 1.25);
      break;
    default:
      return;
  }
  background = null;
}
