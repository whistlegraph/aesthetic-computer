import { WebGPUOskiewarScene3D } from "./engine/scene3d-webgpu.mjs";
import { flagstones } from "./flagstones.mjs";
import { BOWL_COURT, bowlHeight } from "./skate-bowl.mjs";
import {
  originQuery,
  originState,
  originActors,
  hearOrigin,
} from "./spectator-state.mjs";
import {
  newEye,
  moveEye,
  packStage,
  projection,
  cameraParameters,
  drawOccupants,
  submitBatch,
} from "./spectator-scene.mjs";
import { wasmProjector } from "./wasm/project.mjs";
import { createPack } from "./hud-pack.mjs";
import { livePuppets } from "./facecam-live.mjs";

const canvas = document.querySelector("canvas");
const rooftop = canvas.ariaLabel;
const status = document.querySelector("#status");
const coordinates = ["x", "y", "z"].map((id) => document.getElementById(id));
// The spectator has its own DOM HUD. Repack when a status message wraps,
// including during startup or a disconnect. In a full window use document flow.
const panels = [...document.querySelectorAll("header, footer")];
const puppets = livePuppets();
let puppet, loading, puppetBox;
function layoutHud() {
  const pack = createPack(canvas.clientWidth, canvas.clientHeight, {
    safeX: 12, safeY: 12, gap: 8,
  });
  const slots = panels.map(panel => {
    const { width, height } = panel.getBoundingClientRect();
    return pack.reserve(panel.localName, panel.matches("header") ? "tl" : "bl",
      Math.ceil(width), Math.ceil(height));
  });
  const fits = slots.every(Boolean);
  puppetBox = fits && puppet?.layout(pack, canvas.clientWidth, canvas.clientHeight);
  document.body.toggleAttribute("data-packed", fits);
  if (fits) panels.forEach((panel, i) => {
    panel.style.setProperty("--x", slots[i].x + "px");
    panel.style.setProperty("--y", slots[i].y + "px");
  });
}
const hudResize = new ResizeObserver(layoutHud);
for (const element of [canvas, ...panels]) hudResize.observe(element);
const eye = newEye();
const controls = new Set([
  "w",
  "a",
  "s",
  "d",
  "arrowup",
  "arrowdown",
  "arrowleft",
  "arrowright",
]);
for (const event of ["keydown", "keyup"])
  addEventListener(event, (e) => {
    const key = e.key.toLowerCase();
    if (!controls.has(key) || e.altKey || e.metaKey || e.ctrlKey) return;
    e.preventDefault();
    if (event === "keydown") eye.keys.add(key);
    else eye.keys.delete(key);
  });
addEventListener("blur", () => eye.keys.clear());

async function get(path) {
  const res = await fetch(new URL(path, import.meta.url), {
    cache: "no-store",
  });
  if (!res.ok) throw Error(path + " returned " + res.status);
  return res;
}
async function start() {
  let state = originState(),
    socket,
    stopped = false,
    projectStage,
    stageKey,
    cameraKey;
  const host = await WebGPUOskiewarScene3D.create(canvas, {
    maxTriangles: 65536,
    onDeviceLost: () => {
      stopped = true;
      status.textContent = "Graphics device lost. Reload to reconnect.";
      socket?.close();
    },
  });
  const prepare = await wasmProjector(
    await (await get("./wasm/project.wasm")).arrayBuffer(),
  );
  async function refresh() {
    const { stage } = await (await get("./map")).json();
    if (
      stage?.room !== "origin" ||
      !Array.isArray(stage.shapes) ||
      !(stage.half > 0 && stage.half <= 128)
    )
      throw Error("Invalid Origin map");
    const key = JSON.stringify([stage.half, stage.shapes]);
    if (key !== stageKey) {
      const stones = stage.shapes.some((b) => b.role === "roof" && b.round)
        ? flagstones(stage.half, (x, z) => bowlHeight(x, z, stage.half), {
            court: BOWL_COURT,
          })
        : [];
      projectStage = prepare(packStage(stage, stones));
      stageKey = key;
      cameraKey = null;
    }
  }
  await refresh();
  async function pollMap() {
    if (stopped) return;
    try {
      await refresh();
    } catch {
      /* Keep the last complete rooftop. */
    }
    setTimeout(pollMap, 30000);
  }
  setTimeout(pollMap, 30000);
  const url = new URL("./play", import.meta.url);
  url.protocol = url.protocol === "https:" ? "wss:" : "ws:";
  url.search = originQuery + "&puppets=1";
  function watch() {
    if (stopped) return;
    socket = new WebSocket(url);
    socket.onmessage = ({data}) => {
      const now = performance.now();
      if (data.startsWith('{"type":"facecam-pose"')) {
        puppets.receive(JSON.parse(data), state.members, now);
        // Keep the camera read-only and load the animated avatar only on demand.
        loading ??= import("./spectator-puppet.mjs").then(({ spectatorPuppet }) => {
          puppet = spectatorPuppet(host.scene);
          layoutHud();
        });
        return;
      }
      hearOrigin(state, data, now);
      if (data.startsWith('{"type":"presence"')) puppets.prune(state.members, now);
    };
    socket.onclose = () => {
      puppets.clear();
      state = originState();
      if (!stopped) setTimeout(watch, 1500);
    };
  }
  watch();
  let staticCount = 0;
  function frame(now) {
    if (stopped) return;
    const width = Math.max(1, Math.round(canvas.clientWidth)),
      height = Math.max(1, Math.round(canvas.clientHeight));
    host.resize(width, height);
    moveEye(eye, now);
    const key = [width, height, eye.x, eye.y, eye.z, eye.yaw, eye.pitch].join(
      "|",
    );
    const triangle = (...v) => host.triangle(...v, width, height);
    host.beginFrame();
    if (key !== cameraKey) {
      const projected = projectStage(cameraParameters(eye, width, height));
      submitBatch(projected, projected.length / 12, triangle);
      staticCount = host.scene.triangleCount;
      cameraKey = key;
    } else host.scene.triangleCount = staticCount; // Static vertices precede the actors in the buffer.
    const actors = originActors(state, now);
    if (state.lastSnapshot && now - state.lastSnapshot < 2000)
      drawOccupants(
        projection(eye, width, height, triangle),
        actors,
        [...state.standing, ...state.objects],
        now,
      );
    const face = puppetBox && puppets.frame(state.members, now);
    if (face) puppet.draw(face, puppetBox, width, height, now);
    const description = face ? rooftop + " · @" + face.look.handle + " live puppet" : rooftop;
    if (canvas.ariaLabel !== description) canvas.ariaLabel = description;
    host.present({ clear: [43 / 255, 55 / 255, 77 / 255, 1] });
    status.textContent =
      state.lastSnapshot && now - state.lastSnapshot < 2000
        ? "Origin · live"
        : "Origin · connecting";
    coordinates.forEach((node, i) => {
      const axis = ["x", "y", "z"][i];
      node.textContent = axis.toUpperCase() + " " + eye[axis].toFixed(1);
    });
    canvas.dataset.triangles = host.scene.triangleCount;
    requestAnimationFrame(frame);
  }
  requestAnimationFrame(frame);
}
start().catch((error) => {
  status.textContent = error.message;
});
