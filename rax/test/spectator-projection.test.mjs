import test from "node:test";
import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import {
  cameraParameters,
  newEye,
  moveEye,
  projection,
} from "../spectator-scene.mjs";
import { wasmProjector } from "../wasm/project.mjs";

test("Wasm and the older AC OS projector agree across the near plane, behind the eye and outside the viewport", async () => {
  const eye = { ...newEye(), x: 0, y: 0, z: 0, yaw: 0, pitch: 0 };
  const params = cameraParameters(eye, 640, 360);
  const expected = [];
  const camera = projection(eye, 640, 360, (...t) => expected.push(...t));
  const triangles = [
    [
      [-0.1, 0, 1],
      [0.1, 0, 1],
      [0, 0.1, 1],
    ],
    [
      [0, 0, 0],
      [-0.1, -0.1, 1],
      [0.1, -0.1, 1],
    ],
    [
      [0, 0, 0.25],
      [0.1, 0, -1],
      [0, 0.1, 1],
    ],
    [
      [0, 0, -1],
      [0.2, 0, -1],
      [0, 0.1, -1],
    ],
    [
      [50, 0, 2],
      [51, 0, 2],
      [50, 1, 2],
    ],
  ];
  const world = new Float32Array(
    triangles.flatMap(([a, b, c]) => {
      camera.face(a, b, c, 0xab3421);
      return [...a, ...b, ...c, 171, 52, 33];
    }),
  );
  const prepare = await wasmProjector(
    await readFile(new URL("../wasm/project.wasm", import.meta.url)),
  );
  const project = prepare(world);
  const actual = project(params);
  assert.equal(actual.length, expected.length);
  assert.ok(actual.length >= 36);
  actual.forEach((v, i) => assert.ok(Math.abs(v - expected[i]) < 0.0001));
  assert.throws(() => project(params.subarray(1)));
  assert.throws(() => prepare(new Float32Array(1)));
  assert.equal(prepare(new Float32Array(0))(params).length, 0);
  assert.throws(() => project(params), /expired/);
});
test("camera flies along its pitch with bounded elapsed time and stops on release", () => {
  const eye = newEye();
  eye.keys.add("w");
  moveEye(eye, 100);
  moveEye(eye, 3100);
  assert.ok(eye.y < 3.5 && eye.z > -8);
  assert.ok(
    Math.abs(Math.hypot(eye.x - 4, eye.y - 3.5, eye.z + 8) - 0.6) < 1e-6,
  );
  eye.keys.clear();
  const before = eye.z;
  moveEye(eye, 3200);
  assert.equal(eye.z, before);
});
