// 🎨 Corners keep their own colours, and a skinned triangle its place on a
// texture, through the projector's clipping and halving (project.mjs).
import assert from 'node:assert/strict';
import test from 'node:test';
import { Projector, screen } from '../project.mjs';
import { Resident, ResidentGL } from '../resident.mjs';
import { lifeMesh } from '../pool-life.mjs';
import { skylightPool } from '../skylight.mjs';
import { paintWash } from '../bowl-wash.mjs';
import { voyage } from '../bowl-ship.mjs';
import { setSkin, skinOf, SKIN_FLOATS, GLASS_SURFACE, OCEAN_SURFACE, SMOOTH_SURFACE } from '../skin.mjs';
import { model, PAPER } from '../paint.mjs';
import { OskiewarScene3D } from '../../xbox/live/scene3d.mjs';

const corners = (points, colors) => new Float32Array(points.flatMap((p, i) => [...p, ...colors[i]]));
function setup(maxTriangles = 4096) {
  const scene = new OskiewarScene3D({ maxTriangles });
  scene.uvs = new Float32Array(maxTriangles * 12);
  const p = new Projector(scene);
  p.camera({ x: 0, y: 0, z: 0 }, { x: 0, y: 0, z: 1 }, 1);
  return { scene, p };
}
const RGB = [[1, 0, 0], [0, 1, 0], [0, 0, 1]];

test('reused skin scratch isolates nested models and clears untextured gaps and trailing text', () => {
  const face = (tri, key) => tri(...RGB, PAPER, key === undefined ? null : {texture: key});
  const filled = model(({tri}) => {
    for (let i = 0; i < 90; i++) face(tri, 9);
  });
  let child;
  const mixed = model(({tri, rect, text}) => {
    face(tri);
    face(tri, 3);
    child = model(({tri}) => { face(tri, 2); face(tri, 7); });
    rect(0, 0, 0, 1, 1, PAPER);
    face(tri, 8);
    text('water'.repeat(6), 0, 0, 0, 1, PAPER);
  });
  const skin = skinOf(mixed);
  assert.equal(skin.length, mixed.length / 18 * SKIN_FLOATS);
  assert(skin.length > 228 * SKIN_FLOATS);
  for (let i = 0; i < skin.length / SKIN_FLOATS; i++) {
    const key = i === 1 ? 3 : i === 4 ? 8 : null;
    const values = skin.subarray(i * SKIN_FLOATS, (i + 1) * SKIN_FLOATS);
    if (key) assert.deepEqual([...values], [key, 0, 0, 1, 0, 1, 1]);
    else assert(values.every(v => v === -1));
  }
  assert.equal(skinOf(filled)[SKIN_FLOATS], 9);
  assert.equal(skinOf(child)[SKIN_FLOATS], 7);
  assert.equal(skinOf(model(({tri}) => face(tri))), null);
});

test('the versioned offshore grid streams its UVs once per water sample', () => {
  const { scene, p } = setup(100);
  const vertices = new Float32Array(48 * 18), skin = new Float32Array(48 * 7);
  for (let i = 0; i < 48; i++) {
    vertices.set(corners([[-1, 0, 2], [0, 1, 4], [0, 0, 2]], RGB), i * 18);
    skin.set([OCEAN_SURFACE, 0, 0, 1, 0, 1, 1], i * 7);
  }
  setSkin(vertices, skin);
  const resident = new Resident(null, scene), writes = [];
  resident.ready = true;
  resident.device = { queue: { writeBuffer: (buf, offset, src) => writes.push([offset, src.length]) } };
  let allocations = 0;
  resident.store = (record, shape, uv) => {
    assert.equal(shape, vertices);
    assert.equal(uv, skin);
    allocations++;
    record.buffer = { destroy() {} };
  };
  Object.assign(p, { resident, card: true, textures: () => -1 });
  function frame() { scene.beginFrame(); resident.begin(); p.draw(vertices); }
  frame();
  assert.equal(scene.triangleCount, 48, 'unversioned foam stays on the CPU');
  p.ocean = { vertices, skin, revision: 1 };
  frame();
  assert.equal(resident.faces, 48);
  assert.equal(scene.triangleCount, 0);
  frame();
  assert.deepEqual(writes, []);
  vertices[1] += .2;
  skin[1] += .3;
  p.ocean.revision++;
  frame();
  frame();
  assert.equal(allocations, 1);
  assert.deepEqual(writes, [[0, vertices.length], [vertices.byteLength, skin.length]]);
  resident.drop(resident.last);
  frame();
  assert.equal(allocations, 2, 'eviction restores the latest water');
  resident.device = null;
  frame();
  assert.equal(scene.triangleCount, 48, 'WebGL retains CPU ocean projection');
});

test('streaming water rows preserve the entire shaded mesh, textures and foam', () => {
  const keep = {};
  for (const focused of [false, true]) for (const age of [6, 13, 26, 51, 56]) {
    const course = voyage(Date.UTC(2026, 11, 13) / 1000 + age, focused);
    const reference = model(({quad, tri}) => paintWash({quad, tri}, course, true));
    const stream = model(m => paintWash(m, course, true), undefined, keep);
    assert.deepEqual(stream, reference);
    assert.deepEqual(skinOf(stream), skinOf(reference));
  }
});

test('pool sheets follow swimmers, move UVs when shrinking, grow and expire', () => {
  const {scene, p} = setup(500);
  const resident = new Resident(null, scene), writes = [];
  resident.ready = true;
  resident.device = {queue: {writeBuffer(buffer, at, src) {
    writes.push(at);
    buffer.data.set(src, at / 4);
  }}};
  let allocations = 0;
  resident.store = (k, shape, skin, bytes) => {
    allocations++;
    const data = new Float32Array(bytes / 4);
    data.set(shape);
    data.set(skin, shape.length);
    k.buffer = {data, destroy() {}};
  };
  Object.assign(p, {resident, card: true, textures: () => -1});
  function sheet(n, keep) {
    const mesh = keep ? keep.data.subarray(0, n * 18) : new Float32Array(n * 18);
    const skin = keep ? keep.skin.subarray(0, n * SKIN_FLOATS) : new Float32Array(n * SKIN_FLOATS);
    for (let i = 0; i < n; i++) {
      mesh.set(corners([[-1,0,2], [0,1,4], [0,0,2]], RGB), i * 18);
      skin.set([OCEAN_SURFACE, 0, 0, 1, 0, 1, 1], i * SKIN_FLOATS);
    }
    setSkin(mesh, skin);
    return mesh;
  }
  function frame(mesh) {
    scene.beginFrame(); resident.begin();
    scene.triangleCount = 12; // Six world faces and six HUD faces so far.
    p.poolSheet = mesh;
    p.draw(mesh);
    assert.equal(scene.triangleCount, 12);
    assert.equal(resident.sheetStart([2, 6, 10, 15, 18, 22]), 6);
    assert.equal(resident.sheetStart(null), 12);
    const draws = [];
    const pass = {setBindGroup() {}, draw(n) { draws.push(n); }};
    resident.encode(pass);
    assert.deepEqual(draws, [], 'the opaque pass must leave the sheet out');
    resident.encode(pass, true);
    assert.deepEqual(draws, [mesh.length / 18 * 6]);
  }
  const first = sheet(80);
  frame(first);
  frame(first);
  assert.deepEqual(writes, []);
  // paint.mjs reuses the pool's high-water allocation as the tide recedes.
  const small = sheet(48, {data: first, skin: skinOf(first)});
  assert.ok(small.byteLength < small.buffer.byteLength);
  frame(small);
  assert.deepEqual(writes, [0, small.byteLength]);
  assert.equal(resident.last.buffer.data[small.length], OCEAN_SURFACE);
  assert.equal(allocations, 1);
  p.draw(small);
  assert.equal(scene.triangleCount, 12 + 48, 'a second draw leaves the queued sheet intact');
  frame(sheet(90));
  assert.equal(allocations, 1, 'small changes in shoreline use the existing buffer');
  const capacity = resident.pool.bytes;
  assert.equal(resident.bytes, capacity);
  const largest = Math.floor(capacity / ((18 + SKIN_FLOATS) * 4));
  frame(sheet(largest));
  assert.equal(allocations, 1);
  assert.equal(resident.last.buffer.data[largest * 18], OCEAN_SURFACE);
  frame(sheet(largest + 1));
  assert.equal(allocations, 2);
  assert.equal(resident.bytes, resident.pool.bytes);
  assert.equal(resident.live.size, 1);
  resident.begin();
  assert.equal(resident.sheetStart([]), null);
  resident.frameNo += 600;
  resident.evict();
  assert.equal(resident.bytes, 0);
  assert.equal(resident.pool.source, null);
  assert.equal(resident.pool.skin, null);
  frame(small);
  assert.equal(allocations, 3, 'another tide can reuse the record after eviction');
  resident.destroy();
  assert.equal(resident.bytes, 0);
});

test('a school streams one mesh per pose and keeps every swimmer transform', () => {
  const { scene, p } = setup();
  const resident = new Resident(null, scene);
  const writes = [];
  resident.ready = true;
  resident.device = {queue: {writeBuffer(buf, at) { writes.push(at); }}};
  resident.store = k => { k.buffer = {destroy() {}}; };
  Object.assign(p, {resident, card: true, textures: () => -1});
  const {vertices} = lifeMesh('minnow', 1);
  const faces = vertices.length / 18;
  resident.begin();
  p.draw(vertices, -1, 0, 5);
  p.draw(vertices, 1, 0, 5);
  assert.equal(resident.faces, 2 * faces);
  assert.equal(resident.draws[0], resident.draws[1]);
  assert.notEqual(resident.instances[3], resident.instances[23]);
  assert.equal(lifeMesh('minnow', 2).vertices, vertices);
  p.draw(vertices, 0, 0, 5);
  assert.equal(scene.triangleCount, faces, 'a changed pose cannot overwrite the first draw');
  assert.deepEqual(writes, []);
  resident.begin();
  p.draw(vertices, -1, 0, 5);
  p.draw(vertices, 1, 0, 5);
  assert.deepEqual(writes, [0], 'only the animated vertices change');
  assert.equal(resident.faces, 2 * faces);
});

test('untextured hair keeps its buffer between solves and never overwrites a queued pose', () => {
  const { scene, p } = setup(200);
  const mesh = new Float32Array(48 * 18);
  for (let i = 0; i < 48; i++) mesh.set(corners([[-1, 0, 2], [0, 1, 4], [0, 0, 2]], RGB), i * 18);
  mesh.poseRevision = 0;
  let updates = 0;
  const resident = new Resident(null, scene);
  resident.ready = true;
  resident.device = { queue: { writeBuffer(buffer, offset, src) {
    updates++;
    buffer.data.set(src, offset / 4);
  } } };
  resident.store = (k, shape, uv, bytes) => {
    assert.equal(uv, null);
    assert.equal(bytes, shape.byteLength);
    k.buffer = { data: shape.slice() };
  };
  Object.assign(p, {resident, card:true});
  function frame() { scene.beginFrame(); resident.begin(); p.draw(mesh); }
  frame();
  assert.equal(resident.faces, 48);
  const buffer = resident.last.buffer;
  frame();
  assert.equal(updates, 0);
  mesh[1] = .125;
  mesh.poseRevision++;
  p.draw(mesh);
  assert.equal(scene.triangleCount, 48);
  assert.equal(buffer.data[1], 0);
  frame();
  assert.equal(resident.last.buffer, buffer);
  assert.equal(updates, 1);
  assert.equal(buffer.data[1], .125);
});

test('WebGPU streams posed body colours and positions, reusing cloth until its layer moves', () => {
  const { scene, p } = setup(200);
  const mesh = new Float32Array(48 * 18), skin = new Float32Array(48 * SKIN_FLOATS);
  for (let i = 0; i < 48; i++) {
    mesh.set(corners([[-1, 0, 2], [0, 1, 4], [0, 0, 2]], RGB), i * 18);
    skin.set([7, 0, 0, 1, 0, 1, 1], i * SKIN_FLOATS);
  }
  mesh.posed = true;
  setSkin(mesh, skin);
  const resident = new Resident(null, scene), writes = [];
  let layer = 2, allocations = 0;
  resident.ready = true;
  resident.device = { queue: { writeBuffer(buffer, offset, src) {
    writes.push(offset);
    buffer.data.set(src, offset / 4);
  } } };
  resident.store = (record, shape, uv, bytes) => {
    allocations++;
    const data = new Float32Array(bytes / 4);
    data.set(shape);
    data.set(uv, shape.length);
    record.buffer = { data, destroy() {} };
  };
  Object.assign(p, { resident, card: true, textures: () => layer });
  function frame() { scene.beginFrame(); p.resident.begin(); p.draw(mesh); }
  frame();
  assert.equal(resident.faces, 48);
  assert.equal(scene.triangleCount, 0);
  const data = resident.last.buffer.data;
  assert.equal(data[mesh.length], 2);
  mesh[1] = .25;
  mesh[3] = .5;
  frame();
  assert.equal(data[1], .25);
  assert.equal(data[3], .5);
  assert.deepEqual(writes, [0]);
  mesh[1] = .75;
  p.draw(mesh);
  assert.equal(scene.triangleCount, 48, 'a second pose uses the CPU and preserves the first draw');
  assert.equal(data[1], .25);
  layer = 4;
  frame();
  assert.equal(data[1], .75);
  assert.equal(data[mesh.length], 4);
  assert.deepEqual(writes, [0, 0, mesh.byteLength]);
  assert.equal(allocations, 1);
  resident.drop(resident.last);
  frame();
  assert.equal(allocations, 2);
  assert.equal(resident.last.buffer.data[1], .75);
});

test('WebGL updates pose texture rows without overwriting cloth or a queued pose', () => {
  const {scene, p} = setup(1024);
  // Positions end partway through row one. The skin reaches row two.
  const count = 400, mesh = new Float32Array(count * 18), skin = new Float32Array(count * SKIN_FLOATS);
  for (let i = 0; i < count; i++) {
    mesh.set(corners([[-1, 0, 2], [0, 1, 4], [0, 0, 2]], RGB), i * 18);
    skin.set([7, 0, 0, 1, 0, 1, 1], i * SKIN_FLOATS);
  }
  mesh.posed = true;
  setSkin(mesh, skin);
  const rows = [];
  let layer = 2, texels, allocations = 0;
  const gl = {
    activeTexture() {}, bindTexture() {}, texParameteri() {}, deleteTexture() {},
    createTexture() { allocations++; return {}; },
    texImage2D(...args) { texels = args.at(-1).slice(); },
    texSubImage2D(target, level, x, y, width, height, format, type, data) {
      rows.push(height);
      texels.set(data.subarray(0, width * height * 4));
    },
  };
  const resident = new ResidentGL(gl, scene);
  Object.assign(p, {resident, card: true, textures: () => layer});
  function frame() { scene.beginFrame(); resident.begin(); p.draw(mesh); }
  frame();
  assert.equal(resident.faces, count);
  assert.equal(scene.triangleCount, 0);
  mesh[1] = .25;
  frame();
  assert.equal(texels[1], .25);
  assert.equal(texels[mesh.length], 2);
  mesh[1] = .75;
  p.draw(mesh);
  assert.equal(scene.triangleCount, count);
  assert.equal(texels[1], .25);
  layer = 4;
  frame();
  assert.equal(texels[1], .75);
  assert.equal(texels[mesh.length + (count - 1) * SKIN_FLOATS], 4);
  assert.deepEqual(rows, [1, 2]);
  assert.equal(allocations, 1);
  resident.drop(resident.last);
  frame();
  assert.equal(allocations, 2);
  assert.equal(texels[1], .75);
});

test('intact and clipped faces share texture lookups only within one run of one draw', () => {
  const { scene, p } = setup();
  const face = corners([[-1, 0, 2], [0, 1, 4], [0, 0, 2]], RGB);
  const clipped = corners([[-.01, 0, -1], [.01, .01, 1], [.01, -.01, 1]], RGB);
  const mesh = new Float32Array([...face, ...clipped, ...face, ...face, ...face]);
  const keys = [7, 7, 5, 5, 7], resolved = [];
  setSkin(mesh, new Float32Array(keys.flatMap((key, i) => [key, i / 8, 0, 1, 0, 1, 1])));
  for (const offset of [0, 10]) {
    p.textures = key => { resolved.push(key); return key + offset; };
    scene.beginFrame();
    p.draw(mesh);
    assert.equal(scene.triangleCount, 6);
    assert.deepEqual(resolved.splice(0), [7, 5, 7]);
    assert.deepEqual([0, 1, 2, 3, 4, 5].map(i => scene.uvs[i * 12 + 3] - offset), [7, 7, 7, 5, 5, 7]);
    assert.equal(scene.uvs[4 * 12], (3 / 8) / 2, 'each face keeps its own UV');
  }
});

test('direct GPU projection matches the general path for textured, clipped and offscreen faces', () => {
  const faces = [
    corners([[-1, 0, 2], [0, 1, 4], [0, 0, 2]], RGB),
    corners([[20, 0, 2], [22, 1, 2], [20, 1, 3]], RGB),
    corners([[-.01, 0, -1], [.01, .01, 1], [.01, -.01, 1]], RGB),
  ];
  function render(Type, layer) {
    const { scene, p } = setup(8);
    Object.assign(p, { card: true, lens: .8, stretch: .9, shiftX: .1, shiftY: -.2, textures: () => 3 });
    const mesh = new Type(faces.flatMap(face => [...face]));
    setSkin(mesh, new Float32Array(faces.flatMap(() => [layer, .2, .1, 1, 0, 1, 1])));
    p.draw(mesh);
    assert.equal(scene.triangleCount, 3);
    return [scene.frameVertices(), scene.uvs.slice(0, scene.triangleCount * 12)];
  }
  // Only Float32 meshes use the fast path. Both inputs have identical values.
  for (const layer of [7, GLASS_SURFACE, OCEAN_SURFACE, SMOOTH_SURFACE, -1])
    assert.deepEqual(render(Float32Array, layer), render(Float64Array, layer));
});

test('each corner keeps its own colour (no longer the first corner\'s for all three)', () => {
  const { scene, p } = setup();
  p.draw(corners([[-1, 0, 2], [0, 1, 2], [0, 0, 2]], RGB));
  assert.equal(scene.triangleCount, 1);
  const v = scene.vertices;
  assert.deepEqual([...v.subarray(3, 6)], [1, 0, 0]);
  assert.deepEqual([...v.subarray(9, 12)], [0, 1, 0]);
  assert.deepEqual([...v.subarray(15, 18)], [0, 0, 1]);
});

test('a corner made at the near plane is the blend of the two it lies between', () => {
  const { scene, p } = setup();
  p.draw(corners([[-0.01, 0, -1], [0.01, 0.01, 1], [0.01, -0.01, 1]], RGB));
  assert.ok(scene.triangleCount >= 1);
  const v = scene.frameVertices();
  for (let i = 3; i < v.length; i += 6) {
    const sum = v[i] + v[i + 1] + v[i + 2];
    assert.ok(Math.abs(sum - 1) < 1e-5, `a blend of the corners: ${[...v.subarray(i, i + 3)]}`);
  }
});

test('halved shapes blend their colours along the cut', () => {
  const { scene, p } = setup();
  p.halvings = 4; p.lens = 0.5; p.fine = 0.05; // (halving on, edges short)
  p.draw(corners([[-3, -2, 2], [3, -2, 2], [0, 3, 2]], RGB));
  assert.ok(scene.triangleCount > 1, `halved into ${scene.triangleCount}`);
  const v = scene.frameVertices();
  let blended = 0;
  for (let i = 3; i < v.length; i += 6) {
    assert.ok(Math.abs(v[i] + v[i + 1] + v[i + 2] - 1) < 1e-5);
    if (v[i] > 0.01 && v[i + 1] > 0.01) blended++;
  }
  assert.ok(blended > 0);
});

test('a skinned triangle is flagged and carries u/z, v/z, 1/z and its layer', () => {
  const { scene, p } = setup();
  p.textures = (key) => (key === 7 ? 3 : -1);
  const face = corners([[-1, 0, 2], [0, 1, 4], [0, 0, 2]], [[1, 1, 1], [1, 1, 1], [1, 1, 1]]);
  const skin = new Float32Array(SKIN_FLOATS);
  skin.set([7, 0, 0, 1, 0, 1, 1]);
  setSkin(face, skin);
  p.draw(face);
  assert.equal(scene.triangleCount, 1);
  const v = scene.vertices, uv = scene.uvs;
  for (let c = 0; c < 3; c++) assert.ok(v[c * 6 + 5] > 8.5, 'blue lifted by 8: textured');
  for (let c = 0; c < 3; c++) assert.equal(uv[c * 4 + 3], 3, 'the layer');
  const back = (c) => [uv[c * 4] / uv[c * 4 + 2], uv[c * 4 + 1] / uv[c * 4 + 2]];
  for (const [c, want] of [[0, [0, 0]], [1, [1, 0]], [2, [1, 1]]]) {
    const got = back(c);
    assert.ok(Math.abs(got[0] - want[0]) < 1e-5 && Math.abs(got[1] - want[1]) < 1e-5, `corner ${c}: ${got}`);
  }
  assert.ok(uv[2] > uv[6], 'the far corner has the smaller 1/z');
});

test('a texture that is not ready draws its tint, unflagged', () => {
  const { scene, p } = setup();
  p.textures = () => -1;
  const face = corners([[-1, 0, 2], [0, 1, 2], [0, 0, 2]], RGB);
  setSkin(face, new Float32Array([7, 0, 0, 1, 0, 1, 1]));
  p.draw(face);
  assert.ok(scene.vertices[5] < 1.5);
});

test('the skylight keeps its opaque pool on the card with the display mark', () => {
  const pool = skylightPool(), {scene,p} = setup(pool.length / 18 + 256);
  const resident = new Resident(null, scene);
  resident.ready = true;
  resident.store = k => { k.buffer = {}; };
  Object.assign(p, {resident, card:true, marks:true});
  p.camera({x:0,y:6,z:-13}, {x:0,y:-3,z:0}, 1.6);
  for (let i=0; i<6; i++) {
    scene.beginFrame();
    resident.begin();
    p.draw(pool);
  }
  assert.equal(resident.faces, pool.length / 18);
  assert.equal(resident.instances[12], 4);
  assert.equal(scene.triangleCount, 0);
});

test('only solid resident displays track their projected box for the screen glaze', () => {
  const {scene,p} = setup();
  const resident = new Resident(null, scene);
  resident.ready = true;
  resident.store = k => { k.buffer = {}; };
  const bounds = new Float32Array(4);
  Object.assign(p, {resident, card:true, marks:true, screenBounds:bounds, stretch:1.5, shiftX:.1, shiftY:-.2});
  const mesh = new Float32Array(48*18);
  for (let i=0; i<48; i++) mesh.set(corners([[-1,0,3],[0,1,4],[1,-1,3]], RGB), i*18);
  const frame = (z = 0) => {
    bounds.set([Infinity,Infinity,-Infinity,-Infinity]);
    scene.beginFrame();
    resident.begin();
    p.draw(mesh,0,0,z);
    return [...bounds];
  };
  screen(mesh);
  for (let i=0; i<6; i++) frame();
  assert.equal(resident.count, 0);
  const original = frame();
  screen(mesh, true);
  for (let i=0; i<6; i++) frame();
  assert.equal(resident.count, 1);
  assert.equal(resident.instances[12], 4);
  assert.equal(scene.triangleCount, 0);
  for (let i=0; i<2; i++) {
    assert.ok(bounds[i] <= original[i]+1e-6);
    assert.ok(bounds[i+2] >= original[i+2]-1e-6);
  }
  frame(-3);
  assert.ok(bounds[0] <= -1 && bounds[1] <= -1 && bounds[2] >= 1 && bounds[3] >= 1);
});

test('stone can skip alpha checks up to the first cutout, respecting gaps, portals and texture reuse', () => {
  const {scene,p} = setup();
  const resident = new Resident(null, scene);
  resident.coveredLayers = new Uint8Array([0, 1, 0]);
  resident.ready = true;
  resident.store = k => { k.buffer = {}; };
  Object.assign(p, { resident, card:true, textures:key=>key });
  const mesh = new Float32Array(100*18), skin = new Float32Array(100*SKIN_FLOATS);
  for (let i=0; i<100; i++) {
    mesh.set(corners([[-1,0,3],[0,1,4],[1,-1,3]], RGB), i*18);
    skin[i*SKIN_FLOATS] = i<75 ? 1 : 2;
  }
  setSkin(mesh,skin);
  for (let i=0; i<6; i++) {
    scene.beginFrame();
    resident.begin();
    p.draw(mesh);
  }
  const draw = (fast = true) => {
    const rows = [];
    let pipe = 'normal';
    resident.encode({
      setBindGroup() {},
      setPipeline(next) { pipe = next; },
      draw(count,n,first) { rows.push([pipe,first/6,count/6]); },
    }, false, 'normal', fast && 'covered');
    assert.equal(pipe, 'normal');
    return rows;
  };
  assert.deepEqual(draw(), [['covered',0,75],['normal',75,25]]);
  assert.deepEqual(draw(false), [['normal',0,100]]);
  resident.skip(59,26);
  assert.deepEqual(draw(), [['covered',0,59],['normal',85,15]]);
  resident.coveredLayers[1] = 0;
  assert.deepEqual(draw(), [['normal',0,59],['normal',85,15]]);
});

test('fixed arena skips a hidden run on both cards without shifting the skin or next instance', () => {
  const {scene, p} = setup();
  const resident = new Resident(null, scene);
  resident.ready = true;
  resident.store = record => { record.buffer = {}; };
  Object.assign(p, { resident, card: true, textures: () => 1 });
  const faces = 32 + 512 + 33, mesh = new Float32Array(faces * 18), skin = new Float32Array(faces * 7);
  for (let i = 0; i < faces; i++) {
    const z = i >= 32 && i < 544 ? -4 : 4;
    mesh.set(corners([[-1, 0, z], [0, 1, z], [0, 0, z]], RGB), i * 18);
    skin.set([1, 0, 0, 1, 0, 1, 1], i * 7);
  }
  setSkin(mesh, skin);
  function frame() {
    scene.beginFrame();
    resident.begin();
    p.draw(mesh, 0, 0, 0, 0, 0, 1, 0, true);
  }
  for (let i = 0; i < 5; i++) frame();
  assert.equal(resident.faces, 65);
  assert.equal(resident.instances[15], faces, 'texture data begins after the full mesh');
  p.draw(mesh, 0, 0, 10, 0, 0, 1, 0, true);
  assert.equal(resident.faces, faces + 65);
  const expected = [[0, 32 * 6], [544 * 6, 33 * 6], [0, faces * 6]];
  const gpu = [], gl = [];
  resident.encode({setBindGroup() {}, draw(count, n, first, instance) { gpu.push([first, count, instance]); }});
  assert.deepEqual(gpu, expected.map(([first,count], i) => [first, count, i === 2 ? 1 : 0]));
  resident.gl = { uniform4fv() {}, uniform1i() {}, activeTexture() {}, bindSampler() {}, bindTexture() {},
    drawArrays(mode, first, count) { gl.push([first, count]); } };
  ResidentGL.prototype.draw.call(resident, {});
  assert.deepEqual(gl, expected);
  p.camera({x:0,y:0,z:-10}, {x:0,y:0,z:0}, 1);
  frame();
  assert.equal(resident.faces, faces, 'an old crop cannot survive a camera move');
});
