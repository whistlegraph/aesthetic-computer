// node rax/test/live-reflection-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const probe = `
import { createView } from './view.mjs';
import { Projector } from './project.mjs';
import { model } from './paint.mjs';
import { drawGuestEye } from './spectator-models.mjs';
import { skinOf, SKIN_FLOATS, OCEAN_SURFACE } from './skin.mjs';
import { keyOf } from './textures.mjs';
import { unpackBodyPose } from './reel-format.mjs';
import { spawn, STAGE, STAGE_HALF, MAX_PLAYERS, CFG } from './world.mjs';
import { FULL_AT, DRAIN_AT, WASH_END, bowlLevel } from './bowl-ship.mjs';
const canvas = document.querySelector('#game'), view = await createView(canvas);
const eyes = [12, 20, 32].map(n => model(pen => drawGuestEye(pen, n)));
const draw = Projector.prototype.draw;
let calls, shirt, body;
const shirtKey = keyOf('fn:shirtqr:225');
const factory = 'url:' + new URL('./whistlegraph-factory.png', location.href);
const factoryKey = keyOf(factory);
window.factoryReady = () => view.textures.sources().some(s => s.name === factory && s.state === 'ready');
Projector.prototype.draw = function (mesh, x, y, z, yaw, pitch, ...rest) {
  if (mesh.posed && skinOf(mesh)) {
    const skin = skinOf(mesh), uv = [], front = [];
    for (let i = 0; i < skin.length; i += SKIN_FLOATS) {
      if (skin[i] === factoryKey) front.push(...skin.subarray(i + 1, i + SKIN_FLOATS));
      if (skin[i] === shirtKey) uv.push(...skin.subarray(i + 1, i + SKIN_FLOATS));
    }
    body = mesh;
    shirt = { faces: mesh.length / 18, uv, front };
  }
  if (eyes.some(eye => eye.length === mesh.length && eye.every((v,i) => v === mesh[i])))
    calls.push({ x, y, z, yaw, pitch, viewerZ: this.eye.z });
  return draw.call(this, mesh, x, y, z, yaw, pitch, ...rest);
};
window.sample = async (live, guests, yaw = 0, pitch = 0) => {
  globalThis.liveQR = live ? {} : null;
  const camera = { x: .4, y: 1.7, z: 9, yaw, pitch };
  const members = Array.from({ length: guests }, () => ({ seat: -1, guestView: { mode: 'orbit', subject: 0 } }));
  for (let i = 0; i < 3; i++) {
    calls = [];
    view.render({ camera, roomKey: STAGE, half: STAGE_HALF, roof: true, players: [], members,
      watchOnly: true, seat: -1, episodeCamera: true, bare: true, shadows: false, windSeconds: 0, sunAt: .34 });
    await new Promise(requestAnimationFrame);
  }
  return calls;
};
window.markSample = () => {
  globalThis.liveQR = {};
  globalThis.station = {host:0};
  const overlay = Projector.prototype.overlay;
  const marks = [];
  Projector.prototype.overlay = function(mesh, w, h, translucent, opacity) {
    if (!this.worldOnly && opacity > 0) marks.push(opacity);
    return overlay.apply(this, arguments);
  };
  try {
    const player = { ...spawn(0), alive:true, x:0, y:1.7, z:0, skyEntry:false };
    for (const [frameAt, alive] of [[100,true],[200,false],[600,false],[1000,false],[1400,true]]) {
      view.render({ camera:{x:0,y:1.7,z:9,yaw:0,pitch:0}, frameAt, roomKey:STAGE, half:STAGE_HALF, roof:true,
        players:[{...player,alive}], members:[{seat:0,handle:'jeffrey'}], watchOnly:true, seat:-1,
        episodeCamera:true, bare:true, shadows:false, windSeconds:0, sunAt:.34 });
    }
  } finally {
    Projector.prototype.overlay = overlay;
  }
  return marks.map(n => Math.round(n*100));
};
window.captionSample = (first, host = 0, seconds = .2) => {
  globalThis.liveQR = {};
  globalThis.station = { host };
  const player = { ...spawn(0), alive:true, x:0, y:1.7, z:0, yaw:0, pitch:0, skyEntry:false };
  const member = { seat:0, handle:'jeffrey', colors:[{r:230,g:55,b:136},{r:66,g:140,b:230}] };
  const line = { ...member, room:STAGE, text:'hello there', vox:{ words:[{w:'hello',s:0,e:.4},{w:'there',s:.7,e:1.1}] } };
  const overlay = Projector.prototype.overlay, captions = [];
  Projector.prototype.overlay = function(mesh, w, h) {
    if (!this.worldOnly && mesh.length) {
      const ys = [];
      for (let i = 1; i < mesh.length; i += 6) ys.push(h/2 - mesh[i]);
      captions.push({ top:Math.min(...ys)/h, height:Math.max(...ys)-Math.min(...ys), vertices:mesh.length });
    }
    return overlay.apply(this, arguments);
  };
  try {
    view.render({ camera:first ? null : {x:0,y:1.7,z:-9,yaw:0,pitch:0}, roomKey:STAGE, half:STAGE_HALF, roof:true,
      players:[player], members:[member], watchOnly:true, seat:first ? 0 : -1, me:first ? player : null,
      mirrored:first, episodeCamera:true, bare:true, shadows:false, windSeconds:0, sunAt:.34,
      chat:{lines:[line], [seconds >= 1.1 ? 'captionTail' : 'vox']:{line, word:seconds >= .7 ? 1 : 0, seconds}}, episodeHud:{text:line.text, speaker:'@jeffrey', said:0} });
  } finally {
    Projector.prototype.overlay = overlay;
  }
  return captions;
};
window.poolSample = async () => {
  // Put the local swimmer last. Counting submitted triangles catches a
  // full mirror buffer even when the projector still receives draw calls.
  globalThis.raxGlass = true;
  globalThis.liveQR = null;
  const seat = MAX_PLAYERS - 1, results = [];
  const members = Array.from({length:MAX_PLAYERS}, (_,i) => ({seat:i,handle:i===seat?'jeffrey':'guest'+i}));
  const previous = Projector.prototype.draw;
  let frame, sheet;
  Projector.prototype.draw = function(mesh, x, y, z, ...rest) {
    const before = this.scene.triangleCount, residentBefore = this.resident?.faces || 0;
    const result = draw.call(this, mesh, x, y, z, ...rest);
    const count = this.scene.triangleCount - before + (this.resident?.faces || 0) - residentBefore;
    if (this.forward[2] < 0) {
      if (mesh.posed && count) frame.bodies++;
      if (mesh.posed && z > 9) frame.self = count;
      if (skinOf(mesh)?.[0] === OCEAN_SURFACE && count) {
        sheet = mesh;
        frame.waterAfterSelf = frame.self > 0;
        frame.residentWater = this.resident?.sheetIndex >= 0;
      }
      frame.full = this.scene.triangleCount >= this.scene.maxTriangles;
    } else if (sheet && mesh === sheet) frame.shared = true;
    return result;
  };
  try {
    for (const [age,dive] of [[FULL_AT+2,false],[FULL_AT+10,true],[DRAIN_AT+6,false],[WASH_END+2,false]]) {
      const level = bowlLevel(age);
      const players = members.map(({seat:i}) => ({...spawn(i), seat:i, alive:true, skyEntry:false,
        x:i===seat?0:(i%2?1:-1)*(1+i%3), z:i===seat?10:6-Math.floor(i/2),
        y:level?level+(dive?-.4:.48):CFG.eyeHeight, swimming:!!level, onGround:!level,
        yaw:0, pitch:0, vx:0, vy:0, vz:0}));
      for(let j=0;j<2;j++) {
        frame = {bodies:0, self:0, waterAfterSelf:false, shared:false};
        sheet = null;
        view.render({roomKey:STAGE, half:STAGE_HALF, roof:true, stageScheme:'practice',
          players, members, seat, me:players[seat], bare:true, shadows:false, sunAt:.34,
          windSeconds:Date.UTC(2026,11,13)/1000+age});
        await new Promise(requestAnimationFrame);
      }
      results.push({...frame, wet:!!level, seats:players.length});
    }
  } finally { Projector.prototype.draw = previous; }
  return results;
};
window.shirtSample = async (handle, pitch, live) => {
  globalThis.liveQR = live ? {} : null;
  const camera = { x: 0, y: 1.05, z: -1.15, yaw: 0, pitch: 0 };
  const player = { ...spawn(0), alive: true, x: 0, y: 1.7, z: 0, yaw: 0, pitch, skyEntry: false, onGround: true };
  const members = [{ seat: 0, handle, name: '@jeffrey', colors: [0x0099ff] }];
  const filmSample = { actors: [] };
  for (let i = 0; i < 3; i++) {
    shirt = body = null;
    filmSample.actors.length = 0;
    view.render({ camera, filmSample, roomKey: STAGE, half: STAGE_HALF, roof: true, players: [player], members,
      watchOnly: true, seat: -1, episodeCamera: live, bare: true, shadows: false, windSeconds: 0, sunAt: .34 });
    await new Promise(requestAnimationFrame);
  }
  const [pose] = filmSample.actors.find(([mesh]) => mesh.indices);
  const replay = unpackBodyPose(pose.indices, pose.vertices, new Float32Array(body.length));
  if (pose.skin !== skinOf(body) || !body.every((v,i) => Number.isFinite(v) && v === replay[i]))
    throw Error('the recorded outfit differs from the live body');
  return shirt;
};`;

const app = createRaxServer({ guests: true });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({ channel: 'chrome', args: ['--enable-unsafe-swiftshader'] });
  const page = await browser.newPage({ viewport: { width: 360, height: 640 } });
  page.on('pageerror', error => console.error(error.message));
  await page.route('**/reflection-test*', route => route.fulfill({
    contentType: 'text/html',
    body: '<style>*{margin:0}canvas{width:100vw;height:100vh}</style><canvas id="game"></canvas><script type="module">' + probe + '</script>',
  }));
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/reflection-test?gl=1&grain=0');
  await page.waitForFunction(() => window.sample);
  assert.deepEqual(await page.evaluate(() => sample(false, 2)), [], 'ordinary episode cameras stay clean');
  const live = await page.evaluate(() => sample(true, 0));
  assert.equal(live.length, 1);
  assert.ok(live[0].viewerZ > 13.65, 'the reflected camera sees the eye');
  assert.deepEqual([live[0].x, live[0].y, live[0].z], [.4, 1.7, 9]);
  const shared = await page.evaluate(() => sample(true, 2, 5, -3));
  assert.equal(shared.length, 2, 'one LIVE eye and one shared guest shot');
  assert.ok(shared.every(call => call.viewerZ > 13.65), 'no eyes in the direct shot');
  assert.ok(Math.abs(shared[0].yaw - 5 * Math.PI / 180) < .001);
  assert.ok(Math.abs(shared[0].pitch - 3 * Math.PI / 180) < .001);
  assert.deepEqual(await page.evaluate(() => {
    globalThis.raxGlass = false;
    return sample(true, 2);
  }), [], 'no extra eyes when reflections are off');

  const printed = await page.evaluate(() => shirtSample('jeffrey', 0, false));
  assert.ok(printed.front.length && printed.front.every(n => n > 0 && n < 1));
  assert.ok(printed.uv.length && printed.uv.every(n => n > 0 && n < 1));
  await page.waitForFunction(() => factoryReady());
  assert.deepEqual(await page.evaluate(() => shirtSample('jeffrey', -54, true)), printed,
    'LIVE keeps Factory on the chest and the QR on the back when the host looks down');
  const plain = await page.evaluate(() => shirtSample('someone', 0, true));
  assert.ok(plain.faces > 0 && plain.faces < printed.faces, 'the sleeves and shorts change the silhouette');
  assert.deepEqual(plain.front, []);
  assert.deepEqual(plain.uv, []);
  assert.deepEqual(await page.evaluate(() => shirtSample('someone', 0, false)), plain,
    'a matching display name, seat and palette do not confer the outfit');
  assert.deepEqual(await page.evaluate(() => shirtSample('Jeffrey', 0, false)), printed,
    'the original wearer gets the full outfit back in the same seat');
  const [first, third, other, pause] = await page.evaluate(() =>
    [captionSample(true), captionSample(false), captionSample(true, 1), captionSample(true, 0, .5)]);
  assert.equal(first.length, 1, 'one host caption, no lower subtitle');
  assert.equal(third.length, 1);
  assert.equal(other.length, 1);
  assert.equal(pause.length, 1, 'the caption holds between words');
  assert.equal((await page.evaluate(() => captionSample(true, 0, 1.55))).length, 1, 'last word outlives audio');
  assert.deepEqual(await page.evaluate(() => captionSample(true, 0, 2.1)), [], 'tail expires');
  assert.notEqual(first[0].top, third[0].top, 'third person still tracks the projected head');
  assert.equal(first[0].height, third[0].height);
  assert.equal(first[0].vertices, third[0].vertices);
  assert.ok(first[0].top > 0 && first[0].top < .5 && third[0].top < .5);
  assert.ok(other[0].top > .75 && other[0].height < first[0].height, 'other seats keep their lower subtitles');
  assert.deepEqual(await page.evaluate(() => markSample()), [50,100], 'only the two frames between fall and return carry the mark');
  for (const shot of await page.evaluate(() => poolSample())) {
    assert.equal(shot.full, false, 'the bank has space for the entire scene');
    assert.equal(shot.bodies, shot.seats, 'every swimmer is reflected');
    assert.ok(shot.self > 0, 'the last seat sees its own body');
    assert.equal(shot.waterAfterSelf, shot.wet);
    if (shot.wet) assert.equal(shot.residentWater, true, 'the reflected sheet reached the GPU');
    assert.equal(shot.shared, shot.wet, 'both cameras see the same water');
  }
} finally {
  await browser?.close();
  await app.close();
}
