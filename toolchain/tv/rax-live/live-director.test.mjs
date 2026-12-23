import test from "node:test";
import assert from "node:assert/strict";
import { runInNewContext } from "node:vm";
import { readFileSync } from "node:fs";
import {
  installDirector,
  stageReady,
  hostRequired,
  liveViewport,
  liveScale,
  coarseScale,
  broadcastProfile,
  canUseFullHD,
  nativeCameraPixels,
} from "./live-director.mjs";
import { installLiveShot } from "./live-shot.mjs";
import { installArtTour } from "./live-tour.mjs";
import { speechRows, placeMarker } from "../../../rax/hud.mjs";
import { patchView } from "./live-overlay.mjs";

function scene() {
  const station = { host: 0, speakingUntil: 0 };
  const members = [
    { seat: 0 },
    { seat: 1 },
    { seat: 2, idle: true },
    { seat: -1 },
  ];
  const snapshot = {
    players: members.map(() => ({ alive: true, vx: 0 })),
    items: [],
  };
  const world = { station };
  runInNewContext(`(${installDirector})()`, world);
  const live = (m) => m.seat >= 0 && !m.idle && snapshot.players[m.seat].alive;
  return {
    station,
    members,
    snapshot,
    shot: (t) => world.liveSubjectSeat(members, snapshot, live, t),
  };
}

test("prefer other artists, hold through brief changes, then follow a new stroke", () => {
  const { station, shot, snapshot, members } = scene();
  assert.equal(shot(0), 1);
  snapshot.items.push({ holder: 0, sprayTip: { x: 1 } });
  assert.equal(shot(3000), 1);
  assert.equal(shot(4800), 0);
  snapshot.items = [];
  members[2].idle = false;
  snapshot.players[2].vx = 8;
  assert.equal(shot(9800), 2);
  assert.equal(station.host, 0);
});

test("cut immediately on exit, drift through an empty room and recover on arrival", () => {
  const { station, shot, snapshot, members } = scene();
  members[1].idle = true;
  assert.equal(shot(0), 0);
  station.host = -1;
  members.shift();
  members[0].idle = false;
  assert.equal(shot(10), 1);
  snapshot.players[1].alive = false;
  assert.equal(shot(15), -1);
  const world = {};
  runInNewContext(`(${installArtTour})()`, world);
  const empty = (t) =>
    world.liveTour(
      t,
      14,
      () => 0,
      null,
      null,
      () => -1,
    );
  assert.notEqual(empty(2).x, empty(3).x);
  snapshot.players[1].alive = true;
  assert.equal(shot(50), 1);
  assert.equal(station.host, -1);
});

test("one guest does not monopolize the camera, and voice stays with host", () => {
  const { shot, station } = scene();
  const shots = Array.from({ length: 120 }, (_, i) => shot(i * 1000));
  const guests = shots.filter((i) => i === 1).length;
  assert.ok(guests > 60 && guests < 120);
  station.speakingUntil = 135000;
  assert.equal(shot(130000), 0);
});

test("a vacant stage is valid only for a continuing show, never a lost connection", () => {
  const vacant = {
    room: "origin",
    host: -1,
    seat: -1,
    watchOnly: true,
    subject: -1,
    ghostOf: -1,
    open: true,
    age: 50,
  };
  assert.equal(stageReady(vacant), true);
  assert.equal(stageReady(vacant, true), false);
  // The host is waived only for a studio or an explicitly unattended show.
  assert.equal(hostRequired(), true);
  assert.equal(hostRequired({studio: true}), false);
  assert.equal(hostRequired({unattended: true}), false);
  assert.equal(stageReady(vacant, hostRequired({unattended: true})), true);
  assert.equal(
    stageReady({ ...vacant, host: 0, subject: 1, ghostOf: 1 }, true),
    true,
  );
  for (const patch of [
    { room: "elsewhere" },
    { seat: 0 },
    { watchOnly: false },
    { open: false },
    { age: 3001 },
    { ghostOf: 1 },
    { subject: undefined },
  ])
    assert.equal(stageReady({ ...vacant, ...patch }), false);
});

test("a cut between nearby players clears the previous shoulder and focus", () => {
  const world = { station: { subject: 1 } };
  const init = () => installLiveShot(world);
  const pose = { x: 1, y: 1.8, z: 0, yaw: 0 };
  init();
  world.liveShot({ ...pose, yaw: 135, prone: true }, 5, 14, () => 0);
  world.station.subject = 2;
  const take = () => world.liveShot(pose, 5.01, 14, () => 0);
  const cut = take();
  init();
  assert.deepEqual({ ...cut }, { ...take() });
});

test("only the Rax camera's top-level session requests native pixels", () => {
  const window = {};
  const writes = [];
  const init = runInNewContext(`(${nativeCameraPixels})`, {
    window, location: {origin:"https://rax.ac"},
    sessionStorage: {setItem: (...args) => writes.push(args)},
  });
  init();
  assert.deepEqual(writes, []);
  window.top = window;
  init();
  assert.deepEqual(writes, [["ac-density", "1"]]);
});

test("portrait profiles keep square pixels and native feeds skip enlargement", () => {
  assert.deepEqual(broadcastProfile("auto"), broadcastProfile("1080"));
  const { width: W, height: H } = liveViewport;
  assert.equal(W * 3, 720);
  assert.equal(H * 3 - 1, 1280);
  assert.equal(
    liveScale,
    "scale=720:1281:flags=neighbor,crop=720:1280:0:0,setsar=1",
  );
  assert.equal(coarseScale, "scale=720:1280:flags=neighbor,setsar=1");
  assert.equal(broadcastProfile("180").filter, coarseScale);
  assert.equal(broadcastProfile().filter, liveScale);
  assert.equal(broadcastProfile("720").filter, "setsar=1");
  assert.equal(broadcastProfile("1080").filter, "setsar=1");
  assert.match(broadcastProfile("540").filter, /720:1280:flags=lanczos/);
  for (const width of [180, 540, 720, 1080]) {
    const p = broadcastProfile(String(width));
    assert.deepEqual(p.viewport, { width, height: width * 16 / 9 });
  }
});

test("full HD needs a visible native shot and spare capture capacity", () => {
  const ready = { canvas: { w: 1080, h: 1920 }, picture: true, fps: 30, rate: 50, longestGapMs: 60 };
  assert.equal(canUseFullHD(ready), true);
  for (const patch of [
    { rate: 41.5 }, { fps: 60 }, { picture: false }, { rate: NaN },
    { rate: 46, longestGapMs: 72 }, { rate: 53, longestGapMs: 61 }, { longestGapMs: NaN },
    { canvas: { w: 540, h: 960 } }, { canvas: { w: 1080, h: 960 } },
  ]) assert.equal(canUseFullHD({ ...ready, ...patch }), false);
  assert.equal(canUseFullHD({ ...ready, fps: 60, rate: 59.8 }), true);
});

for (const density of ["240", "540", "720", "1080"])
test(`speech stays readable inside the ${density} portrait feed`, () => {
  const { viewport: { width: W, height: H }, speechUnit } = broadcastProfile(density);
  const src = patchView(
    readFileSync(new URL("../../../rax/view.mjs", import.meta.url), "utf8"),
    speechUnit,
  );
  assert.ok(src.includes(`liveCamera ? ${speechUnit} : Math.max(hud.unit`));
  const body = src.slice(
    src.indexOf("const x = Math.round(point.x * W / 2);", src.indexOf("function markSpeech(")),
    src.indexOf("markers.push({ id: 'own-speech'"),
  );
  const hud = { safeX: 8, safeY: 8 };
  const speech = { words: [{w: "testing"}, {w: "portrait"}, {w: "x".repeat(120)}],
    index: 2, letter: 119, inks: [0xffffff] };
  for (const x of [-0.98, 0, 0.98]) {
    const dims = runInNewContext(body + ";({x,y,w,h,u,rows})", {
      W,
      H,
      hud,
      liveCamera: true,
      u: speechUnit,
      point: { x, y: 0.98, depth: 3 },
      projector: { sy: 0.8 },
      headSize: 1,
      speechRows,
      speech,
    });
    assert.ok(dims.u * 720 / W >= 5 && dims.u * 720 / W <= 6);
    const {w, h, u} = dims;
    const at = placeMarker(W, H, {x: W/2 + dims.x - w/2, y: H/2 - dims.y - h, w: w+u, h: h+u}, [], u, hud);
    assert.ok(at && at.x >= hud.safeX && at.x + at.w <= W - hud.safeX);
    assert.ok(at.y >= hud.safeY && at.y + at.h <= H - hud.safeY);
    assert.equal(dims.rows.flat().find(g => g.lit)?.ch, "x");
  }
});

test("a sustained stroke preempts a quiet shot and survives timers and chat", () => {
  const { station, shot, snapshot } = scene();
  assert.equal(shot(0), 1);
  snapshot.items = [{ holder: 0, chalkTip: { x: 0, y: 0, z: 1 } }];
  assert.equal(shot(600), 1);
  assert.equal(shot(1000), 0);
  assert.deepEqual([...station.activeSeats], [0]);
  assert.equal(station.busy, true);
  for (let ms = 1200; ms <= 60000; ms += 200) assert.equal(shot(ms), 0);
  snapshot.items = [];
  snapshot.players[1].vx = 7;
  assert.equal(shot(60600), 0);
  assert.equal(shot(60800), 1);
  station.speakingUntil = 80000;
  snapshot.items = [{ holder: 1, sprayTip: { x: 0, y: 0, z: 1 } }];
  assert.equal(shot(70000), 1);
  snapshot.items = [];
  snapshot.players[1].vx = 0;
  assert.equal(shot(71000), 0);
  assert.equal(station.busy, false);
});
