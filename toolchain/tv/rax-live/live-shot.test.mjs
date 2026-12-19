import assert from "node:assert/strict";
import test from "node:test";
import { bowlHeight } from "../../../rax/skate-bowl.mjs";
import { installLiveShot, preferCloseCamera } from "./live-shot.mjs";

const actor = { x: 0, y: 1.7, z: 0, yaw: 0 };

test("a close-up never passes a screen face to the game projector", () => {
  const scope = {};
  installLiveShot(scope);
  const front = scope.liveShot(actor, 0, 14, bowlHeight);
  assert.equal("face" in front, false);
  assert.equal(front.faceWeight, 1);
  const back = scope.liveShot(actor, 1.5 * Math.PI / 0.24, 14, bowlHeight);
  assert.equal("face" in back, false);
  assert.equal(back.faceWeight, 0);
});

test("painting lifts the lens and pulls focus toward the mark", () => {
  installLiveShot();
  const standing = liveShot(actor, 0, 14, bowlHeight);
  for (const tool of ["chalkTip", "sprayTip"]) {
    installLiveShot();
    const painting = liveShot(actor, 0, 14, bowlHeight, {
      [tool]: { x: 1, y: 0, z: 1 },
    });
    assert.ok(painting.y > standing.y + 2);
    assert.ok(painting.lx > 0 && painting.ly < standing.ly);
    assert.notEqual(painting.focusDistance, standing.focusDistance);
    assert.ok(painting.aperture > 0);
  }
});

test("turns and sprints keep the shot above the bowl with room for the body", () => {
  installLiveShot();
  for (let i = 0; i < 1800; i++) {
    const t = i / 30;
    const x = 13.8 * Math.cos(t / 2);
    const p = {
      ...actor,
      x,
      y: 1.7 + bowlHeight(x, 0, 14),
      vx: -6.9 * Math.sin(t / 2),
      yaw: Math.floor(t) * 170,
    };
    const s = liveShot(p, t, 14, bowlHeight);
    assert.ok(Object.values(s).every(Number.isFinite));
    assert.ok(s.y >= bowlHeight(s.x, s.z, 14) + 0.37);
    const distance = Math.hypot(s.x - p.x, s.y - p.y + 0.67, s.z - p.z);
    const fraction = (2 * s.focalLength) / ((distance * 24 * 1280) / 720);
    assert.ok(fraction > 0.42 && fraction < 0.87);
    const a = s.yaw * Math.PI / 180, b = s.pitch * Math.PI / 180;
    const forward = (p.x - s.x) * Math.sin(a) + (p.z - s.z) * Math.cos(a);
    for (const y of [p.y + 0.2, p.y - 1.7]) {
      const depth = forward * Math.cos(b) + (y - s.y) * Math.sin(b);
      const up = (y - s.y) * Math.cos(b) - forward * Math.sin(b);
      assert.ok(Math.abs(up) * s.focalLength < 21 * depth);
    }
  }
});

test("the scan pass levels with the back and rises above a prone player", () => {
  installLiveShot();
  const t = (1.5 * Math.PI) / 0.24;
  const s = liveShot(actor, t, 14, bowlHeight);
  assert.ok(s.z < 0 && Math.abs(s.x) < 0.001 && Math.abs(s.pitch) < 1);
  installLiveShot();
  const prone = {
    ...actor,
    z: 13.6,
    y: 4.53,
    yaw: 180,
    prone: true,
    proneT: 1,
  };
  const high = liveShot(prone, t, 14, bowlHeight);
  assert.ok(high.pitch < -60 && high.y > 7 && high.z < prone.z);
});

test("mirror shots are brief and leave the scan pass clear", () => {
  installLiveShot();
  for (let cycle = 0; cycle < 3; cycle++) {
    const start = (cycle * 2 * Math.PI) / 0.24;
    assert.equal(liveFirstPerson(start + 1), false);
    assert.equal(liveFirstPerson(start + 8), true);
    assert.equal(liveFirstPerson(start + 12), false);
    assert.equal(liveFirstPerson(start + 19), false);
  }
});

test("comes around to the face on speech even during a rear pass", () => {
  for (const yaw of [0, 90, -90, 180]) {
    installLiveShot();
    const p = { ...actor, lookYaw: yaw };
    const t = (1.5 * Math.PI) / 0.24;
    liveShot(p, t, 14, bowlHeight);
    const s = liveShot(p, t + 0.02, 14, bowlHeight, null, [], true);
    const a = (yaw * Math.PI) / 180;
    assert.ok(s.x * Math.sin(a) + s.z * Math.cos(a) > 2);
    assert.ok(Math.abs(s.y - p.y) < 0.18);
    assert.ok(s.ly > 1.25);
  }
});

test("a two-shot fits each active body and ignores idle bystanders", () => {
  try {
    globalThis.station = { subject: 0, activeSeats: [0, 2] };
    for (let i = 0; i < 12; i++) {
      installLiveShot();
      const other = {
        ...actor,
        alive: true,
        x: 6 * Math.sin(i),
        z: 6 * Math.cos(i),
      };
      const group = [actor, { ...actor, alive: true, x: 0.5 }, other];
      const s = liveShot(actor, 13, 14, bowlHeight, null, group);
      assert.equal(s.lx, other.x / 2);
      assert.equal(s.lz, other.z / 2);
      for (const p of [actor, other]) {
        const a = (s.yaw * Math.PI) / 180,
          pitch = (s.pitch * Math.PI) / 180;
        const lateral = (p.x - s.x) * Math.cos(a) - (p.z - s.z) * Math.sin(a);
        const depth =
          ((p.x - s.x) * Math.sin(a) + (p.z - s.z) * Math.cos(a)) *
            Math.cos(pitch) +
          (p.y - s.y) * Math.sin(pitch);
        assert.ok((Math.abs(lateral) + 0.38) * s.focalLength < 12 * depth);
      }
    }
  } finally {
    delete globalThis.station;
  }
});

test("widens for a cluster without chasing someone on the far bank", () => {
  try {
    globalThis.station = { subject: 0, activeSeats: [0, 1, 2, 3] };
    const group = [
      actor,
      ...[1, -3, 12].map((x) => ({ ...actor, x, alive: true })),
    ];
    installLiveShot();
    const s = liveShot(actor, 13, 14, bowlHeight, null, group);
    assert.equal(s.lx, -1);
    assert.ok((s.focusDistance * 24) / s.focalLength > 5);
  } finally {
    delete globalThis.station;
  }
});

test("clock adjustments and corrected poses never whip the camera around", () => {
  installLiveShot();
  let prev = liveShot(actor, 0, 14, bowlHeight);
  for (let i = 1; i < 120; i++) {
    const p = {
      ...actor,
      x: i % 2 ? 0.055 : -0.055,
      y: actor.y + (i % 2 ? 0.04 : -0.04),
      yaw: i % 2 ? 10 : -10,
    };
    const now = i / 60;
    const s = liveShot(
      p,
      now + (i % 2 ? 0.15 : -0.15),
      14,
      bowlHeight,
      null,
      [],
      false,
      now,
    );
    assert.ok(Math.hypot(s.x - prev.x, s.y - prev.y, s.z - prev.z) < 0.08);
    assert.ok(Math.abs(s.lx - prev.lx) < 0.03);
    prev = s;
  }
});

test("focus lands on the paint plane and eases back after a short gap", () => {
  installLiveShot();
  const tip = { x: 1.3, y: 0, z: 1.8 };
  const shoot = (frame, held) =>
    liveShot(actor, frame / 60, 14, bowlHeight, held);
  function depth(s, point) {
    const dx = s.lx - s.x,
      dy = s.ly - s.y,
      dz = s.lz - s.z;
    return (
      ((point.x - s.x) * dx + (point.y - s.y) * dy + (point.z - s.z) * dz) /
      Math.hypot(dx, dy, dz)
    );
  }
  let s = shoot(0);
  for (let frame = 1; frame <= 155; frame++) {
    const before = s;
    s = shoot(frame, frame <= 140 ? { sprayTip: tip } : null);
    assert.ok(Math.abs(s.focusDistance - before.focusDistance) < 0.38);
    assert.ok(Math.abs(s.focalLength - before.focalLength) < 2.8);
  }
  assert.ok(Math.abs(depth(s, tip) - s.focusDistance) < 0.06);
  for (let frame = 156; frame <= 420; frame++) s = shoot(frame);
  assert.ok(Math.abs(depth(s, { ...actor, y: 1.03 }) - s.focusDistance) < 0.03);
});

test("busy shots keep both artist and contact in portrait and skip the mirror", () => {
  try {
    globalThis.station = { subject: 0, busy: true, activeSeats: [0, 1] };
    const bystander = { ...actor, x: 6, alive: true };
    for (let i = 0; i < 36; i++) {
      installLiveShot();
      const chalkTip = { x: 3 * Math.cos(i), z: 3 * Math.sin(i), y: 0 };
      const s = liveShot(
        actor,
        8,
        14,
        bowlHeight,
        { chalkTip },
        [actor, bystander],
        true,
      );
      assert.equal(liveFirstPerson(8), false);
      for (const point of [actor, chalkTip]) {
        const yaw = (s.yaw * Math.PI) / 180,
          pitch = (s.pitch * Math.PI) / 180;
        const x = point.x - s.x,
          y = point.y - s.y,
          z = point.z - s.z;
        const fwd = x * Math.sin(yaw) + z * Math.cos(yaw);
        const depth = fwd * Math.cos(pitch) + y * Math.sin(pitch);
        const horiz = x * Math.cos(yaw) - z * Math.sin(yaw);
        const vert = y * Math.cos(pitch) - fwd * Math.sin(pitch);
        assert.ok(Math.abs(horiz) * s.focalLength < 11 * depth);
        assert.ok(Math.abs(vert) * s.focalLength < 19 * depth);
      }
    }
  } finally {
    delete globalThis.station;
  }
});

test("the dolly leads a sprint despite sudden changes of gaze", () => {
  installLiveShot();
  for (let i = 0; i <= 120; i++) {
    const p = {
      ...actor,
      x: -7 + (i * 7) / 60,
      vx: 7,
      lookYaw: i % 2 ? 170 : 0,
    };
    const s = liveShot(p, i / 60, 14, bowlHeight);
    assert.ok(s.x < p.x && s.lx > p.x);
  }
});

test("solo orbit keeps the player near three fifths of the portrait", () => {
  installLiveShot();
  const s = liveShot(actor, 14, 14, bowlHeight);
  assert.ok(Math.hypot(s.x, s.z) < 3.4);
  const fill = (1.85 * s.focalLength) / (s.focusDistance * 24 * 1280 / 720);
  assert.ok(fill > 0.56 && fill < 0.65, String(fill));
});

test("a nearby player only widens the orbit for a brief group shot", () => {
  try {
    globalThis.station = { subject: 0, activeSeats: [0, 1] };
    const players = [actor, { ...actor, x: 5, alive: true }];
    installLiveShot();
    const shot = (t) => liveShot(actor, t, 14, bowlHeight, null, players);
    const solo = (t) => {
      installLiveShot();
      return liveShot(actor, t, 14, bowlHeight);
    };
    assert.deepEqual(shot(6), solo(6));
    assert.equal(shot(13).lx, 2.5);
    assert.deepEqual(shot(15), solo(15));
  } finally {
    delete globalThis.station;
  }
});

test("the shoulder pass glides behind the artist and racks from the body to the floor", () => {
  installLiveShot();
  const shots = [];
  for (let i = 0; i <= 11 * 60; i++) {
    const s = liveShot(actor, i / 60, 14, bowlHeight);
    if (i >= 6 * 60) {
      const prev = shots.at(-1);
      assert.ok(s.x > 0.5 && s.z < -1.2 && s.lz > 0.6);
      assert.ok(Math.hypot(s.x - prev.x, s.y - prev.y, s.z - prev.z) < 0.05);
      assert.ok(Math.abs(s.focusDistance - prev.focusDistance) < 0.09);
      assert.ok(Math.abs(s.focalLength - prev.focalLength) < 0.6);
    }
    shots.push(s);
  }
  const near = shots[6 * 60], dip = shots[7 * 60], far = shots[10 * 60];
  assert.ok(near.yaw + 12 < far.yaw && dip.pitch > far.pitch + 7);
  assert.ok(near.aperture < 1.4 && far.aperture > 2.6);
  assert.ok(dip.focusDistance < 2.2 && far.focusDistance > 5.5);
  const field = s => 360 * Math.atan(12 / s.focalLength) / Math.PI;
  assert.ok(field(shots[8 * 60]) > field(near) + 5);
  assert.ok(field(shots[8 * 60]) > field(far) + 3);
  assert.equal(liveFirstPerson(7), false);
  assert.equal(liveFirstPerson(9), false);
});

test("the return pass crosses shoulders and follows the artist's tilt", () => {
  const at = (t, lookPitch) => {
    installLiveShot();
    return liveShot({ ...actor, lookPitch }, t, 14, bowlHeight);
  };
  const low = at(16, -30), high = at(16, 20);
  assert.ok(low.x < -0.6 && low.z < -1.7);
  assert.ok(high.pitch > low.pitch + 4);
  assert.ok(at(6, 0).x > 0.6);
});

test("only regular stage shots hand off to the closer operator", () => {
  const code = preferCloseCamera(`
    const ghostOf = 0, onAir = true, WALK = {outer: 16};
    const follow = { shot: { liveFollow: true } };
    let groupShot = null;
    if (locked) groupShot = "landing";
    else if (onAir && ghostOf >= 0) {
      const cast = members.filter(liveSubject);
      groupShot = liveGroup(cast);
      groupShot ??= follow?.shot;
    }
    return groupShot ?? "operator";
  `);
  const choose = new Function("snapshot", "locked", code);
  const person = {x: 1, z: 4};
  const world = {players: [person]};
  assert.equal(choose(world, false), "operator");
  assert.equal(choose(world, true), "landing");
  person.swimming = true;
  assert.deepEqual(choose(world, false), { liveFollow: true, focalLength: 55 });
  person.swimming = false;
  person.z = 22;
  assert.deepEqual(choose(world, false), { liveFollow: true, focalLength: 55 });
});

test("a landing stays tight on air and never takes over standby", () => {
  const code = preferCloseCamera(`
    let groupShot = null;
    if (follow?.locked) { groupShot = follow.shot; }
    return groupShot;
  `);
  const choose = new Function("onAir", "follow", code);
  const follow = { locked: true, shot: { liveFollow: true, focalLength: 23 } };
  assert.equal(choose(false, follow), null);
  assert.deepEqual(choose(true, follow), { liveFollow: true, focalLength: 42 });
});
