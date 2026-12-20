// 🛫 The idle flyover: a path with no corners that comes round.
import { Projector } from '../project.mjs';
import { WALK } from '../bowl-walk.mjs';
import { bowlHeight } from '../skate-bowl.mjs';
import test from 'node:test';
import assert from 'node:assert/strict';
import { actionShot, flyover, guestShot, guestHop, GUEST_HOP_MS, homeDroneShot, liveFollowDirector, liveGroupDirector, raisedWatches, tvGuestDirector, wristDirector, zoomDirector } from '../flyover.mjs';

test('the tour comes round, never jumps, never goes under the ground, and is never asked to fly absurdly fast', () => {
  const tour = flyover(33);
  assert.ok(tour.seconds > 120 && tour.seconds < 300, `a lap is ${tour.seconds.toFixed(0)} s`);
  let last = tour.at(0), fastest = 0, lowest = Infinity, highest = 0;
  for (let t = 1 / 30; t <= tour.seconds + 1; t += 1 / 30) {
    const p = tour.at(t), v = Math.hypot(p.x - last.x, p.y - last.y, p.z - last.z) * 30;
    fastest = Math.max(fastest, v); lowest = Math.min(lowest, p.y); highest = Math.max(highest, p.y);
    assert.ok([p.x, p.y, p.z, p.lx, p.ly, p.lz].every(Number.isFinite));
    last = p;
  }
  assert.ok(fastest < 45, `fastest ${fastest.toFixed(1)} m/s`);
  assert.ok(lowest >= 1.6 && highest > 100, `from ${lowest.toFixed(1)} m to ${highest.toFixed(0)} m up`);
  const a = tour.at(0), b = tour.at(tour.seconds);
  assert.ok(Math.hypot(a.x - b.x, a.y - b.y, a.z - b.z) < 1e-6, 'the end is the beginning');
});

test('it looks at something that is not itself', () => {
  const tour = flyover(33);
  for (let t = 0; t < tour.seconds; t += 0.5) {
    const p = tour.at(t);
    assert.ok(Math.hypot(p.lx - p.x, p.ly - p.y, p.lz - p.z) > 1, `at ${t} s`);
  }
});

test('the spectator fits the living group on a wide or narrow screen', () => {
  const snapshot = { players: [null, { alive: false, x: 1000, y: 100, z: 400 }, { x: -9, y: 2, z: -5 }],
    heads: [['head-1', 6, 5, 3]], rockets: [{ x: 1, y: 4, z: 10 }] };
  assert.equal(actionShot({ players: [null] }, [], 1), null);
  for (const aspect of [2, 0.45]) {
    const shot = actionShot(snapshot, [], aspect);
    const tanY = aspect < 1 ? Math.min(Math.sqrt(3), 1 / aspect) : 1;
    for (const [x, y, z] of [[-9, 0.3, -5], [-9, 2.3, -5], [6, 5, 3], [1, 4, 10]]) {
      const dy = y - shot.y, dz = z - shot.z;
      const depth = -0.6 * dy + 0.8 * dz;
      assert.ok(depth > 0);
      assert.ok(Math.abs(x - shot.x) < depth * aspect * tanY * 0.8);
      assert.ok(Math.abs(0.8 * dy + 0.6 * dz) < depth * tanY * 0.8);
    }
    assert.ok(Math.abs(shot.lx) < 3, 'the fallen player cannot pull the frame away');
  }
});

test('idle eyes share a spaced flight pattern over origin and look toward one another', () => {
  const eyes = ['tuyo', 'hizu', 'xoke'];
  const peer = id => ({id, x:3, y:7, z:4});
  for (let t=0; t<120; t+=0.5) {
    const spots = eyes.map(id=>{
      const peers = eyes.filter(other=>other!==id).map(peer);
      const shot = homeDroneShot(id, peers, t);
      assert.deepEqual(shot, homeDroneShot(id, peers.reverse(), t));
      assert.deepEqual([shot.lx, shot.ly, shot.lz], [3,7,4]);
      assert.ok(Math.hypot(shot.x,shot.z)<=10.001 && shot.y>5);
      return shot;
    });
    for (let i=0; i<spots.length; i++) {
      const a=spots[i], b=spots[(i+1)%spots.length];
      assert.ok(Math.hypot(a.x-b.x,a.z-b.z)>9);
    }
  }
  for (const peers of [[], [{id:'xoke',x:120,y:8,z:60}]]) {
    const shot=homeDroneShot('tuyo',peers,10);
    assert.deepEqual([shot.lx,shot.ly,shot.lz],[0,2,0]);
  }
});

test('the TV holds brief pauses and shares the shot among walking guests only', () => {
  const pick = tvGuestDirector();
  const members = [4,1,0,-1,3,2,5].map(seat=>({seat,idle:seat===1}));
  const players = Array.from({length:6},(_,i)=>({alive:i!==2,skyEntry:i===3,vx:1,vz:0}));
  assert.equal(pick(0,-1,members),-1);
  assert.equal(pick(100,0,members,players),0);
  assert.equal(pick(900,0,members,players),0);
  players[0].vx=0;
  assert.equal(pick(2500,0,members,players),0,'pause for a moment');
  assert.equal(pick(3000,0,members,players),4,'skip parked, dead and falling guests');
  assert.equal(pick(3010,4,members,players),4);
  assert.equal(pick(12000,4,members,players),4);
  assert.equal(pick(12020,4,members.reverse(),players),5);
  assert.equal(pick(12040,5,members,players),5);
  players[0].vz=-1;
  assert.equal(pick(21100,5,members,players),0,'wrap around to the first walking seat');
  assert.equal(pick(21200,-1,members),-1);
  assert.equal(pick(38000,5,members,players),5,'a fresh title starts a new shot');
  players[0].vz=players[4].vx=0;
  assert.equal(pick(48000,5,members,players),5,'stay when nobody else moves');
});

test('the gold eye and guest camera agree on the player, rim and empty bowl', () => {
  const half = 14, player = { x: 0, y: 1.7, z: 0, yaw: 0 };
  const empty = guestShot('orbit', null, 0, half);
  assert.ok(empty.y > 3 && empty.z > 9);
  assert.notEqual(guestShot('orbit', null, 2, half).x, empty.x);
  for (const yaw of [0, 90, 180, 270]) {
    const a = yaw * Math.PI / 180;
    const shot = guestShot('chase', { ...player, yaw }, 0, half);
    const behind = (player.x - shot.x) * Math.sin(a) + (player.z - shot.z) * Math.cos(a);
    assert.ok(Math.abs(behind - 4.4) < .001);
    assert.ok(shot.y > player.y && shot.pitch < 0);
  }
  assert.ok(guestShot('chase', { ...player, z: -10 }, 0, half).y > 5);
  const overview = guestShot('overview', player, 0, half);
  assert.deepEqual(guestShot('overview', null, 0, half), overview, 'overview works with no players');
  // Project every point on the rim into the camera's narrower field.
  const pitch = overview.pitch * Math.PI / 180;
  for (let i = 0; i < 96; i++) {
    const a = i * Math.PI / 48;
    const x = half * Math.sin(a), y = 4.1 - overview.y, z = half * Math.cos(a) - overview.z;
    const forward = y * Math.sin(pitch) + z * Math.cos(pitch);
    const up = y * Math.cos(pitch) - z * Math.sin(pitch);
    assert.ok(Math.max(Math.abs(x), Math.abs(up)) * overview.focalLength / (12 * forward) < .94);
  }
});

const host = { x: 0, y: 1.7, z: 0, alive: true, wrist: true };
const airborne = { seat: 0, x: 0, y: 2.5, z: -3, yaw: 358, pitch: -15 };
test('LIVE takes the launch, returns to other artists, then visits the wrist again', () => {
  const choose = wristDirector();
  const shot = at => choose({ ...airborne, at }, host, at);
  assert.equal(choose({ ...airborne, ...host, at: 0 }, host, 0), null, 'wait for head clearance');
  for (let t = 0; t <= 28000; t += 100) {
    const frame = shot(100 + t);
    if (t < 5000 || (t >= 24000 && t < 28000)) {
      assert.equal(frame.wristSeat, 0);
      assert.equal(frame.z, -3);
    } else assert.equal(frame, null);
  }
  assert.equal(choose(null, host, 28200), null);
  assert.ok(shot(28300), 'a fresh launch takes priority again');
});

test('the wrist follows live poses smoothly and drops lost devices immediately', () => {
  const choose = wristDirector();
  const d = { ...airborne, at: 100 };
  choose(d, host, 100);
  const moved = choose({ ...d, x: 2, yaw: 2, pitch: 5 }, host, 180);
  assert.ok(moved.x > 0 && moved.x < 2);
  assert.ok(moved.yaw < 2 || moved.yaw > 358, 'short turn through north');
  assert.ok(moved.pitch > -15 && moved.pitch < 5);
  assert.equal(choose(d, host, 1600), null);
  assert.equal(choose({ ...d, at: 1700 }, { ...host, wrist: false }, 1700), null);
  assert.equal(choose({ ...d, at: 1800 }, { ...host, alive: false }, 1800), null);
  assert.equal(choose({ ...d, at: 1900, seat: 3, x: 4 }, host, 1900).x, 4);
});

test('LIVE follows any zooming player, keeps one shot and hands off on release', () => {
  const live = zoomDirector();
  const take = (at, list) => {
    live.update(list, at);
    return live.shot(at, i => i !== 2);
  };
  const first = [0, 1.8, false], second = [3, 2, true];
  assert.equal(take(0, [[2, 2, false]]), null, 'no idle or absent players');
  assert.equal(take(100, [first]).seat, 0);
  assert.equal(take(200, [second, [0, 2.5, false]]).zoom, 2.5);
  assert.equal(take(300, [second]).outside, true);
  assert.equal(take(400, []), null);
  assert.equal(take(500, [first]).seat, 0);
  assert.equal(live.shot(1000, () => true), null, 'lost feed');
});

test('long zooms share time with each other and the regular director', () => {
  const live = zoomDirector();
  for (let now = 0; now <= 24000; now += 100) {
    live.update([[3, 2, false], [0, 1.5, false]], now);
    const shot = live.shot(now, () => true);
    assert.equal(shot?.seat, now < 5000 || now === 24000 ? 3 : now < 10000 ? 0 : undefined);
  }
});

test('LIVE frames a raised watch once, tracks turns and releases on lowering', () => {
  const watches = raisedWatches();
  let yaw = 0;
  const shot = now => watches.shot(now, () => ({ ...host, yaw }));
  watches.update(2, true, 0);
  assert.equal(shot(150), null);
  const first = shot(210);
  assert.equal(first.wristSeat, 2);
  assert.ok(first.x > 0 && first.lz > first.z && first.pitch < 0);
  yaw = 90;
  const turn = shot(300);
  assert.ok(Math.abs(turn.x - first.z) < 1e-6 && Math.abs(turn.z + first.x) < 1e-6);
  for (let at = 900; at <= 4500; at += 900) watches.update(2, true, at);
  assert.equal(shot(4510), null);
  assert.deepEqual(watches.seats(4510), [2]);
  watches.update(2, false, 4600);
  watches.update(2, true, 5000);
  assert.equal(shot(5300).wristSeat, 2);
  watches.update(2, false, 5301);
  assert.equal(shot(5302), null);
  assert.deepEqual(watches.seats(5302), []);
});

test('LIVE skips unavailable wearers and forgets missed releases and room changes', () => {
  const watches = raisedWatches();
  const body = { ...host, yaw: 0 };
  watches.update(1, true, 0);
  watches.update(0, true, 10);
  assert.equal(watches.shot(300, () => body).wristSeat, 1);
  for (const missing of [null, { ...body, alive: false }, { ...body, wrist: false }])
    assert.equal(watches.shot(320, seat => seat === 1 ? missing : body).wristSeat, 0);
  assert.equal(watches.shot(1700, () => body), null);
  assert.deepEqual(watches.seats(2700), []);
  watches.update(1, true, 3000);
  watches.clear();
  assert.equal(watches.shot(3300, () => body), null);
});

test('LIVE fits moving pairs, a third player on the bank and their paint in the narrow frame', () => {
  const view = new Projector();
  for (const aspect of [240/427, 16/9]) {
    const shoot = liveGroupDirector();
    const cast = [{seat:0}, {seat:1}];
    let wide = 0;
    for (let frame = 0; frame < 720; frame++) {
      const t = frame / 30;
      const players = [
        {x:9*Math.cos(t), y:1.7, z:9*Math.sin(t)},
        {x:-8*Math.cos(t), y:1.7+2*Math.abs(Math.sin(t)), z:-8*Math.sin(t)},
        {x:14, y:WALK.y+1.7, z:0},
      ];
      if (frame === 180) cast.push({seat:2});
      const tip = {x:players[0].x-3, y:0, z:players[0].z};
      const s = shoot(1000*t, cast, i => players[i], [{holder:0, sprayTip:tip}], WALK, aspect);
      if (!s) continue;
      wide++;
      assert.ok(s.y > WALK.y && s.focalLength > 0);
      view.camera(s, {x:s.lx,y:s.ly,z:s.lz}, aspect, 0, 2*Math.atan(12/s.focalLength)*180/Math.PI);
      const fits = (x,y,z) => {
        const pt = view.project(x,y,z);
        assert.ok(pt && Math.abs(pt.x) < .9 && Math.abs(pt.y) < .9, 'safe margin at frame '+frame);
      };
      for (const {seat} of cast) {
        const p = players[seat];
        for (const offset of [-.35,.35]) {
          fits(p.x+offset,p.y+.25,p.z);
          fits(p.x,p.y-1.7,p.z+offset);
        }
      }
      fits(tip.x,tip.y,tip.z);
    }
    assert.equal(wide, 600);
  }
});

test('LIVE returns to the solo director when a partner leaves the bowl', () => {
  const shoot = liveGroupDirector(), cast = [{seat:0},{seat:1}];
  const a = {x:0,y:1.7,z:0}, b = {...a,x:2};
  const take = (now, other) => shoot(now, cast, i => i ? other : a, [], WALK, 9/16);
  assert.ok(take(0,b));
  assert.equal(take(16,{...b,skyEntry:true}),null);
  assert.equal(take(32,{...b,x:80}),null);
  assert.equal(take(48,null),null);
  assert.equal(shoot(64,cast.slice(0,1),()=>a,[],WALK,9/16),null);
  assert.ok(take(80,b));
});

test('LIVE fits the solo player and airborne enemies, then follows one by ID until it leaves', () => {
  const view = new Projector();
  for (const aspect of [9/16, 16/9]) {
    const shoot = liveGroupDirector();
    const take = (now, rows) => shoot(now, [{seat:0}], () => host, [], WALK, aspect, rows);
    const boss = ['a', 21, 13, -10, 0, 'brass-molar', 0];
    const head = ['b', -6, 2, 4, 0];
    const wide = take(0, [boss, head]);
    view.camera(wide, {x:wide.lx,y:wide.ly,z:wide.lz}, aspect, 0, 2*Math.atan(12/wide.focalLength)*180/Math.PI);
    for (const [x,y,z] of [[0,0,0], [0,1.9,0], [-6,2,4], [21,14.5,-10], [22.5,13,-10]]) {
      const p = view.project(x,y,z);
      assert.ok(p && Math.abs(p.x) < .9 && Math.abs(p.y) < .9);
    }
    for (let now = 250; now < 2000; now += 250) take(now, [boss, head]);
    const close = take(2000, [boss, head]);
    assert.deepEqual([close.lx, close.ly, close.lz], boss.slice(1,4));
    const follow = take(2100, [head, ['a',20,12,-10,0,'brass-molar',1]]);
    assert.ok(follow.lx > 20 && follow.lx < 21 && follow.ly > 12 && follow.ly < 13);
    assert.equal(take(2200, [head]).lx, -3, 'back to the player and the remaining enemy');
    assert.equal(take(2300, []), null, 'hand back to the solo director');
  }
});

test('LIVE excludes friendly drones and follows the trainer only during attack', () => {
  const shoot = liveGroupDirector();
  const rows = [['friend', -10, 3, 2, 0, 'friendly-drone'], ['trainer', 4, 3, 2, 0, 'practice-drone']];
  const take = (now, phase) => shoot(now, [{seat:0}], () => host, [], WALK, 9/16, rows, {phase});
  assert.equal(take(0,'approach'), null);
  assert.equal(take(100,'attack').lx, 2);
  assert.equal(take(200,'retreat'), null);
});

test('LIVE alternates solo play, the encounter and the enemy, and reacquires after a respawn', () => {
  const shoot = liveGroupDirector();
  const take = (now, id, x) => shoot(now, [{seat:0}], () => host, [], WALK, 9/16, [[id,x,3,0,0]]);
  for (let now = 0; now < 24000; now += 100) {
    const shot = take(now, 'first', 8);
    const age = now % 12000;
    if (age >= 8000) assert.equal(shot, null, 'operator follows the player');
    else assert.equal(shot.lx, age >= 2000 && age < 5000 ? 8 : 4);
  }
  for (let now = 27000; now <= 29000; now += 100) {
    const shot = take(now, 'next', -6);
    assert.equal(shot.lx, now < 29000 ? -3 : -6);
  }
});


test('LIVE trails travel and leads the frame, clearing the bank on both canvas shapes', () => {
  const members = [{seat:0}], view = new Projector();
  for (const aspect of [9/16, 16/9]) {
    for (let x=0; x<=WALK.outer; x+=.25) for (let yaw=0; yaw<360; yaw+=15) {
      const floor = r => bowlHeight(Math.min(r,WALK.inner),0,WALK.inner);
      const dx = Math.sin(yaw*Math.PI/180), dz = Math.cos(yaw*Math.PI/180);
      const p = {...host, x, y:floor(x)+1.7, yaw:yaw+90, vx:4*dx, vz:4*dz};
      const {shot:s, locked} = liveFollowDirector()(0,0,members,[p],()=>p,WALK);
      assert.equal(locked,false);
      assert.ok((s.lx-p.x)*dx+s.lz*dz > 1.5);
      if (x<7) assert.ok((s.x-p.x)*dx+s.z*dz < -5);
      assert.ok(Math.hypot(s.x-p.x,s.y-p.y,s.z) > 6);
      for (let k=.05;k<=1;k+=.05) {
        const bottom = p.y-1.3, sight = bottom+(s.y-bottom)*k;
        assert.ok(sight > floor(Math.hypot(p.x+(s.x-p.x)*k,s.z*k)), 'camera sees over bank');
      }
      view.camera(s, {x:s.lx,y:s.ly,z:s.lz}, aspect, 0, 2*Math.atan(12/s.focalLength)*180/Math.PI);
      for (const height of [-1.7,.25]) for (const side of [-.4,.4]) {
        const q = view.project(p.x+side,p.y+height,p.z);
        assert.ok(q && Math.abs(q.x)<.87 && Math.abs(q.y)<.87);
      }
    }
  }
});

test('LIVE holds the displayed seat through sinking, death, rebirth and the landing wave', () => {
  const follow = liveFollowDirector(), members = [{seat:0,handle:'jeffrey'},{seat:1,handle:'other'}];
  const body = {...host, life:1, yaw:359};
  const take = (now,pick,current,pose=current) =>
    follow(now,pick,members,[current,host],i=>i ? host : pose,WALK);
  const first = take(0,0,body);
  const turn = take(50,0,{...body,yaw:1});
  assert.ok(Math.hypot(first.shot.x-turn.shot.x,first.shot.z-turn.shot.z)<.2);
  const sinking = {...body,x:18,y:-10,yaw:90,swimming:true,seaTicks:48};
  const dead = {...sinking,y:-22,alive:false,drowned:true};
  const born = {...body,life:2,skyEntry:true,reborn:true,y:31.7};
  const landed = {...body,life:2};
  for (const [now,pick,latest,shown] of [[500,0,sinking], [600,1,dead,sinking], [800,-1,dead],
      [850,1,born,dead], [900,1,born], [1800,1,{...born,y:6}], [1900,1,landed], [2800,1,landed]]) {
    const {locked,seat,shot} = take(now,pick,latest,shown);
    assert.equal(locked,true);
    assert.equal(seat,0);
    assert.ok(Math.abs(shot.ly-(shown ?? latest).y)<1);
    if (shot.ly<0) assert.ok(Math.hypot(shot.x,shot.z)>WALK.outer && shot.y<0);
  }
  assert.equal(take(3200,1,landed).seat,1);
});

test('LIVE follows a death when the operator goes to standby but releases a vacated seat', () => {
  const follow = liveFollowDirector(), members = [{seat:0,handle:'first'}];
  const take = (now,pick,p) => follow(now,pick,members,[p],()=>p,WALK);
  take(0,0,host);
  const dead = {...host,alive:false};
  assert.equal(take(50,-1,dead).seat,0);
  assert.equal(take(8050,-1,dead).seat,0);
  members[0].handle='next';
  assert.equal(take(8100,-1,host),null);
  assert.equal(take(8200,0,host).locked,false);
  assert.equal(take(8250,0,null),null);
});

test('a spectator hop rises, takes the short turn and can be redirected in flight', () => {
  const start = guestShot('orbit', null, 0, 14);
  const end = guestShot('overview', null, 0, 14);
  assert.equal(guestHop(start, end, 0), start);
  const mid = guestHop(start, end, GUEST_HOP_MS/2);
  assert.ok(mid.y > (start.y + end.y)/2 && mid.y < end.y);
  const bearing = Math.atan2(mid.lx-mid.x, mid.lz-mid.z)*180/Math.PI;
  assert.ok(Math.abs(bearing-mid.yaw) < 1e-6, 'the center of the bowl stays in frame');
  assert.ok(mid.focalLength > start.focalLength && mid.focalLength < end.focalLength);
  const next = guestShot('orbit', null, 1, 14);
  assert.equal(guestHop(mid, next, 0), mid);
  assert.equal(guestHop(mid, next, GUEST_HOP_MS), next);
  const turn = guestHop({...start, yaw:179}, {...next, yaw:-179}, GUEST_HOP_MS/2);
  assert.equal(turn.yaw, 180);
});
