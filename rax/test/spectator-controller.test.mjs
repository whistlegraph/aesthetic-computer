import test from 'node:test';
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {Room} from '../room.mjs';
import {Controller,readGamepads,stick,lookCurve,OUTER,LOOK_CURVE,padLayout,padName,padHint} from '../controller.mjs';
import {moveFreecam} from '../freecam.mjs';
import {parseSource,sourceFrame} from '../object-language.mjs';

test('one handle claims one player, held by its newest connection; an older one identifying late cannot take it back',()=>{
 const messages=[];const room=new Room((ws,data)=>messages.push({ws,...data}));
 const a={},b={},c={};const first=room.add(a,true),second=room.add(b,true);
 first.welcomed=second.welcomed=true;
 second.handle='Jeffrey';second.ready=true;room.assign();
 assert.equal(second.seat,0);
 first.handle='jeffrey';first.ready=true;room.assign();
 assert.equal(second.seat,0);assert.equal(first.seat,-1);
 assert.equal(room.match.seats.filter(Boolean).length,1);assert.equal(room.match.phase,'waiting');
 const other=room.add(c);other.handle='another';room.assign();assert.equal(other.seat,1);
 assert.equal(messages.filter(m=>m.type==='presence').at(-1).members.length,2);
 room.remove(a);assert.equal(second.seat,0);assert.equal(other.seat,1);
});
test('the looking eye flies as a drone: it takes up speed, never more on a diagonal, drifts to a hover, stops at the edge of the air',()=>{
 const camera={x:0,y:2,z:0,yaw:0,pitch:0};
 let p=moveFreecam(camera,{fwd:1,right:1,up:0},.1);
 assert.ok(Math.hypot(p.x,p.z)>0&&Math.hypot(p.x,p.z)<.6,'slower off the mark than at speed');
 for(let i=0;i<120;i++)p=moveFreecam(p,{fwd:1,right:1,up:0},1/60);
 assert.ok(Math.abs(Math.hypot(p.vx,p.vz)-6)<.05,'six metres a second, diagonal or not');
 const let_go=moveFreecam(p,{fwd:0,right:0,up:0},1/60);
 assert.ok(Math.hypot(let_go.x-p.x,let_go.z-p.z)>.05,'let go, it drifts on');
 for(let i=0;i<600;i++)p=moveFreecam(p,{fwd:0,right:0,up:0},1/60);
 assert.equal(Math.hypot(p.vx,p.vy,p.vz),0,'and comes to a hover');
 let high={...camera,y:49999.9};
 for(let i=0;i<60;i++)high=moveFreecam(high,{fwd:0,right:0,up:1,boost:true},1/60);
 assert.equal(high.y,50000);assert.equal(high.vy,0);assert.deepEqual(camera,{x:0,y:2,z:0,yaw:0,pitch:0});
});
test('drone boost scales continuously with trigger pressure', () => {
  const speed = (boost) => {
    let camera = { x: 0, y: 2, z: 0, yaw: 0, pitch: 0 };
    for (let i = 0; i < 180; i++) {
      camera = moveFreecam(camera, { fwd: 1, right: 0, up: 0, boost }, 1 / 60);
    }
    return Math.hypot(camera.vx, camera.vz);
  };
  for (const [pressure, expected] of [[0, 6], [0.5, 11], [1, 16]]) {
    assert.ok(Math.abs(speed(pressure) - expected) < 0.01);
  }
});
test('controller deadzone, edge actions, disconnect and pane focus',()=>{
 assert.deepEqual(stick(.1,.05),[0,0]);assert.deepEqual(stick(1,0),[1,0]);
 const c=new Controller();const p={id:'8BitDo Pro test',index:0,connected:true,mapping:'standard',axes:[0,0,0,0],buttons:Array.from({length:17},()=>({pressed:false,value:0}))};
 c.sample([p]);p.axes=[1,0,.6,-.5];p.buttons[6]={pressed:true,value:0.75};
 const zoom=c.sample([p]);assert.equal(zoom.lt,0.75);assert.equal(zoom.jump,false);
 p.buttons[0].pressed=true;
 const active=c.sample([p]);assert.equal(active.right,1);assert.equal(active.jump,true);assert.ok(active.lookX>0&&active.lookY<0);
 assert.equal(c.sample([p]).jump,false);assert.equal(c.sample([p],false).right,0);
 assert.equal(c.sample([p],true).jump,false,'held button cannot fire when pane gains focus');
 assert.equal(c.sample([]).right,0);assert.equal(c.id,null);
});
test('an 8BitDo M30 is known by name and plays without sticks', () => {
  assert.equal(padLayout('8BitDo M30 gamepad (STANDARD GAMEPAD)'), 'm30');
  assert.equal(padLayout('8BitDo Pro test'), 'standard');
  assert.equal(padName('8BitDo M30 gamepad (STANDARD GAMEPAD)'), '8BitDo M30');
  assert.equal(padName('Wireless Controller (STANDARD GAMEPAD Vendor: 054c Product: 0ce6)'), 'DualSense');
  const c = new Controller();
  const buttons = Array.from({ length: 17 }, () => ({ pressed: false, value: 0 }));
  const pads = [{ id: '8BitDo M30 gamepad (STANDARD GAMEPAD)', index: 0, connected: true, mapping: 'standard', buttons, axes: [0, 0, 0, 0] }];
  const press = (...on) => { buttons.forEach((b, i) => (b.pressed = on.includes(i))); return c.sample(pads); };
  press(); assert.equal(c.fresh, null, 'untouched, nothing is said');
  let s = press(12, 15); // up and right: walk, turning
  assert.equal(c.layout, 'm30');
  assert.deepEqual(c.fresh, { name: '8BitDo M30', layout: 'm30', id: '8BitDo M30 gamepad (STANDARD GAMEPAD)', buttons: 17, axes: 4, mapping: 'standard' }, 'first touched, it is named, with what it says of itself');
  assert.ok(s.fwd > 0 && s.lookX > 0 && !s.right && !s.lookY);
  assert.ok(!s.dup && !s.dright, 'the d-pad alone opens nothing');
  assert.ok(c.held.includes('D+'));
  s = press(12); assert.equal(c.fresh, null, 'and named once');
  s = press(4, 12); assert.ok(s.right < 0 && s.fwd > 0 && !s.wrist, 'L steps left, still walking');
  s = press(6); assert.ok(s.right > 0 && !s.lt, 'R steps right');
  s = press(4, 6, 12); assert.ok(!s.right && !s.fwd && s.lookY < 0, 'L and R: the d-pad looks');
  press();
  s = press(2); assert.equal(s.prompt, false, 'X waits');
  s = press(2, 15); assert.ok(s.dright && !s.lookX, 'X held, the d-pad is a d-pad');
  s = press(2, 4, 14); assert.ok(s.wrist && s.lookX < 0, 'X and L: the wrist');
  s = press(2, 6); assert.equal(s.lt, 1, 'X and R: the zoom');
  s = press(); assert.equal(s.prompt, false, 'and that X was a shift');
  press(2); s = press(); assert.equal(s.prompt, true, 'X alone, let go, is X');
  assert.equal(press().prompt, false);
  s = press(2, 3); assert.ok(s.zoomClick && !s.camera, 'X and Y: L3');
  press();
  s = press(7); assert.ok(s.use, 'C is RT');
  press(); s = press(5); assert.ok(s.focus, 'Z is RB');
  press();
  assert.equal(padHint('[RB] lock on / [DH] next', 'm30'), '[Z] lock on / [X][DH] next');
  assert.equal(padHint('[RS] cursor / [RT] press', 'm30'), '[L][R][D+] cursor / [C] press');
  assert.ok(!c.sample([]).fwd); assert.equal(c.layout, 'standard');
});
test('a pad that gives another pad\'s name is known as stickless by its d-pad, until a stick stirs', () => {
  // jeffrey's M30 over Bluetooth, as it was read: "Wireless Controller", the d-pad on the left stick's axes, Z 4, C 5, L 6, R 7.
  const c = new Controller();
  const buttons = Array.from({ length: 18 }, () => ({ pressed: false, value: 0 }));
  const pad = { id: 'Wireless Controller (STANDARD GAMEPAD)', index: 1, connected: true, mapping: 'standard', buttons, axes: [0, 0, 0, 0] };
  const press = (axes, ...on) => { pad.axes = axes; buttons.forEach((b, i) => (b.pressed = on.includes(i))); return c.sample([pad]); };
  press([0, 0, 0, 0]);
  let s = press([0, 0, 0, 0], 0); assert.equal(c.layout, 'standard'); assert.ok(s.jump);
  s = press([-0.004, -1, 0, 0]); assert.equal(c.layout, 'm30bt'); assert.ok(s.fwd > 0 && !s.right, 'its d-pad walks');
  assert.match(c.fresh.name, /8BitDo M30.*no sticks/);
  s = press([1, -0.004, 0, 0]); assert.ok(s.lookX > 0 && !s.right, 'and turns');
  s = press([0, 0, 0, 0], 6); assert.ok(s.right < 0, 'L steps aside');
  press([0, 0, 0, 0]); s = press([0, 0, 0, 0], 5); assert.ok(s.use, 'C uses');
  press([0, 0, 0, 0]); s = press([0, 0, 0, 0], 4); assert.ok(s.focus, 'Z locks');
  assert.deepEqual(c.held, ['Z']);
  s = press([0.4, 0, 0, 0]); assert.equal(c.layout, 'standard', 'a stick stirred: a stick pad after all'); assert.ok(s.right > 0);
  assert.equal(c.fresh.name, 'Wireless Controller');
  // One that says it is an Xbox pad (the M30 by wire) is taken for six-faced.
  const d = new Controller(), b2 = Array.from({ length: 17 }, () => ({ pressed: false, value: 0 }));
  const x = { id: 'GamePad-1 (STANDARD GAMEPAD Vendor: 045e Product: 028e)', index: 0, connected: true, mapping: 'standard', buttons: b2, axes: [0, 0, 0, 0] };
  d.sample([x]); b2[15].pressed = true; s = d.sample([x]);
  assert.equal(d.layout, 'm30'); assert.ok(s.lookX > 0 && !s.dright); assert.equal(d.fresh.name, 'GamePad-1: no sticks, the d-pad moves');
});
test('RB supplies a lock press and hold independently of X and stick look', () => {
  const controller = new Controller();
  const buttons = Array.from({ length: 17 }, () => ({ pressed: false, value: 0 }));
  const pad = { id: 'Xbox', index: 0, connected: true, buttons, axes: [0, 0, 0, 0] };
  const sample = () => controller.sample([pad]);
  sample();
  buttons[5].pressed = true;
  pad.axes[2] = 0.8;
  const press = sample();
  assert(press.focus && press.focusHeld && !press.prompt && press.lookX > 0);
  assert(!('roll' in press));
  const hold = sample();
  assert(!hold.focus && hold.focusHeld);
  buttons[5].pressed = false;
  buttons[2].pressed = true;
  const release = sample();
  assert(!release.focus && !release.focusHeld && release.prompt);
});

test('the rejected Big friend walks within its actual swept bounds',async()=>{
 const source=await readFile(new URL('./fixtures/big-friend.lisp',import.meta.url),'utf8');const g=parseSource(source);
 assert.equal(g.animated,true);assert.equal(g.boxes.length,12);
 for(let t=0;t<15;t+=.053){const v=sourceFrame(g,t).vertices;for(let i=0;i<v.length;i+=6){
  assert.ok(v[i+1]>=-.001,'foot stays above ground');
  assert.ok(g.boxes.some(b=>Math.abs(v[i]-b.x)<=b.w/2+1e-6&&Math.abs(v[i+1]-b.y)<=b.h/2+1e-6&&Math.abs(v[i+2]-b.z)<=b.d/2+1e-6));
 }}
});
test('a drifting stick is learned: its resting point becomes its middle and its deadzone shrinks to its shiver',()=>{
 const c=new Controller();const p={id:'drifty',index:0,connected:true,mapping:'standard',axes:[.12,-.05,0,0],buttons:Array.from({length:17},()=>({pressed:false,value:0}))};
 c.sample([p]);assert.deepEqual(c.deadzones,[.1,.08]);
 for(let i=0;i<200;i++){p.axes=[.12+(i%2?.004:-.004),-.05,0,0];c.sample([p]);}
 assert.ok(c.deadzones[0]<.06,'left deadzone shrank');assert.ok(c.deadzones[1]<.06);
 const rest=c.sample([p]);assert.ok(rest.right===0&&rest.fwd===0,'at rest it gives nothing');
 p.axes=[.22,-.05,0,0];const push=c.sample([p]);assert.ok(push.right>0,'a light push past the drift now moves');
 p.axes=[.9,0,0,0];for(let i=0;i<200;i++)c.sample([p]);
 assert.ok(c.sample([p]).right>.6,'a stick held hard over is never taken for rest');
});
test('the look stick as shooters have it: a small round deadzone rescaled, full speed short of the rim, and a curve on its reach that keeps its direction', ()=>{
 assert.deepEqual(stick(.02,.02,.04,OUTER),[0,0]);
 assert.ok(Math.abs(stick(OUTER,0,.04,OUTER)[0]-1)<1e-9,'full at the outer threshold, not only at the rim');
 assert.ok(stick(.05,0,.04,OUTER)[0]<.02,'no step as it leaves the deadzone');
 const half=lookCurve([.5,0]);assert.ok(Math.abs(half[0]-.5**LOOK_CURVE)<1e-9);
 const d=lookCurve([.3,.4]);assert.ok(Math.abs(d[1]/d[0]-4/3)<1e-9,'a diagonal keeps its direction');
 assert.deepEqual(lookCurve([0,0]),[0,0]);assert.ok(Math.abs(lookCurve([1,0])[0]-1)<1e-9);
 const c=new Controller();assert.ok(c.deadzones[0]<=.1&&c.deadzones[1]<=.08,'small from the start');
});

test('the walking stick has three reaches: a walk, a run and a sprint, each held across its reach', async () => {
  const { gait, GAIT } = await import('../controller.mjs');
  const pace = (s) => Math.hypot(...gait([s * 0.6, -s * 0.8]));
  assert.deepEqual(gait([0, 0]), [0, 0]);
  for (const s of [0.15, 0.3, 0.41]) assert.ok(Math.abs(pace(s) - GAIT.walk[1]) < 1e-9, 'a walk');
  for (const s of [0.55, 0.7, 0.83]) assert.ok(Math.abs(pace(s) - GAIT.run[1]) < 1e-9, 'a run');
  for (const s of [0.95, 1]) assert.ok(Math.abs(pace(s) - 1) < 1e-9, 'a sprint');
  assert.ok(pace(0.47) > GAIT.walk[1] && pace(0.47) < GAIT.run[1], 'between two it passes from one to the other');
  const [x, y] = gait([0.3, -0.4]); assert.ok(Math.abs(x / y - 0.3 / -0.4) < 1e-9, 'and the way it points is kept');
});

test('Ultimate 2 raw Bluetooth layout keeps bumpers, analog triggers and hat independent', () => {
  const pad = {
    id: '8BitDo Ultimate 2 Wireless (Vendor: 2dc8 Product: 6012)', index: 0,
    mapping: '', connected: true, axes: [0, 0, 0, 0, -1, -1, 0, 0],
    buttons: Array.from({ length: 24 }, () => ({ pressed: false, value: 0 })),
  };
  const browser = { getGamepads: () => [pad, null] };
  const c = new Controller();
  const sample = () => c.sample(readGamepads(browser));
  sample();
  pad.axes[7] = -1;
  assert.equal(sample().dup, true);
  assert.equal(c.layout, 'standard');
  pad.buttons[6] = { pressed: true, value: 1 };
  let state = sample();
  assert.equal(state.wrist, true);
  assert.equal(state.lt, 0);
  pad.buttons[6] = { pressed: false, value: 0 };
  pad.axes[5] = 0.5;
  state = sample();
  assert.equal(state.lt, 0.75);
  assert.equal(state.rt, 0);
  pad.axes[4] = 1;
  assert.equal(sample().rt, 1);
  pad.mapping = 'standard';
  assert.equal(readGamepads(browser)[0], pad);
});

test('FF1 releases to zero even after a partial stick push held past calibration', () => {
  const c = new Controller();
  const p = { id: '8BitDo Ultimate 2 Wireless (Vendor: 2dc8 Product: 6012)', index: 0, connected: true,
    mapping: 'standard', axes: [0, 0, 0, 0], buttons: Array.from({length: 17}, () => ({pressed: false, value: 0})) };
  for (let i = 0; i < 120; i++) c.sample([p]);
  for (const amount of [.2, -.2, 1, -1]) {
    p.axes[1] = amount;
    for (let i = 0; i < 240; i++) c.sample([p]);
    assert.ok(c.sample([p]).fwd * amount < 0);
    p.axes[1] = .02;
    assert.ok(c.sample([p]).fwd === 0);
    p.axes[1] = 0;
    assert.ok(c.sample([p]).fwd === 0);
  }
});

const wiredUltimate = () => ({
  id: '8BitDo 8BitDo Ultimate 2 Wireless Controller for PC (STANDARD GAMEPAD Vendor: 2dc8 Product: 310b)',
  index: 0, connected: true, mapping: 'standard', axes: [0,0,0,0],
  buttons: Array.from({length:17}, () => ({pressed:false,value:0})),
});

test('FF1 USB Ultimate 2 keeps both sticks responsive from the first poll through a long hold', () => {
  const p = wiredUltimate(), c = new Controller();
  const poll = () => c.sample(readGamepads({getGamepads:()=>[p]}));
  p.buttons[12].pressed = true;
  p.axes = [.006,0,0,-.006];
  const first = poll();
  assert.equal(c.layout, 'standard', 'a d-pad press first still leaves two real sticks');
  assert.deepEqual(c.deadzones, [.005,.005]);
  assert.ok(first.right > 0 && first.lookY < 0);
  p.buttons[12].pressed = false;
  p.axes = [.003,.004,-.004,.003];
  assert.deepEqual(poll().analog, {LS:[0,0],RS:[0,0],LT:0,RT:0});
  p.axes = [.04,-.03,-.03,.04];
  const held = poll().analog;
  assert.ok(held.LS[0] > 0 && held.RS[0] < 0);
  assert.ok(Math.abs(held.LS[1] / held.LS[0] + .75) < 1e-9);
  for (let i = 0; i < 240; i++) poll();
  assert.deepEqual(poll().analog, held);
  p.axes.fill(0);
  const released = poll();
  assert.deepEqual(released.analog, {LS:[0,0],RS:[0,0],LT:0,RT:0});
  assert.ok(!released.fwd && !released.right && !released.lookX && !released.lookY);
  c.sample([]);
  p.axes = [0,-1,1,0];
  assert.deepEqual(poll().analog, {LS:[0,-1],RS:[1,0],LT:0,RT:0});
});

test('an idle second pad cannot swallow a gentle USB input or inherit its small dead zone', () => {
  const c = new Controller(), p = wiredUltimate();
  const xbox = {...wiredUltimate(), id:'Xbox Wireless Controller', index:1, axes:[.07,0,0,.06]};
  p.axes = [0,-.02,.02,0];
  for (const pads of [[p,xbox], [xbox,p]]) {
    const {analog} = c.sample(pads);
    assert.ok(analog.LS[1] < 0 && analog.RS[0] > 0);
    assert.ok(!analog.LS[0] && !analog.RS[1]);
    assert.deepEqual(c.deadzones,[.005,.005]);
  }
  xbox.index = 0;
  assert.deepEqual(c.sample([xbox]).analog, {LS:[0,0],RS:[0,0],LT:0,RT:0});
  assert.deepEqual(c.deadzones,[.1,.08]);
});
