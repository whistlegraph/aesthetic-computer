import test from 'node:test';
import assert from 'node:assert/strict';
import { heldControlHints } from '../hud.mjs';

test('held inputs stack, releases linger 850 ms, and an unrelated sustained control stays lit', () => {
  const state = {};
  const sample = (now, keys) => heldControlHints(state, now, 'pad', keys, {drone: true});
  assert.deepEqual(sample(100, ['LS', 'RT', 'RB']).map(row => row.action), ['fly', 'boost', 'watch']);
  assert.equal(sample(110, ['LS', 'RT'])[0].held, false);
  assert.equal(sample(950, ['LS', 'RT']).length, 3);
  assert.deepEqual(sample(960, ['LS', 'RT']).map(row => row.action), ['fly', 'boost']);
  assert(sample(30000, ['LS', 'RT']).every(row => row.held));
  sample(30001, []);
  assert.deepEqual(sample(30851, []), []);
});

test('each gesture keeps the context it began in; screens, drones, rack and riding use their own verbs', () => {
  const sample = (key, context) => heldControlHints({}, 0, 'pad', [key], context).map(r => r.action);
  assert.deepEqual(sample('X', {drone: true}), []);
  assert.deepEqual(sample('RB', {screen:true}), ['enter screen']);
  assert.deepEqual(sample('RB', {docked:true}), ['leave screen']);
  assert.deepEqual(sample('L3', {docked:true}), ['zoom']);
  assert.deepEqual(sample('L3', {board:'skateboard',bike:true}), ['jump off']);
  assert.deepEqual(sample('L3', {board:'monowheel',bike:true}), ['jump']);
  assert.deepEqual(sample('X', {drone: true, screen: true}), ['enter screen']);
  assert.deepEqual(sample('X', {drone: true, docked: true}), ['leave screen']);
  assert.deepEqual(sample('B', {drone: true, peer: true, locked: true}), ['warp to drone']);
  assert.deepEqual(sample('RT', {stage: true}), ['grab']);
  assert.deepEqual(sample('RT', {stage: true, gun: true}), ['fire']);
  assert.deepEqual(sample('RT', {stage: true, item: true, throwable: true}), ['throw']);
  assert.deepEqual(sample('B', {crown: true}), ['duck']);
  for (const action of ['ride monowheel','leave skateboard','ride skimboard','leave boat']) {
    assert.deepEqual(sample('Y', {vehicle:action}),[action]);
  }
  assert.deepEqual(sample('Y', {}),['camera']);
  const riding = {}, rider = {signedIn:true,vehicle:'leave monowheel'};
  assert.equal(heldControlHints(riding,0,'pad',['Y'],rider)[0].action,'leave monowheel');
  assert.equal(heldControlHints(riding,700,'pad',['Y'],rider)[0].action,'leave monowheel');
  const lock = {};
  assert.equal(heldControlHints(lock, 1, 'pad', ['RB'], {drone: true})[0].action, 'watch');
  assert.equal(heldControlHints(lock, 181, 'pad', ['RB'], {drone: true})[0].action, 'target nearest');
  const state = {};
  const key = (time, keys, context) => heldControlHints(state, time, 'pad', keys, context);
  key(10, ['X'], {drone: true, screen: true});
  assert.equal(key(20, ['X'], {drone: true, docked: true})[0].action, 'enter screen');
  assert.deepEqual(key(30, [], null), []);
  assert.deepEqual(key(40, [], {drone: false}), []);
});

test('the duck hint has one name on the keyboard and controller', () => {
  for (const [mode, key] of [['keys', 'ShiftLeft'], ['keys', 'ShiftRight'], ['keys', 'KeyC'], ['keys', 'ControlLeft'], ['pad', 'B']]) {
    assert.equal(heldControlHints({}, 0, mode, [key], {})[0].action, 'duck', key);
  }
});

test('keyboard chords combine duplicate movement verbs, and mode changes clear released hints', () => {
  const state = {};
  const rows = heldControlHints(state, 0, 'keys', ['KeyW', 'KeyD', 'ShiftLeft', 'ShiftRight'], {});
  assert.deepEqual(rows.map(r => [r.action, r.keys.map(k => k.key)]), [['move', ['w', 'd']], ['duck', ['shift']]]);
  assert.deepEqual(heldControlHints(state, 100, 'pad', [], {drone: true}), []);
  assert.deepEqual(heldControlHints(state, 200, 'keys', ['KeyB', 'KeyE'], {drone: true}).map(r => r.action), ['warp home', 'boost']);
});

test('wrist shortcuts leave the HUD when the device comes off', () => {
  const state = {};
  const actions = wrist => heldControlHints(state, 10, 'pad', ['Y','LB','D>'], {wrist}).map(row=>row.action);
  assert.deepEqual(actions(true),['camera','wrist','wrist history']);
  assert.deepEqual(actions(false),[]);
  const kite = {wrist:false, povkite:true};
  assert.deepEqual(heldControlHints(state,10,'pad',['Y','LB','D>'],kite).map(r=>r.action),['POVkite']);
  assert.deepEqual(heldControlHints({},10,'pad',['Y'],{...kite,vehicle:'ride'}).map(r=>r.action),['ride']);
  assert.deepEqual(heldControlHints({},10,'pad',['Y'],{...kite,docked:true}),[]);
  assert.deepEqual(heldControlHints({},10,'keys',['KeyV'],{wrist:true}),[]);
  assert.deepEqual(heldControlHints({},10,'keys',['KeyV','KeyR'],{wrist:false}),[]);
  assert.deepEqual(heldControlHints({},10,'keys',['Space','KeyS'],{board:'skateboard'}).map(row=>row.action),
    ['jump off','brake / reverse']);
});

test('held controls change with the vehicle even if B stays down across the mount', () => {
  const state = {};
  const actions = (keys, context) => heldControlHints(state, 10, 'pad', keys, context).map(row => row.action);
  assert.deepEqual(actions(['B'], {}), ['duck']);
  assert.deepEqual(actions(['LS','A','B','X'], {bike:true, board:'skateboard'}), ['push / carve','ollie','duck','drop']);
  assert.deepEqual(actions(['LS','A','B'], {bike:true, board:'monowheel'}), ['drive / steer','jump','pump']);
  assert.deepEqual(heldControlHints({}, 0, 'pad', ['A','B','X'], {board:'skateboard', panel:true, carryingGear:true}).map(row => row.action), ['push','duck','drop']);
  assert.deepEqual(actions(['LS','A'], {boat:true}), ['row','swim']);
});

test('X is silent with empty hands and still drops gear or a board',()=>{
  for(const [input,key] of [['keys','KeyX'],['pad','X']]) {
    const actions=context=>heldControlHints({},0,input,[key],context).map(row=>row.action);
    for(const context of [{},{fists:true},{stage:true,fists:true}]) assert.deepEqual(actions(context),[]);
    for(const context of [{item:true},{carryingGear:true},{board:'skateboard'}])
      assert.deepEqual(actions(context),['drop']);
  }
});

test('a can names its own action alongside movement',()=>{
  const context={spray:true,item:true,stage:true};
  const actions=(mode,keys)=>heldControlHints({},0,mode,keys,context).map(row=>row.action);
  assert.deepEqual(actions('keys',['KeyW','KeyF','KeyE']),['move','spray']);
  assert.deepEqual(actions('pad',['LS','RT']),['move','spray']);
});

test('Escape leaves a focused screen before the prompt', () => {
  const action = docked => heldControlHints({}, 0, 'keys', ['Escape'], {docked})[0].action;
  assert.equal(action(true), 'leave screen');
  assert.equal(action(false), 'prompt');
});

test('held labels respect equipment, movement and panel state',()=>{
  const actions=(controls,context,input='pad')=>heldControlHints({},0,input,controls,context).map(row=>row.action);
  assert.deepEqual(actions(['L3','LB','Y'],{wrist:false}),['dash']);
  for (const context of [{}, {board:'skateboard'}, {docked:true}, {drone:true,locked:true}])
    assert.deepEqual(actions(['R3'],context),actions(['A'],context));
  assert.deepEqual(actions(['Y'],{drone:true}),[]);
  assert.deepEqual(actions(['LS','B'],{swimming:true}),['swim','dive']);
  assert.deepEqual(actions(['KeyW','KeyC'],{swimming:true},'keys'),['swim','dive']);
  assert.deepEqual(actions(['RT'],{soccer:true}),['serve']);
  assert.deepEqual(actions(['Enter'],{gun:true},'keys'),[]);
  assert.deepEqual(actions(['Slash'],{soccer:true},'keys'),['serve']);
  assert.deepEqual(actions(['LB'],{bike:true,wrist:true}),[]);
  assert.deepEqual(actions(['A','B','LS'],{disabled:true}),[]);
});
