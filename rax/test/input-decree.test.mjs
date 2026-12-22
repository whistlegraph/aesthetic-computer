// 📜 The Rax Input Decree (INPUT.md) held to the code (2026-11-29): its table of the pad's buttons is read and set against controller.mjs, button by button, and every number it gives is looked for in the file it names. A binding changed in one and not the other fails here.
import test from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { renderDecree } from '../io-decree.mjs';
import { touchArt, pressedArt } from '../touch-art.mjs';
import { playButtons, touchButtons, TouchPad, appleTouchDevice, touchProfile } from '../touch.mjs';
import { Controller, BUTTON, HOLD_MS, TRIGGER_BREAK, TRIGGER_RESET, trigger, holdTap, GAIT } from '../controller.mjs';

const here = (name) => new URL(`../${name}`, import.meta.url);
const decree = readFileSync(here('INPUT.md'), 'utf8');
// The rows of the table under a heading, as arrays of cells.
function table(heading) {
  const from = decree.indexOf(heading);
  assert.ok(from >= 0, `the decree has "${heading}"`);
  const lines = decree.slice(from).split('\n').slice(1);
  const start = lines.findIndex((l) => l.startsWith('|'));
  const rows = [];
  for (const l of lines.slice(start)) { if (!l.startsWith('|')) break; rows.push(l.split('|').slice(1, -1).map((c) => c.trim())); }
  return rows.slice(2);
}
const blank = () => ({ id: 'Xbox test pad', index: 0, connected: true, mapping: 'standard', axes: [0, 0, 0, 0], buttons: Array.from({ length: 17 }, () => ({ pressed: false, value: 0 })) });
// A controller that has been sampled once with focus, so an edge can be an edge.
function fresh() { const c = new Controller(), p = blank(); c.sample([p]); return { c, p, set: (i, v = 1) => { p.buttons[i] = { pressed: v > 0.5, value: v }; }, sample: () => c.sample([p]) }; }

test('the decree\'s pad table is the controller\'s: every index, and what each button sets and when', () => {
  const rows = table('### 5.1 Button table');
  assert.equal(rows.length, 17, 'the standard mapping has seventeen buttons and the decree a row for each');
  assert.deepEqual(Object.fromEntries(rows.map(([name, index]) => [name, Number(index)])), BUTTON);
  for (const [name, index, field, edge] of rows) {
    const i = Number(index), { set, sample } = fresh();
    if (edge === 'press') { set(i); assert.ok(sample()[field], `${name} sets ${field} as it goes down`); assert.ok(!sample()[field], `${name}: ${field} is an edge, not a hold`); }
    else if (edge === 'hold') { set(i); sample(); assert.ok(sample()[field], `${name} holds ${field}`); set(i, 0); assert.ok(!sample()[field]); }
    else if (edge === 'release') { set(i); assert.ok(!sample()[field], `${name} does nothing going down`); set(i, 0); assert.ok(sample()[field], `${name} sets ${field} as it is let go`); }
    else if (edge === 'analog') { set(i, 0.4); assert.equal(sample()[field], 0.4, `${name} is its pressure`); }
    else if (edge === 'none') {
      const idle = sample(); set(i); const got = sample();
      for (const k of Object.keys(idle)) assert.equal(JSON.stringify(got[k]), JSON.stringify(idle[k]), `${name} alone sets nothing (${k})`);
    } else assert.fail(`${name}: the decree's edge "${edge}" is not one this test knows`);
  }
});

test('every number the decree gives is in the file it names', () => {
  let seen = 0;
  for (const heading of ['### 8.1 Sticks', '### 8.2 Look', '### 8.3 Pace', '### 8.4 Jump', '### 8.5 Lens and trigger', '### 8.6 Hold and tap', '### 8.7 Clock and network']) {
    for (const [what, , file, text] of table(heading)) {
      const snippet = /^`(.*)`$/.exec(text)?.[1];
      assert.ok(snippet, `${what}: the text is given in code marks`);
      assert.ok(readFileSync(here(file), 'utf8').includes(snippet), `${what}: "${snippet}" is in ${file}`);
      seen++;
    }
  }
  assert.ok(seen > 40, `${seen} numbers were looked for`);
  // (And the ones this file can hold in its hand.)
  assert.deepEqual(HOLD_MS, { wrist: 520, remove: 600, leave: 700, drone: 700, debug: 600, full: 600, signOut: 1500 });
  assert.deepEqual([TRIGGER_BREAK, TRIGGER_RESET], [0.62, 0.3]);
  assert.deepEqual([GAIT.walk[1], GAIT.run[1], GAIT.sprint[1]], [0.32, 0.65, 1]);
});

test('L3 and R3 held for 600 ms toggle debug once, and L3 neither zooms nor sprints the while', () => {
  // (Both sticks, 2026-11-30: START + View was the chord, and macOS's own controller shortcuts took it.)
  const { c, p, set } = fresh();
  set(BUTTON.L3); set(BUTTON.R3);
  const first = c.sample([p], true, 100);
  assert.equal(first.debug, false);
  assert.equal(first.zoomClick, false, 'the chord is not a zoom click');
  assert.equal(c.sample([p], true, 400).debugProgress, 0.5);
  assert.equal(c.sample([p], true, 699).debug, false);
  assert.equal(c.sample([p], true, 700).debug, true);
  assert.equal(c.sample([p], true, 1800).debug, false);
  set(BUTTON.L3, 0); assert.equal(c.sample([p], true, 1900).zoomRelease, false, 'letting go of the chord is not a zoom release');
  set(BUTTON.R3, 0); c.sample([p], true, 2000);
  set(BUTTON.START); set(BUTTON.VIEW); assert.equal(c.sample([p], true, 3000).debug, false, 'START and View are no chord now');
  assert.equal(c.sample([p], true, 3700).debug, false);
  set(BUTTON.VIEW, 0); assert.equal(c.sample([p]).swap, false, 'and still silent together');
  set(BUTTON.START, 0); assert.equal(c.sample([p]).start, false);
});

test('an L3 click holds the sprint where the client says it may, until the stick rests', () => {
  const { c, p, set, sample } = fresh();
  const click = () => { set(BUTTON.L3); sample(); set(BUTTON.L3, 0); return sample(); };
  p.axes = [0, -0.7, 0, 0];
  const jog = sample(); assert.ok(Math.abs(jog.fwd - 0.65) < 0.02 && !jog.sprinting, `part way out is the run pace (${jog.fwd})`);
  assert.equal(click().sprinting, false, 'not behind the body, where L3 is the camera');
  c.latchable = true;
  let s = click(); assert.ok(s.sprinting && Math.abs(s.fwd - 1) < 1e-9, `latched: the full pace from part of a stick (${s.fwd})`);
  p.axes = [0.3, -0.3, 0, 0]; s = sample(); assert.ok(s.sprinting && Math.abs(Math.hypot(s.fwd, s.right) - 1) < 1e-9, 'whichever way it points');
  p.axes = [0, 0, 0, 0]; assert.equal(sample().sprinting, false, 'at rest it is let go');
  p.axes = [0, -0.7, 0, 0]; s = sample(); assert.ok(!s.sprinting && s.fwd < 0.7, 'and does not come back by itself');
  click(); c.latchable = false; assert.equal(sample().sprinting, false, 'nor outlast its place');
  p.axes = [0, 0, 0, 0]; c.latchable = true; assert.equal(click().sprinting, false, 'a click at rest holds nothing');
  p.axes = [0, -1, 0, 0]; assert.ok(Math.abs(sample().fwd - 1) < 1e-9, 'the rim is the sprint without it');
});

test('View held makes the d-pad the density and is then not a full screen; bare, the d-pad is a d-pad', () => {
  const { set, sample } = fresh();
  set(BUTTON.DUP); let s = sample(); assert.ok(s.dup && s.density === 0 && s.floorDirection === 1, 'bare: up, and a floor in the car');
  set(BUTTON.DUP, 0); sample();
  set(BUTTON.VIEW); sample();
  set(BUTTON.DUP); s = sample(); assert.deepEqual([s.density, s.dup, s.floorDirection], [1, false, 0], 'with View: sharper, and no floor');
  assert.equal(sample().density, 0, 'a step a press');
  set(BUTTON.DUP, 0); set(BUTTON.DDOWN); assert.equal(sample().density, -1);
  set(BUTTON.DDOWN, 0); set(BUTTON.VIEW, 0); assert.equal(sample().swap, false, 'that View does not fill the screen');
  set(BUTTON.VIEW); sample(); set(BUTTON.VIEW, 0); assert.equal(sample().swap, true, 'a View of its own does');
});

test('START and View act when let go and are silent together; START says while it is held', () => {
  const { set, sample } = fresh();
  set(BUTTON.START); let s = sample(); assert.ok(s.startHeld && !s.start);
  set(BUTTON.START, 0); s = sample(); assert.ok(s.start && !s.startHeld);
  set(BUTTON.START); sample(); set(BUTTON.VIEW); s = sample(); assert.ok(!s.startHeld && s.density === 0, 'the chord consumes Start');
  set(BUTTON.START, 0); assert.equal(sample().start, false);
  set(BUTTON.VIEW, 0); assert.equal(sample().swap, false);
});

test('a button that is one thing tapped and another held: holdTap', () => {
  const st = {};
  assert.deepEqual(holdTap(st, false, 0, 600), { fired: false, tap: false, since: null });
  assert.deepEqual(holdTap(st, true, 1000, 600), { fired: false, tap: false, since: 1000 });
  assert.deepEqual(holdTap(st, true, 1300, 600), { fired: false, tap: false, since: 1000 });
  assert.deepEqual(holdTap(st, false, 1400, 600), { fired: false, tap: true, since: null }, 'let go early: a tap');
  holdTap(st, true, 2000, 600);
  assert.deepEqual(holdTap(st, true, 2600, 600), { fired: true, tap: false, since: null }, 'held the whole time: it fires, once');
  assert.equal(holdTap(st, true, 3000, 600).fired, false);
  assert.deepEqual(holdTap(st, false, 3100, 600), { fired: false, tap: false, since: null }, 'and letting go after is not a tap as well');
  assert.equal(holdTap(st, true, 4000, 600).since, 4000, 'and it starts over');
});

test('a gun\'s trigger has one break and one reset, for the shot and for the repeat', () => {
  const st = {}, pull = (v) => trigger(st, v);
  assert.deepEqual(pull(0.5), { fired: false, down: false }, 'the browser\'s "pressed" is not a shot');
  assert.deepEqual(pull(0.61), { fired: false, down: false });
  assert.deepEqual(pull(0.62), { fired: true, down: true }, 'it breaks at the break');
  assert.deepEqual(pull(1), { fired: false, down: true }, 'held, no second shot');
  assert.deepEqual(pull(0.5), { fired: false, down: true }, 'eased to a half it is still down: the repeat goes on');
  assert.deepEqual(pull(0.3), { fired: false, down: true });
  assert.deepEqual(pull(0.29), { fired: false, down: false }, 'under the reset it is up');
  assert.deepEqual(pull(0.5), { fired: false, down: false }, 'and a half does not start it again');
  assert.equal(pull(0.7).fired, true);
});

test('the legends say what the decree says: no button named that it does not bind, and the old bare presses are gone', async () => {
  const view = readFileSync(here('view.mjs'), 'utf8'), bop = readFileSync(here('bop.mjs'), 'utf8');
  const legend = view.slice(view.indexOf('export const LEGEND'), view.indexOf('// Each action has its own colour'));
  for (const gone of ['hold [X] drop', 'hold: drop', "[RB] lock or go in / [B] remove", "['x', 'KeyX'], ' prompt'", "['x', 'KeyX'], ' paint", "[X] push", "'[START] prompt / [D>] $ menu / [DV] density'"]) assert.ok(!legend.includes(gone), `the legend no longer says ${gone}`);
  for (const said of ['[RT] use / [X] drop', "['x', 'KeyX'], ' drop'", 'hold [B] remove', '[A] or [R3] jump', '[LS] + [L3] dash', "['g', 'KeyG'], ' build'", "['shift', ['ShiftLeft', 'ShiftRight']], ' duck'", "['e', 'KeyE']", "['enter', 'Enter'], ' chat'", "['esc', 'Escape'], ' ' + exitTarget"]) assert.ok(legend.includes(said), `the legend says ${said}`);
  assert.ok(legend.includes('[B] toggle duck / hold to sit'));
  assert.doesNotMatch(legend, /\bcrouch\b/i);
  assert.ok(!legend.includes('[DV] density'), 'density is only offered while View is held');
  assert.match(view, /if \(densityHeld[^\n]*\) \{[^}]*rows\.push\([^\n]*\[DV\] density/);
  assert.ok(!bop.includes("'[LS] move / [LT] jump'") && bop.includes('[A] or up: jump'), 'bop says A jumps, not LT');
  assert.ok(legend.includes('[A] or [R3] ollie'));
});

test('duck travels through the wire and the shared movement simulation, including on a ledge', async () => {
  const { command } = await import('../net.mjs');
  const { move, spawn, CFG, eyeHeightOf } = await import('../world.mjs');
  const fixed = [{ platform: true, xMin: -18, xMax: 18, yMin: 1.9, yMax: 2, zMin: -18, zMax: 18 }];
  let body = { ...spawn(0), x: 0, z: 0, y: 2 + CFG.eyeHeight, onGround: true };
  const step = buttons => move(body, command({ seq: 1, buttons, fwd: 0, right: 0, yaw: 0, pitch: 0 }), [], 0, fixed);
  for (let n = 0; n < 35; n++) { body = step(2); assert.ok(body.onGround); assert.ok(Math.abs(body.y - eyeHeightOf(body) - 2) < 0.001); }
  assert.ok(Math.abs(body.y - (2 + CFG.crouchEyeHeight)) < 0.001);
  for (let n = 0; n < 35; n++) body = step(0);
  assert.equal(body.y, 2 + CFG.eyeHeight);
  assert.ok(step(3).vy > 0);
});

test('the IO decree separates body camera, spectator and free flight controls', () => {
  const client = readFileSync(here('client.mjs'), 'utf8');
  const legend = readFileSync(here('view.mjs'), 'utf8');
  const canvas = readFileSync(here('index.html'), 'utf8');
  const rows = table('### Player controls');
  assert.deepEqual(rows.find(r=>r[0]==='Pull camera back').slice(1),
    ['Y + left stick down','Wheel down past 1×','Pinch together','Pinch together']);
  assert.match(client, /else if \(padCameraRelease\) chooseThird\(!third\)/);
  assert.doesNotMatch(client, /KeyV[^\n]*chooseThird|idlePlayerCamera/);
  assert.match(client, /guestInBowl\(\).*KeyV.*nextGuestShot/);
  assert.match(legend, /wheel: camera/);
  assert.doesNotMatch(legend, /KeyV.*camera/);
  assert.match(canvas, /scroll down with a wrist drone/);
  const manual = readFileSync(here('manual.mjs'), 'utf8');
  assert.match(manual, /Scroll down to pull back, up to return/);
  assert.match(client, /rax-local-idle[^{]+\{\s*if \(room === STAGE\) return;/);
});

test('gold eye gives the active device a change-view hint and its own controls', async () => {
  const { guestViewHint } = await import('../hud.mjs');
  assert.deepEqual(table('### Gold eye spectator controls'), [
    ['Change view', 'Click the world or press V', 'Tap Y', 'Tap the gold eye or the world'],
    ['Return to Prompt', 'Press Escape or click the upper-left corner', 'Hold START', 'Tap the upper-left corner'],
  ]);
  assert.equal(guestViewHint('touch'), null);
  assert.equal(guestViewHint('mouse'), 'Click or {V} to change view');
  assert.equal(guestViewHint('pad'), '[Y] change view');
  assert.equal(guestViewHint('touch',true), 'Tap QR to paint');
  assert.equal(guestViewHint('mouse',true), 'Click QR to paint  {V} view');
  assert.equal(guestViewHint('pad',true), 'Scan QR to paint  [Y] view');
  assert.match(readFileSync(here('manual.mjs'), 'utf8'), /Change view as a gold eye/);
});

test('the account mirror pairs Just watching with one usable handoff', async () => {
  const { mirrorViewHint } = await import('../hud.mjs');
  const { hintSpans } = await import('../highlight.mjs');
  const { smallGlyphs } = await import('../paint.mjs');
  const keys = mirrorViewHint('mouse'), touch = mirrorViewHint('touch');
  const pad = mirrorViewHint('pad'), ready = mirrorViewHint('pad', true);
  assert.equal(keys.action, '{Q} Play here');
  assert.equal(pad.action, 'Hold [Y] to play here');
  assert.equal(ready.action, 'Release [Y] to play here');
  assert.equal(touch.action, '');
  assert.equal(playButtons({mirror:true})[0].label, 'Play here');
  assert.deepEqual(table('### Player controls').find(r => r[0].includes('Just watching')).slice(1),
    ['Hold Y until the hint says Release, then let go', 'Q', 'Tap Play here', 'Tap Play here']);
  assert.match(readFileSync(here('manual.mjs'), 'utf8'), /Take control while “Just watching”/);
  for (const hint of [keys, touch, pad, ready]) {
    assert.equal(hint.status, 'Just watching');
    assert.ok(decree.includes('🪞 ' + hint.status));
    for (const run of hintSpans(hint.status + hint.action))
      for (const ch of run.text || run.cap || run.badge) assert.ok(smallGlyphs[ch], 'missing HUD glyph ' + ch);
  }
});

test('RAX BALL shows the serve keys before use and names the active controller button', async () => {
  const { serveHint } = await import('../hud.mjs');
  const { padHint } = await import('../controller.mjs');
  assert.equal(serveHint('keys'), 'Click or {F} serve RAX BALL');
  assert.equal(serveHint('pad'), '[RT] serve RAX BALL');
  assert.equal(padHint(serveHint('pad'), 'm30'), '[C] serve RAX BALL');
  assert.equal(serveHint('touch'), null);
  assert.deepEqual(table('### Player controls').find(r => r[0].includes('RAX BALL')).slice(1,3), ['RT', 'F, O or /']);
  assert.match(table('### 5.3').find(r => r[0] === 'RAX BALL')[1], /RT/);
  assert.match(table('## 6. Keys').find(r => r[0] === 'F, O or /')[2], /RAX BALL/);
  assert.match(readFileSync(here('index.html'),'utf8'), /F, O or slash to serve RAX BALL/);
});

test('the Flying Heads stone names the use control on keys, touch and each pad', async () => {
  const { headsHint, heldControlHints } = await import('../hud.mjs');
  const { padHint } = await import('../controller.mjs');
  assert.equal(headsHint('keys'), 'Click or {F} to start Flying Heads');
  assert.equal(headsHint('touch'), 'Tap to start Flying Heads');
  assert.equal(headsHint('pad'), '[RT] to start Flying Heads');
  assert.equal(padHint(headsHint('pad'), 'm30'), '[C] to start Flying Heads');
  assert.deepEqual(heldControlHints({}, 0, 'pad', ['RT'], {flyingHeads:true}).map(h=>h.action), ['spin']);
  assert.ok(table('### Player controls').some(r => r[0].includes('Flying Heads') && r[1] === 'RT'));
});

test('mission door prompts name the next action on each device and retire stale Use captions', async () => {
  const { doorHint, heldControlHints } = await import('../hud.mjs');
  const { padHint } = await import('../controller.mjs');
  for (const [action, destination] of [['open', 'open the Jungle door'], ['enter', "enter Fungushead's room"]]) {
    const door = { action };
    assert.equal(doorHint('keys', door), 'Click or {F} to ' + destination);
    assert.equal(doorHint('touch', door), 'Tap to ' + destination);
    assert.equal(doorHint('pad', door), '[RT] to ' + destination);
    assert.equal(padHint(doorHint('pad', door), 'm30'), '[C] to ' + destination);
    assert.deepEqual(heldControlHints({}, 0, 'keys', ['KeyF', 'KeyO', 'Slash'], {door}).map(h=>h.action), [action]);
  }
  assert.equal(doorHint('keys', {action:'walk', seconds:7}), 'Walk into the Jungle (7s)');
  assert.equal(doorHint('touch', {action:'walk', seconds:3, swimming:true}), 'Swim into the Jungle (3s)');
  assert.match(doorHint('touch', {action:'drop'}), /Tap Drop/);
  assert.equal(doorHint('keys', {stone:'jungle', action:'handle'}), 'Get a handle to enter the Jungle');
  assert.equal(doorHint('touch', {stone:'drawing', action:'handle'}), "Get a handle to enter Fungushead's room");
  const memory = {};
  const use = (action, item = false) => heldControlHints(memory, 0, 'pad', ['RT'], {door:{action}, item, stage:true}).map(h=>h.action);
  assert.deepEqual(use('open'), ['open']);
  assert.deepEqual(use('walk'), ['grab']);
  assert.deepEqual(use('drop', true), ['use']);
  assert.deepEqual(use('enter'), ['enter']);
  assert.deepEqual(use('handle'), ['get a handle']);
  for (const name of ['Jungle', 'Fungushead']) {
    const row = table('### Player controls').find(r => r[0].includes(name));
    assert.deepEqual(row?.slice(1), ['RT', 'Click, F, O or /', 'Tap the stone', 'Tap the stone']);
  }
});

test('Raxette names the second draw, waiting return and strike on each input path', async () => {
  const {saberHint,heldControlHints}=await import('../hud.mjs');
  const {padHint}=await import('../controller.mjs');
  assert.equal(saberHint('keys','take'),'Click or {F} to take a saber');
  assert.equal(padHint(saberHint('pad','join'),'m30'),'[C] to duel');
  assert.equal(saberHint('touch','wait'),'Drop to return saber');
  const actions=(saber,key,air=false)=>heldControlHints({},0,'pad',[key],{saber,air,item:true}).map(h=>h.action);
  assert.deepEqual(actions('wait','X'),['return saber']);
  assert.deepEqual(actions('fight','X'),[]);
  assert.deepEqual(actions('fight','RT'),['strike']);
  assert.deepEqual(actions('fight','RT',true),['air cut']);
  assert.deepEqual(actions('fight','B'),['duck']);
  assert.match(table('### 5.3').find(r=>r[0]==='Raxette')[1],/parry/);
  assert.match(readFileSync(here('index.html'),'utf8'),/Raxette/);
});

test('a solo Rox can fire or go back, and a duel keeps only fire', async () => {
  const {saberHint,heldControlHints}=await import('../hud.mjs');
  const actions=(rocketFight,key)=>heldControlHints({},0,'pad',[key],{rocketFight,item:true,gun:true}).map(h=>h.action);
  assert.equal(saberHint('keys','solo',true),'{X} return launcher');
  assert.equal(saberHint('touch','solo',true),'Drop to return launcher');
  assert.deepEqual(actions('solo','X'),['return launcher']);
  assert.deepEqual(actions('solo','RT'),['fire']);
  assert.deepEqual(actions('fight','X'),[]);
  assert.deepEqual(actions('fight','RT'),['fire']);
  assert.match(table('### 5.3').find(r=>r[0]==='Rocket Fight')[1],/RT to fire/);
  assert.match(readFileSync(here('index.html'),'utf8'),/Play solo .*tap Fire/);
});

test('platform layouts cover each play button on both sizes of glass', () => {
  const rows = table('### Player controls and platform layouts');
  for (const row of rows) assert.equal(row.length, 5);
  for (const [action, xbox, key, cap] of [
    ['Strike with a saber', 'RT', 'F', 'strike'],
    ['Fire a rocket', 'RT', 'F', 'fire'], ['Return the Rox in solo play', 'X', 'X', 'drop'],
    ['Reach or use', 'RT', 'F', 'use'], ['Fire', 'RT', 'F', 'fire'], ['Mount or leave a monowheel', 'Y', 'B', 'ride'],
    ['Focus a display', 'RB', 'F', 'focus'], ['Leave a display', 'B', 'Escape', 'back'],
    ['Zoom in a display', 'L3', 'Z', '2x'], ['Ollie', 'A', 'S', 'ollie'],
    ['Jump off', 'L3', 'Space', 'jump off'], ['Drop held item', 'X', 'X', 'drop'],
    ['Say something', '', 'T', 'talk'],
  ]) {
    const [,pad,keys,phone,tablet] = rows.find(([name]) => name === action);
    assert.ok(pad.includes(xbox) && keys.includes(key));
    for (const label of [phone, tablet]) assert.ok(label.toLowerCase().includes(cap));
  }
  const names = state => playButtons(state).map(b => b.name);
  assert.deepEqual(names({body:false}), []);
  assert.deepEqual(names({guest:true}), ['hop']);
  assert.deepEqual(names({mirror:true}), ['play here']);
  assert.deepEqual(names({body:true}), ['jump','duck','use','talk']);
  assert.deepEqual(names({body:true,campfire:'pilot'}), ['brake','duck','use','talk']);
  assert.deepEqual(names({body:true,campfire:'passenger'}), ['duck','use','talk']);
  assert.deepEqual(names({body:true,campfire:'ferry',held:true}), ['use','drop','talk']);
  assert.deepEqual(names({body:true,ride:true}), ['jump','duck','ride','talk']);
  assert.deepEqual(names({body:true,held:true}), ['jump','duck','use','drop','talk']);
  assert.deepEqual(names({body:true,held:true,shot:true}), ['jump','duck','fire','drop','talk']);
  assert.deepEqual(names({body:true,held:true,fencing:'wait'}), ['jump','duck','drop','talk']);
  assert.deepEqual(names({body:true,held:true,fencing:'fight'}), ['jump','duck','strike','talk']);
  assert.deepEqual(names({body:true,held:true,shot:true,launcher:'solo'}), ['jump','duck','fire','drop','talk']);
  assert.deepEqual(names({body:true,held:true,shot:true,launcher:'fight'}), ['jump','duck','fire','talk']);
  assert.deepEqual(names({body:true,skate:true,face:true,held:true}), ['jump off','duck','ollie','focus','talk']);
  assert.deepEqual(names({body:true,docked:true,skate:true}), ['back','2x']);
  assert.deepEqual(names({docked:true,extended:true}), ['back','1x']);
});

test('each play action has its own pixel drawing inside the button', () => {
  const states = [{body:true,campfire:'pilot'},{body:true,ride:true},{body:true,held:true,shot:true},{guest:true}, {mirror:true}, {body:true,held:true}, {body:true,fencing:'fight'}, {body:true,skate:true,face:true}, {docked:true}, {docked:true,extended:true}];
  const names = new Set(states.flatMap(playButtons).map(b => b.name));
  assert.deepEqual(new Set(touchArt.keys()), names);
  assert.equal(new Set([...touchArt.values()].map(runs => JSON.stringify(runs))).size, names.size);
  assert.deepEqual(new Set(pressedArt.keys()), names);
  for (const name of names) assert.notDeepEqual(pressedArt.get(name),touchArt.get(name),name);
  for (const [name,runs] of [...touchArt,...pressedArt]) {
    assert.ok(runs.length, name);
    for (const {x,y,w,color} of runs) {
      assert.ok(x >= 0 && y >= 0 && w > 0 && x+w <= 20 && y < 14, name);
      assert.ok(Number.isInteger(color), name);
    }
  }
});

test('touch caps fit above the home indicator and keep each finger through a resize', () => {
  const pad = new TouchPad();
  const context = playButtons({body:true,skate:true,face:true});
  for (const [w,h] of [[320,568],[844,390],[768,1024],[1024,768]]) {
    const caps = touchButtons('play',w,h,{context,inset:34});
    caps.forEach((b,i) => {
      assert.equal(b.w,Math.min(w,h)>=600 ? 80 : 68);
      assert.equal(b.h,b.w);
      assert.ok(b.x >= 0 && b.y >= 0 && b.x+b.w <= w && b.y+b.h <= h-34);
      if (i%2) assert.ok(b.x+b.w+8 < caps[i-1].x);
      if (i>=2) assert.ok(b.y+b.h+8 < caps[i-2].y);
      const e = {pointerId:i,clientX:b.x+b.w/2,clientY:b.y+b.h/2,pointerType:'touch'};
      assert.equal(pad.down(e,w,h,0,false,caps), b);
    });
    assert.equal(pad.look?.button,true);
    touchButtons('play',h,w,{context});
    caps.forEach((b,i) => assert.equal(pad.cancel({pointerId:i}), b));
    assert.equal(pad.pressed.size,0);
    assert.equal(pad.lastButton,null);
    const duck=caps.find(b=>b.name==='duck');
    const e={pointerId:8,clientX:duck.x+5,clientY:duck.y+5,pointerType:'touch'};
    assert.equal(pad.down(e,w,h,1,false,caps),duck);
    assert.equal(pad.up(e,10),duck);
    assert.equal(pad.pressed.size,0);
    assert.deepEqual(pad.state().lastButton,{name:'duck',at:10});
  }
});

test('the decree distinguishes toggle and held duck for all four layouts', () => {
  const rows = table('### Player controls and platform layouts');
  const html = renderDecree(decree);
  for (const label of ['B · toggle duck','B · hold duck','B · leave']) assert.ok(html.includes(label));
  assert.equal(html.match(/>hold<\/text>/g).length,4); // two touch layouts, on foot and riding
  assert.deepEqual(rows.find(([name]) => name === 'Duck on foot').slice(1),
    ['Tap B to toggle','Hold C, Shift or Left Ctrl','Hold Duck','Hold Duck']);
  assert.deepEqual(rows.find(([name]) => name === 'Duck on a skateboard').slice(1),
    ['Hold B','Hold Shift','Hold Duck','Hold Duck']);
});

test('A and R3 share one press and hold, while the stick chord owns both clicks', () => {
  const {set,sample} = fresh();
  const check = (pressed,held) => {
    const s = sample();
    assert.deepEqual([s.jump,s.select,s.hold],[pressed,pressed,held]);
  };
  set(BUTTON.R3); check(true,true); check(false,true);
  set(BUTTON.A); check(false,true);
  set(BUTTON.R3,0); check(false,true);
  set(BUTTON.A,0); check(false,false);
  set(BUTTON.L3); set(BUTTON.R3); check(false,false);
  set(BUTTON.L3,0); check(false,false);
  set(BUTTON.R3,0); check(false,false);
  set(BUTTON.R3); check(true,true);
});

test('a connected FF1 voice session reserves long R3 holds and lets taps choose', () => {
  const {c,p,set} = fresh();
  c.r3VoiceMs = 1200;
  const at = now => c.sample([p],true,now);
  set(BUTTON.R3); assert.equal(at(20).jump,false);
  set(BUTTON.R3,0); assert.ok(at(100).select);
  assert.equal(at(110).hold,false);
  set(BUTTON.R3); assert.equal(at(200).jump,false);
  set(BUTTON.R3,0); assert.equal(at(1450).select,false);
  set(BUTTON.R3); set(BUTTON.L3); at(1500);
  set(BUTTON.L3,0); at(1520);
  set(BUTTON.R3,0); assert.equal(at(1540).jump,false);
});

test('menu focus takes a single step per tilt, preserves columns and never selects', async () => {
  const {menuStep, menuStick} = await import('../menu-controls.mjs');
  const step = menuStick();
  assert.equal(step({fwd:1}),null,'discard a held swim stroke on entry');
  assert.equal(step({right:0}),null);
  assert.equal(step({right:.8}),'Right');
  assert.equal(step({right:.96}),null);
  assert.equal(step({right:.44}),null);
  assert.equal(step({right:.12}),null);
  assert.equal(step({fwd:-.9}),'Down');
  for(const [name, key] of [['Left','dleft'],['Right','dright'],['Up','dup'],['Down','ddown']]) {
    assert.equal(step({[key]:true}),name);
  }
  const rows=[['shirt'],['XS','S','M'],['L','XL','2XL'],['3XL','4XL','5XL'],['Checkout'],['Back']];
  assert.equal(menuStep(rows,'M','Right'),'M');
  assert.equal(menuStep(rows,'M','Down'),'2XL');
  assert.equal(menuStep(rows,'2XL','Left'),'XL');
  assert.equal(menuStep(rows,'5XL','Down'),'Checkout');
  assert.equal(menuStep(rows,'Checkout','Up',2),'5XL');
  assert.equal(menuStep(rows,'Back','Down'),'Back');
  assert.equal(menuStep(rows,'shirt','Up'),'shirt');
  assert.match(decree,/Move menu focus \| D-pad or left stick/);
  assert.match(decree,/Select a menu item \| A or R3 \| Enter, Space or click/);
  assert.match(decree,/Go back one level \| B \| Escape or Backspace/);
});

test('only a tap on Hop changes the spectator view', () => {
  const pad = new TouchPad();
  const caps = touchButtons('play',390,844,{context:playButtons({guest:true})});
  const finger = x => ({pointerId:1, pointerType:'touch', clientX:x, clientY:800});
  const press = () => pad.down(finger(350),390,844,0,false,caps);
  assert.equal(press().name,'hop');
  pad.move(finger(305),390,844);
  assert.equal(pad.up(finger(350),100),undefined);
  press();
  pad.cancel(finger(350));
  assert.equal(pad.up(finger(350),100),undefined);
  press();
  assert.equal(pad.up(finger(350),100).act,'hop');
  assert.deepEqual(pad.sample(390,844,120).events,[]);
});

test('a drawing tablet or touchscreen alone cannot enable phone controls on a computer',()=>{
  const profile=(userAgent,platform,coarse=true,fine=false)=>
    touchProfile(false,{userAgent,platform,maxTouchPoints:10},coarse,fine);
  const desktop={device:null,handheld:false,touchDefault:false};
  for (const [ua,platform] of [['Windows NT 10.0','Win32'],['X11; Linux x86_64','Linux x86_64'],
    ['AestheticMac','MacIntel'],['Macintosh; Chrome/145.0','MacIntel']]) {
    assert.deepEqual(profile(ua,platform),desktop);
    assert.deepEqual(profile(ua,platform,true,true),desktop);
  }
  assert.deepEqual(profile('Macintosh; Safari/605.1','MacIntel',false,true),desktop);
  assert.equal(profile('Macintosh; Safari/605.1','MacIntel').device,'ipad');
  assert.equal(profile('iPad','MacIntel',true,true).device,'ipad');
  assert.equal(profile('Android 15','Linux armv8l').touchDefault,true);
  assert.equal(profile('Android 15','Linux armv8l',false,true).handheld,true);
  assert.equal(touchProfile(false,{userAgentData:{mobile:true}},true,false).touchDefault,true);
});

test('Apple touch margins use the physical device, respect safe edges and fit four caps', () => {
  assert.equal(appleTouchDevice(true,{userAgent:'Aesthetic'}),'iphone');
  assert.equal(appleTouchDevice(false,{userAgent:'Aesthetic'}),'ipad');
  assert.equal(appleTouchDevice(false,{userAgent:'iPad'}),'ipad');
  assert.equal(appleTouchDevice(false,{platform:'MacIntel',maxTouchPoints:5}),'ipad');
  assert.equal(appleTouchDevice(false,{platform:'MacIntel',maxTouchPoints:0}),null);
  const context = playButtons({body:true,skate:true,face:true});
  const offsets = (device,w,h,inset=0,rightInset=0) => {
    const caps = touchButtons('play',w-rightInset,h,{context,device,inset,rightInset});
    const [a,b] = caps;
    assert.ok(caps.at(-1).x >= 10);
    return [w-a.x-a.w,h-a.y-a.h,a.w,a.x-b.x-b.w];
  };
  assert.deepEqual(offsets('iphone',390,844),[22,28,68,12]);
  assert.deepEqual(offsets('iphone',320,568),[22,28,68,9]);
  assert.deepEqual(offsets('iphone',844,390,21,47),[59,33,68,12]);
  assert.deepEqual(offsets('ipad',1024,768,20),[28,32,80,16]);
  assert.deepEqual(offsets('ipad',390,844),[28,24,68,16]);
  assert.deepEqual(offsets(null,390,844),[10,10,68,9]);
  assert.deepEqual(offsets(null,1024,768),[20,20,80,12]);
});
