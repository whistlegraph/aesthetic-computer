// Run directly with Chrome. The game and worker talk to a loopback Rax.
// With RAX_ASK_TEST_BASE the worker makes and tests a real private commit.
// The release target is always a test double.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';
import { POOL_PANEL } from '../bowl-walk.mjs';
import { askWorker } from '../bin/ask-worker.mjs';
import { aeselProposer, candidateAdapter, directProposal } from '../bin/ask-candidate.mjs';

const stateDir = await mkdtemp(join(tmpdir(),'rax-auto-'));
const keeper = 'keeper', token = 'test-login';
const app = createRaxServer({stateDir,guests:true,keeper,listHandles:async () => [keeper],
  verifyIdentity:async t => t === token && {handle:keeper,sub:'test:keeper'}});
let browser, worker, running;
const away = Promise.withResolvers();
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const host = '127.0.0.1:'+app.server.address().port;
  const queue = 'http://'+host+'/aesel/queue';
  const headers = {authorization:'Bearer '+token,'content-type':'application/json'};
  const color = process.env.RAX_ASK_TEST_COLOR === '1';
  const base = process.env.RAX_ASK_TEST_BASE;
  const model = process.env.RAX_ASK_TEST_CODEX;
  const direct = color ? 'Set stone color 2 to #58b6c5' : 'Set radio radius to 6 m';
  const task = !model ? direct : color ? 'Please recolor the second stone swatch to #58b6c5' :
    'I want to hear the radio from six meters away. Could you adjust its range?';
  if (model) {
    assert.match(base || '',/^[a-f0-9]{40}$/, 'a Codex test needs a private base commit');
    assert.equal(directProposal(task),undefined);
  }
  const response = await fetch(queue,{headers,method:'POST',body:JSON.stringify({task})});
  assert.equal(response.status,201);
  const {ask} = await response.json();
  const usePad = process.env.RAX_ASK_TEST_PAD === '1';
  const propose = model ? aeselProposer({backend:'codex',model}) : undefined;
  const build = base ? await candidateAdapter({baseOf:async () => base,propose}) : {
    prepare:async () => ({base:'a'.repeat(40),rev:'b'.repeat(40),files:[color?'flagstones.mjs':'radio-field.mjs'],
      change:color?{key:'stone2',from:'#848d91',to:'#58b6c5'}:{key:'radius',from:5.5,to:6}}),
    test:async () => 4,
  };
  const releases = [], boards = [], errors = [];
  worker = askWorker({machine:base ? undefined : 'testbox',token:async () => token,model,
    connect:() => new WebSocket('ws://'+host+'/agent'),
    log:console.log,adapter:{
      prepare:build.prepare,
      async test(id,candidate) {
        if (base && !await away.promise) throw Error('Game closed');
        try { return await build.test(id,candidate); }
        catch (error) { console.error((error.stderr || error.message).slice(-600)); throw error; }
      },
      deploy:async (id,c) => releases.push({id,rev:c.rev}),
      verify:async () => releases[0]?.rev,
    }});
  running = worker.start();
  browser = await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL || undefined,
    args:['--enable-unsafe-swiftshader','--autoplay-policy=no-user-gesture-required']});
  const page = await browser.newPage({viewport:{width:1080,height:720},hasTouch:true});
  page.on('pageerror',e => errors.push(e.message));
  page.on('websocket',ws => ws.on('framereceived',({payload}) => {
    if (typeof payload !== 'string' || !payload.includes('aesel-board')) return;
    const frame = JSON.parse(payload);
    if (frame.type === 'aesel-board') boards.push(frame.board?.asks[0]);
  }));
  await page.addInitScript(({token,usePad}) => {
    if (window !== top || location.protocol !== 'http:') return;
    window.acTOKEN = token;
    sessionStorage.setItem('ac-density','2');
    if (!usePad) return;
    window.pad = {id:'Xbox Wireless Controller',mapping:'standard',connected:true,index:0,
      axes:[0,0,0,0],buttons:Array.from({length:17},()=>({pressed:false,value:0}))};
    Object.defineProperty(navigator,'getGamepads',{value:()=>[pad]});
  },{token,usePad});
  const press = async i => {
    for (const pressed of [true,false]) await page.evaluate(async ({i,pressed}) => {
      pad.buttons[i] = {pressed,value:Number(pressed)};
      await new Promise(done => requestAnimationFrame(() => requestAnimationFrame(done)));
    },{i,pressed});
  };
  async function dock() {
    await page.goto('http://'+host+'/?debug&film&gl=1&room='+STAGE);
    await page.waitForFunction(() => window.raxDebug?.().panels.includes('pool-panel'));
    const {x,y,z} = POOL_PANEL;
    await page.evaluate(({x,y,z}) => {
      window.aim = setInterval(() => raxLook({x:x-2,y:y+.195,z:z-.27,yaw:90,pitch:0}),16);
    },{x,y,z});
    await page.waitForFunction(() => raxDebug().focus === 'panel:pool-panel');
    await page.evaluate(() => clearInterval(aim));
    if (usePad) await press(2);
    else await page.keyboard.press('f');
    await page.waitForFunction(() => raxDebug().dock?.id === 'panel:pool-panel' && raxDebug().dock.t === 1);
  }
  const bounds = () => page.evaluate(() => {
    const canvas = document.querySelector('#game');
    const {screenFrame:f,grid} = canvas.raxStats, rect = canvas.getBoundingClientRect();
    return {x:rect.left+f.x*rect.width/grid.width,y:rect.top+f.y*rect.height/grid.height,
      width:f.w*rect.width/grid.width,height:f.h*rect.height/grid.height};
  });
  const capture = async name => {
    if (!process.env.ART_CAPTURE) return;
    await page.screenshot({path:process.env.ART_CAPTURE+'.'+name+'.png',clip:await bounds()});
  };
  const wait = async (phase,limit) => {
    const end = Date.now()+limit;
    while (Date.now()<end && boards.at(-1)?.status !== phase && boards.at(-1)?.status !== 'failed')
      await page.waitForTimeout(100);
    assert.equal(boards.at(-1)?.status,phase,JSON.stringify([boards.at(-1),errors]));
    await page.waitForTimeout(500);
    return boards.at(-1);
  };
  await dock();
  if (base) {
    await wait('testing',model ? 130000 : 10000);
    await capture('testing');
    // No keeper tab or input is needed to test, release or settle the ask.
    await page.goto('about:blank');
    away.resolve(true);
    const until = Date.now()+660000;
    for (;;) {
      const {ask:current} = await (await fetch(queue+'/'+ask.id,{headers})).json();
      if (current.status === 'done') break;
      assert.ok(current.status === 'claimed' && Date.now()<until,current.note || 'testing timed out');
      await page.waitForTimeout(500);
    }
    await dock();
  }
  const row = await wait('live',10000);
  assert.equal(row.id,ask.id.slice(0,6));
  if (color) assert.deepEqual(row.change.colors,['#848d91','#58b6c5']);
  else assert.equal(row.change.values,'5.5 to 6 m');
  await capture('live');
  const result = await (await fetch(queue+'/'+ask.id,{headers})).json();
  assert.equal(result.ask.status,'done');
  assert.deepEqual(releases,[{id:ask.id,rev:result.ask.run.rev}]);
  assert.deepEqual(errors,[]);
  console.log('Automatic release to the test target passed',row.checks,'checks',row.revision);
} finally {
  away.resolve(false);
  worker?.close();
  await running;
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}
