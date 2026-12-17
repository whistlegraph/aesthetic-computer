// node rax/test/update-handoff-browser.mjs
// Install files in an isolated copy. The browser uses real release markers,
// health responses, room sockets, guest credentials and a persistent restart.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { copyFile, mkdir, mkdtemp, readFile, readdir, rename, rm, symlink, writeFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { chromium } from 'playwright';
import WebSocket from 'ws';
import { Obby } from '../obby.mjs';
import { PROTOCOL, STAGE } from '../world.mjs';

const source = fileURLToPath(new URL('../', import.meta.url));
const base = await mkdtemp(join(tmpdir(),'rax-update-'));
const root = join(base,'rax');
const capture = process.env.RAX_UPDATE_CAPTURE;
let app, browser, port = 0;
try {
  await mkdir(root);
  for (const name of ['system','lith','aesel','xbox','node_modules'])
    await symlink(join(source,'..',name),join(base,name),'dir');
  for (const name of await readdir(source)) {
    if (name.startsWith('.')) continue;
    const stage = ['server.mjs','browser-modules.mjs','manual.mjs','release-notice.mjs'].includes(name) ? copyFile : symlink;
    await stage(join(source,name),join(root,name));
  }
  const {createRaxServer} = await import(pathToFileURL(join(root,'server.mjs')));
  const serve = async () => {
    app = createRaxServer({guests:true,oneRoom:true,stateDir:join(base,'state'),listHandles:async()=>[]});
    await app.ready;
    app.server.listen(port,'127.0.0.1');
    await once(app.server,'listening');
    port = app.server.address().port;
  };
  await serve();
  const address = 'http://127.0.0.1:' + port;
  const room = () => app.rooms.get(STAGE);
  async function secondPlayer(token) {
    const socket = new WebSocket('ws://127.0.0.1:'+port+'/play?room='+STAGE+'&protocol='+PROTOCOL);
    await once(socket,'open');
    const identity = new Promise((resolve,reject)=>{
      const timer = setTimeout(()=>reject(Error('Guest identity did not arrive')),5000);
      socket.on('message',function receive(raw) {
        const data = JSON.parse(raw);
        if (data.type !== 'identity') return;
        socket.off('message',receive);
        clearTimeout(timer);
        resolve(data.token);
      });
    });
    socket.send(JSON.stringify({type:'identity',token}));
    return identity;
  }
  const install = async (file, edit, marker) => {
    const path = join(root,file);
    await writeFile(path,edit(await readFile(path,'utf8')));
    await writeFile(join(root,'.next'),marker.repeat(40)+'\n2026-01-01\nTest\nBrowser fixture');
    await rename(join(root,'.next'),join(root,'.served'));
  };
  browser = await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL});
  const page = await browser.newPage({viewport:capture ? {width:740,height:420} : {width:480,height:320}});
  const shot = async name => {
    if (!capture) return;
    await page.waitForTimeout(250);
    await page.screenshot({path:join(capture,name+'.png')});
  };
  page.setDefaultTimeout(25000);
  const errors = [], pushes = [], windows = [];
  let loads = 0;
  page.on('pageerror',e=>errors.push(e.message));
  page.on('request',r=>{ if (r.isNavigationRequest() && r.frame()===page.mainFrame()) loads++; });
  page.on('websocket',ws=>ws.on('framereceived',({payload})=>{
    if (typeof payload==='string' && payload.startsWith('{"type":"lifecycle"'))
      pushes.push(JSON.parse(payload).lifecycle.build);
    if (typeof payload==='string' && payload.startsWith('{"type":"release-window"'))
      windows.push(JSON.parse(payload).active);
  }));
  await page.addInitScript(()=>{
    Object.defineProperty(navigator,'gpu',{value:undefined});
    window.raxCamLog = [];
    const get = HTMLCanvasElement.prototype.getContext;
    HTMLCanvasElement.prototype.getContext = function(name,...args) {
      return name === 'webgl2' ? null : get.call(this,name,...args);
    };
  });
  await page.goto(address+'/?console=ff1&debug',{waitUntil:'domcontentloaded'});
  const seated = () => page.waitForFunction(()=>window.rax?.state().connected && rax.state().you.seated);
  await seated();
  await page.waitForFunction(()=>!!localStorage.getItem('rax-owner'));
  const original = [...room().sessions.values()].find(m=>m.seat>=0);
  assert.ok(original.owner);
  const token = await secondPlayer();
  assert.ok(token);
  const m = room().match;
  m.obby = new Obby(m.tick);
  m.obby.until = m.tick + 7200;
  m.seats[original.seat].kills = 4;
  const started = m.obby.startedAt;
  const build = () => page.evaluate(()=>document.querySelector('meta[name="rax-build"]').content);
  const initial = await build();
  const unavailable = route => route.abort();
  await page.route('**/health', unavailable);
  const at = performance.now();
  await install('release-notice.mjs',s=>s.replace('Game resumed','Game resumed (live)'),'a');
  await page.waitForFunction(id=>document.querySelector('meta[name="rax-build"]').content!==id,initial,{timeout:2500});
  const elapsed = Math.round(performance.now()-at);
  await page.unroute('**/health', unavailable);
  const installed = await build();
  assert.ok(pushes.includes(installed),'a release was pushed on the original socket');
  assert.ok(room().sessions.has(original.ws));
  assert.equal(loads,1);
  console.log('Live visual installed on the original connection in '+elapsed+' ms with health requests blocked');
  const manual = async () => (await (await fetch(address+'/manual.json')).json()).sections[0].name;
  const title = await manual();
  await install('manual.mjs',s=>s+'\nmanual.sections[0].name = "Updated manual";\n','b');
  assert.notEqual(title,'Updated manual');
  assert.equal(await manual(),'Updated manual');
  assert.equal((await (await fetch(address+'/health')).json()).pageBuild,installed);
  await writeFile(join(root,'new-display.mjs'),'export const fresh = true;');
  assert.equal((await fetch(address+'/new-display.mjs')).status,404);
  await install('browser-modules.mjs',s=>s+'\nbrowserModules.push("new-display");\n','c');
  await page.waitForFunction(()=>rax.state().notice?.includes('Refresh waits'));
  await shot('deferred');
  assert.equal((await fetch(address+'/new-display.mjs')).status,200);
  assert.equal((await fetch(address+'/server.mjs')).status,404);
  assert.match(await (await fetch(address)).text(),/new-display\.mjs\?v=[0-9a-f]{20}/);
  assert.equal(await build(),installed);
  assert.ok(room().sessions.has(original.ws));
  const stopping = app.announceShutdown(capture?5000:1500);
  await page.waitForFunction(()=>rax.state().notice?.includes('Game pauses'));
  await shot('pause');
  const lastSeen = await page.evaluate(()=>raxDebug().tick);
  await stopping;
  const tick = m.tick;
  const closed = performance.now();
  await app.close();
  app = null;
  // A process swap leaves a short gap. The first health probe usually
  // fails, before the replacement starts listening on the same port.
  await page.waitForTimeout(125);
  await serve();
  await page.waitForFunction(()=>rax.state().notice==='Rejoining game');
  console.log('Browser reached the replacement room in '+Math.round(performance.now()-closed)+' ms');
  const held = await page.evaluate(()=>raxDebug().tick);
  assert.ok(held >= lastSeen && held <= tick,'retain the last game frame while the room gathers');
  await page.waitForTimeout(3150);
  assert.equal(await page.evaluate(()=>raxDebug().tick),held);
  assert.equal(await page.evaluate(()=>rax.state().notice),'Rejoining game');
  await shot('gathering');
  const [before,waiting] = await page.evaluate(()=>[
    raxCamLog.findLast(frame=>Number.isFinite(frame[1]))?.slice(4,7),
    raxCamLog.at(-1)?.slice(4,7),
  ]);
  assert.ok(Math.hypot(...waiting.map((x,i)=>x-before[i]))<.5,
    'the same view stays on screen while waiting for another player '+JSON.stringify([before,waiting]));
  await secondPlayer(token);
  await page.waitForFunction(()=>rax.state().notice==='Game resumed (live)');
  await seated();
  await shot('resumed');
  const next = room().match;
  assert.equal(next.obby.startedAt,started);
  assert.ok(next.tick>=tick);
  assert.equal(next.seats[original.seat].kills,4);
  assert.equal(loads,1);
  assert.equal(await build(),installed);
  assert.deepEqual(errors,[]);
  console.log('The same page rejoined the same Obby run after a planned restart with a refresh pending');
  const updated = (await (await fetch(address+'/health')).json()).pageBuild;
  assert.equal((await (await fetch(address+'/release-window')).json()).active,true);
  next.obby = null;
  await page.waitForFunction(()=>rax.state().notice==='Page refresh soon');
  await shot('refresh');
  next.obby = new Obby(next.tick);
  await page.waitForFunction(()=>rax.state().notice?.includes('Refresh waits'));
  await page.waitForTimeout(2100);
  assert.deepEqual(windows.slice(-2),[false,true]);
  assert.equal(loads,1,'an invitation to play cancelled the shared refresh');
  next.obby = null;
  await page.waitForFunction(()=>rax.state().notice==='Page refresh soon');
  await page.waitForFunction(id=>document.querySelector('meta[name="rax-build"]').content===id,updated);
  await seated();
  assert.equal(loads,2);
  assert.deepEqual(errors,[]);
  console.log('A new game cancelled the countdown and the next break applied the pending page once');
} finally {
  await browser?.close();
  await app?.close();
  await rm(base,{recursive:true,force:true});
}
