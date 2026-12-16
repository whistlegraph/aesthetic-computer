import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';

const app = createRaxServer({ guests: true, listHandles: async () => [] });
let browser;
const fixture = `import {createView} from './view.mjs';
import {STAGE,STAGE_HALF} from './world.mjs';
import {BowlPaint, LocalBowlPaint, PAINT_TILE} from './bowl-paint.mjs';
// Exercise the WebGPU paint pipeline on headless software adapters too.
if (!location.search) {
  const {LensScene3D}=await import('./lens-host.mjs');
  LensScene3D.create=async(canvas,options)=>{
    const device=await (await navigator.gpu.requestAdapter()).requestDevice();
    const host=new LensScene3D(canvas,device,options);
    await host.ready;
    return host;
  };
}
const view=await createView(document.querySelector('#game'));let paint=new BowlPaint();
window.draw=async(mode)=>{
  if(mode===5) {
    const local = new LocalBowlPaint();
    for(let id=0;id<1114;id++) local.install(id,{rev:1,bytes:new Uint8Array(PAINT_TILE*PAINT_TILE*4)});
    for(const [id,tile] of paint.tiles) local.install(id,tile);
    paint=local;
  }
  if(mode===6) paint.applyWash({revision:paint.revision+1,ids:[...paint.tiles.keys()]},performance.now()+5000);
  if(mode===7) {
    paint.fade.start=performance.now()-2500;
    const rev=paint.revision+1;
    for(const [id,tile] of paint.tiles) if(tile.bytes.some(Boolean))
      paint.install(id,{rev,bytes:new Uint8Array(tile.bytes.length)});
  }
  if(mode===1 || mode===8) {
    paint.line({x:-.7,z:11.8},{x:.7,z:11.8},.26,0xff00ff,255);
    paint.line({x:0,z:11.1},{x:0,z:12.4},.26,0xff00ff,255);
  }
  if(mode===2) paint=new BowlPaint();
  if(mode===3) paint.spray({x:-15.2,z:-.7},{x:-15.2,z:.7},0xff00ff,71,1.7);
  // Hold the tide between waves so foam never covers the test mark.
  const camera=(mode===3||mode===4) ? {x:-15.2,y:6.1,z:-.65,yaw:0,pitch:-72} : {x:0,y:4.6,z:8.1,yaw:0,pitch:-41};
  for(let i=0;i<6;i++){
    view.render({players:[],seat:-1,me:null,half:STAGE_HALF,roomKey:STAGE,roof:true,stageScheme:'practice',camera,windSeconds:Date.UTC(2026,11,13)/1000+72,worldTime:10,bare:true,shadows:false,bowlPaint:paint});
    await new Promise(requestAnimationFrame);
  }
  return document.querySelector('#game').raxStats.backend;
};`;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({ channel: 'chrome', headless: true, args: ['--enable-unsafe-webgpu',...(process.platform==='darwin' ? [] : ['--use-angle=gl']),'--ignore-gpu-blocklist'] });
  for (const backend of ['webgpu', 'webgl2', 'canvas2d']) {
    const page = await browser.newPage({ viewport: { width: 640, height: 360 } }),
      errors = [];
    page.on('pageerror', (e) => {
      errors.push(e.message);
      console.error(e.message);
    });
    page.on('console', (m) => {
      if (/shader|validat|texture binding|world.*error/i.test(m.text())) console.error(m.text());
    });
    if (backend === 'canvas2d')
      await page.addInitScript(() => {
        const get = HTMLCanvasElement.prototype.getContext;
        HTMLCanvasElement.prototype.getContext = function (name, ...args) {
          return name === 'webgl2' ? null : get.call(this, name, ...args);
        };
      });
    await page.route('**/bowl-fixture*', (route) =>
      route.fulfill({
        contentType: 'text/html',
        body:
          '<style>*{margin:0}canvas{width:100vw;height:100vh;display:block}</style><canvas id="game"></canvas><script type="module">' +
          fixture +
          '</script>',
      }),
    );
    await page.goto(
      'http://127.0.0.1:' +
        app.server.address().port +
        '/bowl-fixture?' +
        (backend === 'webgpu' ? '' : 'gl=1'),
    );
    await page.waitForFunction(() => window.draw);
    const count = async (mode) => {
      assert.equal(await page.evaluate((m) => draw(m), mode), backend);
      const file =
        process.env.RAX_BOWL_PAINT_CAPTURE && (mode === 1 || mode === 3)
          ? process.env.RAX_BOWL_PAINT_CAPTURE + (mode === 3 ? '-deck-' : '-') + backend + '.png'
          : undefined;
      const { data } = PNG.sync.read(await page.screenshot({ path: file }));
      let n = 0;
      for (let i = 0; i < data.length; i += 4)
        if (data[i] > 170 && data[i + 1] < 90 && data[i + 2] > 170) n++;
      return n;
    };
    const clean = await count(0), painted = await count(1);
    if (backend !== 'canvas2d') {
      assert(await count(5) > clean+50, backend+' restores the dense bowl');
      assert(await count(6) > clean+50, backend+' keeps the pre-wave image');
      assert(await count(7) <= clean+5, backend+' switches to the washed image');
      assert(await count(8) > clean+50, backend+' paints into the switched image');
    }
    const reset = await count(2),
      deck = await count(4),
      sprayed = await count(3);
    console.log(backend, { clean, painted, reset, deck, sprayed });
    assert(sprayed > deck + 30, backend + ' shows spray on the walkway');
    assert(painted > clean + 50, backend + ' shows the bank mark');
    assert(reset <= clean + 5, backend + ' clears the old source');
    assert.deepEqual(errors, []);
    await page.close();
  }
} finally {
  await browser?.close();
  await app.close();
}
