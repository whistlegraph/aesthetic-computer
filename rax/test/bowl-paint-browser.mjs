import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';

const app = createRaxServer({ guests: true, listHandles: async () => [] });
let browser;
const fixture = `import {createView} from './view.mjs';
import {STAGE,STAGE_HALF} from './world.mjs';
import {BowlPaint} from './bowl-paint.mjs';
const view=await createView(document.querySelector('#game'));let paint=new BowlPaint();
window.draw=async(mode)=>{
  if(mode===1) {
    paint.line({x:-.7,z:11.8},{x:.7,z:11.8},.26,0xff00ff,255);
    paint.line({x:0,z:11.1},{x:0,z:12.4},.26,0xff00ff,255);
  }
  if(mode===2) paint=new BowlPaint();
  for(let i=0;i<28;i++){
    view.render({players:[],seat:-1,me:null,half:STAGE_HALF,roomKey:STAGE,roof:true,stageScheme:'practice',camera:{x:0,y:4.6,z:8.1,yaw:0,pitch:-41},worldTime:10,bare:true,shadows:false,bowlPaint:paint});
    await new Promise(requestAnimationFrame);
  }
  return document.querySelector('#game').raxStats.backend;
};`;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({ channel: 'chrome', headless: true, args: ['--enable-unsafe-webgpu'] });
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
        process.env.RAX_BOWL_PAINT_CAPTURE && mode === 1
          ? process.env.RAX_BOWL_PAINT_CAPTURE + '-' + backend + '.png'
          : undefined;
      const { data } = PNG.sync.read(await page.screenshot({ path: file }));
      let n = 0;
      for (let i = 0; i < data.length; i += 4)
        if (data[i] > 170 && data[i + 1] < 90 && data[i + 2] > 170) n++;
      return n;
    };
    const clean = await count(0),
      painted = await count(1),
      reset = await count(2);
    console.log(backend, { clean, painted, reset });
    assert(painted > clean + 50, backend + ' shows the bank mark');
    assert(reset <= clean + 5, backend + ' clears the old source');
    assert.deepEqual(errors, []);
    await page.close();
  }
} finally {
  await browser?.close();
  await app.close();
}
