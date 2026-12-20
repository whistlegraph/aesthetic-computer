import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';

const fixture = `import {createView} from './view.mjs';import {STAGE,STAGE_HALF} from './world.mjs';
import {model} from './paint.mjs';import {wavePlatforms,platformPaintPoint} from './stage-furniture.mjs';import {BowlPaint} from './bowl-paint.mjs';
const view=await createView(document.querySelector('#game')),ink=new BowlPaint(true);
window.probe=async(id,wave,color,pigment)=>{
  const boards=wavePlatforms(wave,48),b=boards.find(b=>b.wavePlatform===id);
  const x=(b.xMin+b.xMax)/2,z=(b.zMin+b.zMax)/2, y=b.yMax;
  const under=pigment==='under';
  const cam={x,y:under?2:y+2,z:z-2*Math.tan(Math.PI/10),yaw:0,pitch:-72};
  view.stage([{model:model(({box})=>box(0,0,0,1.6,1.3,1.3,color,color,color)),x,y:y+4,z:z+4*Math.tan(Math.PI/10)}]);
  if(pigment==='stamp'){const p=platformPaintPoint(b,x,z);ink.line({x:p.x-.5,z:p.z},{x:p.x+.5,z:p.z},.14,0xff00ff,255);}
  const until=performance.now()+550;
  do {view.render({players:[],seat:-1,camera:cam,half:STAGE_HALF,roomKey:STAGE,roof:true,stageScheme:'flying-heads',wave,waveElapsed:48,bare:true,shadows:false,sunAt:.34,platformPaint:pigment?ink:null});await new Promise(requestAnimationFrame);}while(performance.now()<until);
  return {backend:document.querySelector('#game').raxStats.backend};
};`;
const server = createRaxServer({ guests: true, listHandles: async () => [] });
let browser;
try {
  await server.ready;
  server.server.listen(0, '127.0.0.1');
  await once(server.server, 'listening');
  browser = await chromium.launch({ channel: 'chrome', headless: true, args: ['--enable-unsafe-webgpu'] });
  for (const backend of ['webgpu', 'webgl2', 'canvas2d']) {
    const page = await browser.newPage({ viewport: { width: 600, height: 360 } });
    // The moving platforms are part of the full stage. The default bowl has no decks.
    await page.addInitScript(() => { globalThis.process = {env: {RAX_FULL_STAGE: '1'}}; });
    const errors = [];
    page.on('pageerror', (e) => {
      errors.push(e.message);
      console.error(e.message);
    });
    page.on('console', (m) => {
      if (/shader|validat|texture binding|failed|error/i.test(m.text()))
        console.error(m.text().slice(0, 500));
    });
    if (backend === 'canvas2d')
      await page.addInitScript(() => {
        const get = HTMLCanvasElement.prototype.getContext;
        HTMLCanvasElement.prototype.getContext = function (n, ...a) {
          return n === 'webgl2' ? null : get.call(this, n, ...a);
        };
      });
    await page.route('**/stone-test*', (route) =>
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
        server.server.address().port +
        '/stone-test?' +
        (backend === 'webgpu' ? '' : 'gl=1'),
    );
    await page.waitForFunction(() => window.probe, null, { timeout: 12000 });
    const snapshot = async (id, wave, color, pigment, tag) => {
      assert.equal(
        (await page.evaluate((args) => probe(...args), [id, wave, color, pigment])).backend,
        backend,
      );
      const path = process.env.RAX_STONE_CAPTURE
        ? process.env.RAX_STONE_CAPTURE + '-' + backend + '-' + tag + '.png'
        : undefined;
      return PNG.sync.read(await page.screenshot({ path }));
    };
    for (const [id, wave] of [
      ['deck', 1],
      ['step-0', 1],
      ['step-0', 3],
    ]) {
      const tag = id + '-' + wave;
      const red = await snapshot(id, wave, 0xff2211, false, tag + '-red'),
        blue = await snapshot(id, wave, 0x1122ff, false, tag + '-blue');
      const painted = await snapshot(id, wave, 0x1122ff, wave === 3 ? 'hold' : 'stamp', tag + '-paint');
      const distance = 20;
      let redBlue = 0,
        n = 0,
        inkPixels = 0;
      for (let y = red.height / 2 - distance; y < red.height / 2 + distance; y++)
        for (let x = red.width / 2 - distance; x < red.width / 2 + distance; x++) {
          const i = 4 * (y * red.width + x);
          redBlue += red.data[i] - red.data[i + 2] - blue.data[i] + blue.data[i + 2];
          n++;
          if (painted.data[i] > 170 && painted.data[i + 1] < 100 && painted.data[i + 2] > 170) inkPixels++;
        }
      console.log(backend, tag, { reflection: redBlue / n, inkPixels });
      assert(redBlue / n > 4, 'offscreen actor reflects in ' + tag + ' ' + backend);
      assert(inkPixels > 150, 'pigment follows ' + tag + ' ' + backend);
    }
    const under = await snapshot('deck', 3, 0x1122ff, 'under', 'below');
    let ghost = 0;
    for (let i = 0; i < under.data.length; i += 4)
      if (under.data[i] > 170 && under.data[i + 1] < 90 && under.data[i + 2] > 170) ghost++;
    assert.equal(ghost, 0, 'raised pigment does not project onto marble');
    assert.deepEqual(errors, []);
    await page.close();
  }
} finally {
  await browser?.close();
  await server.close();
}
