import assert from 'node:assert/strict';
import { once } from 'node:events';
import { launchChrome, finishRenderPage } from './render-fixture.mjs';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';

const probe = `import {createView} from './view.mjs';import {model} from './paint.mjs';
import {bowlHeight,bowlGrade} from './skate-bowl.mjs';import {STAGE,STAGE_HALF} from './world.mjs';
const canvas=document.querySelector('canvas'),view=await createView(canvas);
window.sample=async(radius,angle,side,color,displace)=>{
  const rx=Math.cos(angle),rz=Math.sin(angle),x=rx*radius,z=rz*radius,y=bowlHeight(x,z,14);
  const dx=rx*3-rz*side,dy=-3,dz=rz*3+rx*side,l=Math.hypot(dx,dy,dz);
  const grade=bowlGrade(radius),n=1/Math.hypot(grade,1),nx=-grade*rx*n,nz=-grade*rz*n;
  const dot=dx*nx+dy*n+dz*nz,travel=5/l;
  const cam={x:x-dx,y:y-dy,z:z-dz,yaw:Math.atan2(dx,dz)*180/Math.PI,pitch:Math.asin(dy/l)*180/Math.PI};
  view.stage([{model:model(({box})=>box(0,0,0,1,1,1,color,color,color)),
    x:x+(dx-2*dot*nx)*travel-rz*displace,y:y+(dy-2*dot*n)*travel,z:z+(dz-2*dot*nz)*travel+rx*displace}]);
  for(let i=0;i<3;i++){
    // Finish the time-sliced trace on this camera before comparing its centre ray.
    performance.now=()=>1000;
    try {
      view.render({players:[],seat:-1,camera:cam,half:STAGE_HALF,roomKey:STAGE,roof:true,
        stageScheme:'practice',bare:true,shadows:false,sunAt:.34,windSeconds:Date.UTC(2026,11,13)/1000+95});
    } finally { delete performance.now; }
    await new Promise(requestAnimationFrame);
  }
  return document.querySelector('#game').raxStats.backend;
};`;
const app = createRaxServer({ guests: true });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await launchChrome();
  for (const engine of ['webgpu', 'webgl2', 'canvas2d']) {
    const page = await browser.newPage({ viewport: { width: 600, height: 360 } });
    // Exercise the marble bank explicitly. The default floor is flagstone.
    await page.addInitScript(() => {
      globalThis.process = {env: {RAX_FULL_STAGE: '1'}};
      globalThis.raxMirror = true;
    });
    page.on('pageerror', (e) => console.error(e.message));
    if (engine === 'canvas2d')
      await page.addInitScript(() => {
        const get = HTMLCanvasElement.prototype.getContext;
        HTMLCanvasElement.prototype.getContext = function (n, ...args) {
          return n === 'webgl2' ? null : get.call(this, n, ...args);
        };
      });
    await page.route('**/bank-test*', (r) =>
      r.fulfill({
        contentType: 'text/html',
        body:
          '<style>*{margin:0}canvas{width:100vw;height:100vh}</style><canvas id="game"></canvas><script type="module">' +
          probe +
          '</script>',
      }),
    );
    await page.goto(
      'http://127.0.0.1:' +
        app.server.address().port +
        '/bank-test?lens=0&grain=0' +
        (engine === 'webgpu' ? '' : '&gl=1&console=ff1'),
    );
    await page.waitForFunction(() => window.sample);
    for (const [r, a, side] of [
      [12.5, 0.3, 0],
      [13.05, 2.4, 1.3],
      [13.8, 4.1, 0.4],
      [10.31, 0.8, 0.2],
      [5, 1.8, 0.7],
    ]) {
      const tint = [];
      for (const [color, offset] of [
        [0xff2020, 0],
        [0x2020ff, 0],
        [0xff2020, 2.8],
        [0x2020ff, 2.8],
      ]) {
        assert.equal(await page.evaluate((args) => sample(...args), [r, a, side, color, offset]), engine);
        const path =
          process.env.RAX_BANK_CAPTURE &&
          '/tmp/rax-bank-' + engine + '-' + r + '-' + color + '-' + offset + '.png';
        const { width, height, data } = PNG.sync.read(await page.screenshot({ path }));
        let v = 0;
        for (let y = height / 2 - 3; y < height / 2 + 3; y++)
          for (let x = width / 2 - 3; x < width / 2 + 3; x++) {
            const i = (y * width + x) * 4;
            v += data[i] - data[i + 2];
          }
        tint.push(v / 36);
      }
      console.log(engine, r, tint);
      assert(tint[0] - tint[1] > 35, 'model lands on reflected centre ray');
      assert(Math.abs(tint[2] - tint[3]) < 12, 'moving object off reflected ray clears the centre');
    }
    await finishRenderPage(page);
  }
} finally {
  await browser?.close();
  await app.close();
}
