import assert from 'node:assert/strict';
import { generateKeyPairSync, sign } from 'node:crypto';
import { writeFile } from 'node:fs/promises';
import { once } from 'node:events';
import { chromium } from 'playwright-core';
import { PNG } from 'pngjs';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { originQuery } from '../spectator-state.mjs';
import { faceStone } from './stone-player.mjs';
const { publicKey, privateKey } = generateKeyPairSync('ed25519');
const app = createRaxServer({ cameraKeys: [publicKey], guests: true, listHandles: async () => [],
  verifyIdentity: async handle => ({handle, sub:'test:'+handle}), resolveHandleColors: async () => null });
// A white note with cyan and red edges on a dark tile in the world, away from the HUD.
function hasBadge(bytes) {
  const { data, width, height } = PNG.sync.read(bytes);
  const at = (x, y) => 4*(width*y+x);
  for (let y=Math.floor(height/4); y<height*3/4; y++) {
    for (let x=Math.floor(width/4); x<width*3/4; x++) {
      const i = at(x, y);
      if (data[i] > 80 || data[i+1] < 165 || data[i+2] < 165) continue;
      let white=0, dark=0, red=0, cyan=0;
      for (let r=y-1; r<y+11; r++) for (let c=x-6; c<x+6; c++) {
        const j = at(c,r);
        const a=data[j], b=data[j+1], d=data[j+2];
        if (a<20 && b<20 && d<30) dark++;
        if (a>165 && b>165 && d>165) white++;
        if (a>165 && b<110 && d<110) red++;
        if (a<80 && b>165 && d>165) cyan++;
      }
      if (dark>65 && white>15 && red>8 && cyan>8) return true;
    }
  }
  return false;
}
let browser, ws, timer;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const host = '127.0.0.1:' + app.server.address().port;
  browser = await chromium.launch({ channel: process.env.RAX_CHROME_CHANNEL, args: ['--disable-webgl'] });
  const page = await browser.newPage({viewport:{width:1000,height:660}});
  const errors = [];
  page.on('pageerror', e => { errors.push(e.message); console.log(e.message.slice(0,120)); });
  await page.addInitScript(() => {
    Object.defineProperty(navigator,'gpu',{value:undefined});
    window.acTOKEN = 'sky';
  });
  await page.route('**/*', route => route.request().url().startsWith('http://127.0.0.1:') ? route.continue() : route.abort());
  await page.goto('http://' + host + '/~origin?debug');
  await faceStone(app, page, {x:0, y:2, z:-4, yaw:0});
  ws = new WebSocket('ws://' + host + '/play?' + originQuery + '&camera=tiktok');
  let proof, pose, ready = false;
  ws.on('message', raw => {
    const m = JSON.parse(raw);
    if (!m.cameraChallenge) return;
    ready = true;
    proof = sign(null, Buffer.from('rax:tiktok:' + m.cameraChallenge), privateKey).toString('base64');
  });
  await once(ws, 'open');
  timer = setInterval(() => {
    if (!ready || !pose) return;
    ws.send(JSON.stringify({type:'tv-eye', proof, pose}));
    proof = undefined;
  }, 100);
  async function expectBadge(visible, width) {
    const deadline = Date.now() + 30000;
    do {
      await page.waitForTimeout(400);
      const image = await page.screenshot();
      if (hasBadge(image) === visible) {
        if (process.env.EYE_PREVIEW) {
          await writeFile(process.env.EYE_PREVIEW+'-'+width+'.png', image);
        }
        return;
      }
    } while (Date.now() < deadline);
    assert.fail(visible ? 'missing camera badge at '+width : 'camera badge still visible after close');
  }
  for (const [width,height] of [[1000,660],[390,800]]) {
    await page.setViewportSize({width,height});
    const p = await page.evaluate(() => { raxLook({yaw:0,pitch:0}); return raxDebug().player; });
    pose = [p.x,p.y + .4,p.z+4.5,180,0];
    await expectBadge(true, width);
    ws.send(JSON.stringify({type:'tv-chat',user:'👩🏿‍🎨🌊',text:'hello Rax '+width}));
    // Count cyan and red note edges in the left HUD, away from the world eye.
    const deadline = Date.now() + 12000;
    for (;;) {
      await page.waitForTimeout(300);
      const image = await page.screenshot();
      const { data } = PNG.sync.read(image);
      let cyan = 0, red = 0;
      for (let y = height - 180; y < height - 50; y++) for (let x = 0; x < 32; x++) {
        const i = (width * y + x) * 4;
        if (data[i] < 90 && data[i+1] > 200 && data[i+2] > 200) cyan++;
        if (data[i] > 200 && data[i+1] < 110 && data[i+2] < 130) red++;
      }
      if (cyan >= 8 && red >= 8) {
        if (process.env.EYE_PREVIEW) await writeFile(process.env.EYE_PREVIEW+'-chat-'+width+'.png', image);
        break;
      }
      assert.ok(Date.now() < deadline, 'missing TikTok comment icon at '+width);
    }
  }
  clearInterval(timer);
  ws.close();
  await once(ws, 'close');
  await expectBadge(false, 'closed');
  assert.deepEqual(errors, []);
} finally {
  clearInterval(timer);
  ws?.close();
  await browser?.close();
  await app.close();
}
