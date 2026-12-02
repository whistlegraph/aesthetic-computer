// Exercise the prompt host and the reel with two native-size frames in Chromium.
import assert from 'node:assert/strict';
import { fileURLToPath } from 'node:url';
import { chromium } from 'playwright';
import sharp from 'sharp';

const width = 160, height = 100;
const poster = await sharp(Buffer.from(`<svg width="160" height="100">
  <rect width="160" height="100" fill="#164a80"/><rect x="112" width="8" height="100" fill="#ffdf42"/>
</svg>`)).png().toBuffer();
const browser = await chromium.launch({ channel: 'chrome' });
try {
  const page = await browser.newPage({ viewport: { width, height } });
  const base = 'http://localhost:4040';
  const seen = new Set();
  await page.route('https://oven.aesthetic.computer/**', route => {
    seen.add(new URL(route.request().url()).pathname);
    return route.fulfill({contentType: 'image/png', headers: {'access-control-allow-origin': '*'}, body: poster});
  });
  await page.route(base + '/**', route => {
    const path = new URL(route.request().url()).pathname;
    if (path.endsWith('.mjs')) {
      return route.fulfill({contentType: 'text/javascript',
        path: fileURLToPath(new URL('../public/aesthetic.computer' + path, import.meta.url))});
    }
    if (path === '/api/mime') return route.fulfill({json: {recent: ['one','two'].map(code =>
      ({code, media: {kind: 'kidlisp', code}}))}});
    if (path === '/mime-reel') return route.fulfill({contentType: 'text/html', body: `
      <style>*{margin:0}canvas{display:block}</style><canvas width="160" height="100"></canvas><script type="module">
      import * as reel from '/lib/mime-reel.mjs';
      const canvas = document.querySelector('canvas'), ctx = canvas.getContext('2d');
      const image = ctx.createImageData(canvas.width,canvas.height);
      const api = {screen:{width:canvas.width,height:canvas.height,pixels:image.data}, ink(){return this}, write(){return this}};
      let address, ready = false;
      reel.start({hosted:true, send: m => parent.postMessage(m.content,location.origin), needsPaint(){},
        jump(to,accept){ if(accept()){address=to;reel.loadStarted();ready=true} }});
      addEventListener('message', ({data}) => {
        if(data.type === 'mime:sheet') reel.setOpen(data.open);
        if(data.type === 'mime:sheet:stick') reel.stick(data);
      });
      function paint(){
        if(!reel.hold(ready,api.screen)){
          for(let i=0;i<image.data.length;i+=4)image.data.set([191,49,36,255],i);
        }
        if(reel.busy())reel.draw(api);
        ctx.putImageData(image,0,0);
        window.atCard=address;
        requestAnimationFrame(paint);
      }
      paint();
      </script>`});
    return route.fulfill({contentType:'text/html',body:`<style>*{margin:0}#aesthetic-computer{height:100vh;background:#124720}</style>
      <div id="aesthetic-computer"></div><script type="module">
      import {mimeSheet} from '/lib/mime-sheet.mjs';
      mimeSheet({action:'armed',on:true}); mimeSheet({action:'warm'});
      </script>`});
  });
  await page.goto(base);
  const iframe = page.frameLocator('iframe[title=mime]');
  await iframe.locator('canvas').waitFor({state:'attached'});
  const guest = page.frames().find(frame => frame.parentFrame());
  await guest.waitForFunction(() => window.atCard === '$one');
  const push = dy => page.evaluate(dy => acMimeSheet.stick(dy), dy);
  const pixels = async () => (await sharp(await page.screenshot()).removeAlpha().raw().toBuffer());
  const rgb = (data,x,y) => Array.from(data.subarray((y*width+x)*3,(y*width+x)*3+3));
  const paints = () => guest.evaluate(() => new Promise(resolve => requestAnimationFrame(() => requestAnimationFrame(resolve))));
  await push(0.65);
  let shot = await pixels();
  assert.deepEqual(rgb(shot, 40, 34), [18,71,32]);
  assert.deepEqual(rgb(shot, 40, 35), [191,49,36]);
  await push(-0.2);
  const y = await page.locator('iframe').evaluate(el => el.getBoundingClientRect().y);
  assert.ok(Math.abs(y - 55) < 0.1);
  await push(0.6); // Enter, then continue with the same hold.
  await push(0.62);
  await paints();
  shot = await pixels();
  assert.deepEqual(rgb(shot, 112, 37), [191,49,36]);
  assert.deepEqual(rgb(shot, 111, 38), [22,74,128]);
  assert.deepEqual(rgb(shot, 112, 38), [255,223,66]);
  assert.deepEqual(rgb(shot, 119, 99), [255,223,66]);
  assert.deepEqual(rgb(shot, 120, 99), [22,74,128]);
  await push(-0.32);
  await paints();
  shot = await pixels();
  assert.deepEqual(rgb(shot, 112, 69), [191,49,36]);
  assert.deepEqual(rgb(shot, 112, 70), [255,223,66]);
  await push(-0.5); // Cross the beginning of the first card without recentering.
  await page.waitForFunction(() => document.querySelector('iframe').getBoundingClientRect().y > 10);
  await push(-1);
  await push(0);
  assert.equal(await page.evaluate(() => acMimeSheet.up), false);
  assert.ok(seen.has('/grab/png/160/100/%24two') || seen.has('/grab/png/160/100/$two'));
  console.log('Chromium rendered the prompt and reel at the stick position in both directions. The incoming eight-pixel stripe stayed eight pixels wide.');
} finally { await browser.close(); }
