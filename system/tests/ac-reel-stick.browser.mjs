// Exercise the prompt host and the reel with two native-size frames in Chromium.
import assert from 'node:assert/strict';
import { fileURLToPath } from 'node:url';
import { chromium, webkit } from 'playwright';
import sharp from 'sharp';

const width = 160, height = 100;
const poster = await sharp(Buffer.from(`<svg width="160" height="100">
  <rect width="160" height="100" fill="#164a80"/><rect x="112" width="8" height="100" fill="#ffdf42"/>
</svg>`)).png().toBuffer();
const browser = process.env.MIME_BROWSER === 'webkit' ? await webkit.launch() : await chromium.launch({ channel: 'chrome' });
try {
  const page = await browser.newPage({ viewport: { width, height } });
  page.setDefaultTimeout(20000);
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
    if (path === '/api/mime') return route.fulfill({json: {recent: ['one','two','three','four'].map(code =>
      ({code, media: {kind: 'kidlisp', code}}))}});
    if (path === '/mime-reel') return route.fulfill({contentType: 'text/html', body: `<!doctype html>
      <style>html,body{height:100%}body{overflow:hidden;overscroll-behavior:none}*{margin:0}canvas{display:block}</style><canvas width="160" height="100"></canvas><script type="module">
      import * as reel from '/lib/mime-reel.mjs';
      const canvas = document.querySelector('canvas'), ctx = canvas.getContext('2d');
      const image = ctx.createImageData(canvas.width,canvas.height);
      const api = {screen:{width:canvas.width,height:canvas.height,pixels:image.data}, ink(){return this}, write(){return this}};
      let address, ready = false;
      reel.start({hosted:true, send: m => parent.postMessage(m.content,location.origin), needsPaint(){},
        jump(to,accept){ if(accept()){window.atCard=address=to;reel.loadStarted();ready=true} }});
      import {mimeWheel} from '/lib/mime-wheel.mjs';
      mimeWheel(y => reel.scroll({y}), cancel => reel.scroll({end:true,cancel}))(true);
      addEventListener('message', ({data}) => {
        if(data.type === 'mime:sheet') reel.setOpen(data.open);
        if(data.type === 'mime:sheet:scroll') reel.scroll({x:0,y:data.pixels,end:data.end,cancel:data.cancel});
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
    return route.fulfill({contentType:'text/html',body:`<!doctype html><style>html,body{height:100%}body{overflow:hidden;overscroll-behavior:none}*{margin:0}#aesthetic-computer{height:100vh;background:#124720}</style>
      <div id="aesthetic-computer"></div><script type="module">
      import {mimeSheet} from '/lib/mime-sheet.mjs';
      window.mimeSheet = mimeSheet; mimeSheet({action:'armed',on:true}); mimeSheet({action:'warm'});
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
  // A short drag holds its first native sample even while the worker catches up.
  await page.mouse.move(60, 80);
  await page.mouse.down();
  await page.mouse.move(60, 54);
  await page.evaluate(() => mimeSheet({action: 'grab'}));
  await page.waitForFunction(() => Math.abs(document.querySelector('iframe').getBoundingClientRect().y - 74) < 0.1);
  await page.mouse.up();
  await page.waitForFunction(() => !acMimeSheet.up);
  // On a fast swipe even the lift can precede the worker's acknowledgment.
  await page.mouse.move(60, 90);
  await page.mouse.down();
  await page.mouse.move(60, 28);
  await page.mouse.up();
  await page.evaluate(() => mimeSheet({action: 'grab'}));
  await page.waitForFunction(() => document.querySelector('iframe').style.pointerEvents === 'auto');
  assert.equal(await page.locator('iframe').evaluate(el => el.getBoundingClientRect().top), 0);
  // The host's badge is above the guest, and one element follows the rollout.
  await page.evaluate(async () => {
    const {createRolloutOverlay} = await import('/lib/rollout-overlay.mjs');
    window.rollout = createRolloutOverlay();
    rollout(2);
    rollout(5, 'reloading', 'abcdef0');
  });
  await page.addStyleTag({path: fileURLToPath(new URL('../public/aesthetic.computer/style.css', import.meta.url))});
  const badge = page.getByRole('link', {name: /reloading abcdef0/});
  assert.equal(await badge.count(), 1);
  assert.ok(await badge.evaluate(el => {
    const {right, top} = el.getBoundingClientRect();
    return el.contains(document.elementFromPoint(right - 5, top + 5));
  }));
  // A control in the visible guest occupies the badge's preferred corner.
  const control = await guest.evaluateHandle(() => {
    const el = document.createElement('button');
    el.style.cssText = 'position:fixed;right:0;top:0;width:90px;height:32px';
    el.textContent = 'menu';
    document.body.append(el);
    return el;
  });
  await page.waitForFunction(() => {
    const r = document.querySelector('a[href="/commits"]').getBoundingClientRect();
    return r.bottom <= 0 || r.top >= 32 || r.right <= innerWidth - 90;
  });
  const canvas = badge.locator('canvas');
  const ink = await canvas.evaluate(el => {
    const data = el.getContext('2d').getImageData(0, 0, el.width, el.height).data;
    const colors = new Set();
    for (let i = 0; i < data.length; i += 4) {
      if (data[i + 3] !== 255) return null;
      colors.add((data[i] << 16) | (data[i + 1] << 8) | data[i + 2]);
    }
    return { colors: colors.size, height: el.height, width: el.width };
  });
  assert.ok(ink && ink.colors > 2 && ink.height === 11 && ink.width < 48);
  await control.evaluate(el => el.remove());
  await page.evaluate(() => rollout(0));
  assert.equal(await badge.count(), 0);
  await page.emulateMedia({reducedMotion: 'reduce'});
  await page.evaluate(() => acMimeSheet.home());
  assert.equal(await page.evaluate(() => acMimeSheet.up), false);
  // A browser may keep its wheel target on the prompt after the iframe slides
  // under the stationary mouse. Exercise that delivery, then a native guest wheel.
  await page.emulateMedia({reducedMotion: 'no-preference'});
  // Playwright sends a complete mouse notch. Delay its scrollend to model
  // a trackpad that remains in contact after the same native displacement.
  const hold = frame => frame.evaluate(() => {
    window.addEventListener('scrollend', e => e.stopImmediatePropagation(), {
      capture:true, signal:(window.heldEnd = new AbortController()).signal,
    });
  });
  const lift = frame => frame.evaluate(() => {
    window.heldEnd.abort();
    document.dispatchEvent(new Event('scrollend'));
  });
  await hold(page);
  await hold(guest);
  await page.mouse.wheel(0, 60);
  await page.waitForFunction(() => Math.abs(document.querySelector('iframe').getBoundingClientRect().y - 40) < 1);
  await page.waitForTimeout(450);
  assert.equal(await page.locator('iframe').evaluate(el => el.getBoundingClientRect().y), 40);
  await page.mouse.wheel(0, -32);
  await page.waitForFunction(() => Math.abs(document.querySelector('iframe').getBoundingClientRect().y - 72) < 1);
  await lift(page);
  await lift(guest);
  await page.waitForFunction(() => !acMimeSheet.up);
  await page.mouse.wheel(0, 70);
  await page.waitForFunction(() => document.querySelector('iframe').style.pointerEvents === 'auto');
  assert.equal(await guest.evaluate(() => window.atCard), '$one');
  await hold(guest);
  await hold(page);
  await page.mouse.wheel(0, 70);
  await guest.waitForFunction(() => document.querySelector('canvas').getContext('2d').getImageData(0,30,1,1).data[0] === 255);
  await page.waitForTimeout(450);
  shot = await pixels();
  assert.deepEqual(rgb(shot, 0, 30), [255,220,145]);
  assert.equal(await guest.evaluate(() => window.atCard), '$one');
  await lift(page);
  await lift(guest);
  await guest.waitForFunction(() => window.atCard === '$two');
  await page.mouse.wheel(0, 60);
  await guest.waitForFunction(() => window.atCard === '$three');
  await page.mouse.wheel(0, 60);
  await guest.waitForFunction(() => window.atCard === '$four');
  console.log(browser.browserType().name(), 'verified reversible wheel travel, edge feedback and one landing per gesture.');
} finally { await browser.close(); }
