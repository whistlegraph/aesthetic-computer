// WKWebView sends caption events to the prompt, with Rax in its child frame.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-caption-sheet-'));
const app = createRaxServer({ guests: true, oneRoom: true, stateDir: dir, listHandles: async () => [],
  verifyIdentity: async handle => ({ handle, sub: 'test:' + handle }) });
await app.ready;
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
const base = 'http://127.0.0.1:' + app.server.address().port;
const browser = await chromium.launch({ channel:'chrome', args:['--autoplay-policy=no-user-gesture-required'] });
try {
  const page = await browser.newPage({ viewport: { width: 480, height: 390 } });
  page.setDefaultTimeout(13000);
  await page.route(base + '/prompt', route => route.fulfill({ contentType:'text/html', body:`
    <script>
      window.acTOKEN = 'jeffrey';
      onmessage = ({data}) => {
        if (data.type === 'rax:sheet:hello') frames[0].postMessage({
          type:'rax:sheet', open:true, phase:'opened', grid:{pixel:1,left:0,top:0,width:480,height:390}
        }, location.origin);
      };
    </script>
    <iframe width="480" height="390" src="/?debug&embed=prompt"></iframe>` }));
  await page.addInitScript(() => {
    window.talk = [];
    window.webkit = {messageHandlers:{acCaptions:{postMessage:m=>window.talk.push(m.on)}}};
    navigator.mediaDevices.getUserMedia = async () => new AudioContext().createMediaStreamDestination().stream;
  });
  const said = [];
  page.on('websocket', socket => socket.on('framesent', ({payload})=>{
    if (typeof payload==='string' && payload.startsWith('{') && JSON.parse(payload).type==='say') said.push(payload);
  }));
  await page.goto(base + '/prompt');
  const game = page.frames().find(f=>f.url().includes('embed=prompt'));
  await game.waitForFunction(()=>!!window.raxMicrophoneGrant?.());
  const speak = text => page.evaluate(text=>dispatchEvent(new CustomEvent('ac:caption',{detail:{text,final:true}})),text);
  const subtitle = text => game.waitForFunction(t=>document.querySelector('#game + [aria-live]')?.textContent.endsWith(t),text,{timeout:3000});
  await game.evaluate(()=>document.querySelector('#game').focus());
  await page.keyboard.press('Alt+KeyM');
  await game.waitForFunction(()=>window.talk.at(-1)===true);
  await speak('Aesel add rain');
  await subtitle('Aesel add rain');
  assert.equal(await game.evaluate(()=>!!window.rax.state().voice),false);
  await page.keyboard.press('Alt+KeyM');
  await game.waitForFunction(()=>window.talk.at(-1)===false);
  await speak('late caption');
  await page.waitForTimeout(250);
  assert.equal(await game.evaluate(()=>document.querySelector('#game + [aria-live]').textContent.includes('late caption')),false);
  await game.evaluate(()=>document.querySelector('#game').focus());
  await page.keyboard.down('m');
  await game.waitForFunction(()=>window.talk.at(-1)===true);
  await speak('testing the microphone');
  await subtitle('testing the microphone');
  await page.keyboard.up('m');
  assert.deepEqual(said,[]);
  console.log('Mac host captions reached the visible sheet with captions and M. No chat, voice asks, or late captions.');
} finally {
  await browser.close();
  await app.close();
  await rm(dir,{recursive:true,force:true});
}
