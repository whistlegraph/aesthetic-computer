// Exercise the actual file chooser, opaque worker, room socket and a second
// browser panel. Only the first tab ever sees the game or runs its code.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { starterGame } from '../../system/public/oskie/format.mjs';
import { gardenPlayer, probeGarden } from './oskie-probe.mjs';

const app=createRaxServer(gardenPlayer);
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base='http://127.0.0.1:'+app.server.address().port;
  const channel=process.env.RAX_CHROME_CHANNEL || undefined;
  browser=await chromium.launch({channel,args:['--enable-unsafe-swiftshader','--autoplay-policy=no-user-gesture-required',
    ...(channel && process.platform==='linux' ? ['--enable-gpu','--use-angle=gl'] : [])]});
  const viewer=await browser.newPage();
  await viewer.goto(base+'/health');
  await viewer.evaluate(async()=>{
    const {PROTOCOL,STAGE}=await import('/world.mjs');
    const {oskiePiece}=await import('/pieces/oskie-panel.mjs');
    const {OSKIE_PANEL}=await import('/bowl-walk.mjs');
    window.framesSeen=0;
    window.notes=[];
    window.pixel=[];
    const screen={pixels:new Uint8ClampedArray(256*256*4)};
    const panel=oskiePiece({face:OSKIE_PANEL,sound:()=>({ready:true,voice(hz,duration,{place}) {
      notes.push({hz,x:place.x});
    }})});
    const socket=new WebSocket('ws://'+location.host+'/play?watch=1&room='+STAGE+'&protocol='+PROTOCOL);
    socket.onmessage=({data})=>{
      const msg=JSON.parse(data);
      if (msg.type==='oskie-end') window.stopped=true;
      if (msg.type!=='oskie-frame') return;
      panel.receive(msg);
      panel.paint({screen,ink(){},plot(){}});
      const centre=(128*256+128)*4;
      pixel=[...screen.pixels.slice(centre,centre+3)];
      framesSeen++;
      if (notes.length && pixel[0]>220 && pixel[1]<50) window.synced=true;
    };
    await new Promise((resolve,reject)=>{socket.onopen=()=>resolve(true);socket.onerror=()=>reject(Error('No socket'));});
  });
  const player=await browser.newPage({viewport:{width:520,height:360}});
  const errors=[];
  const picker=player.waitForEvent('filechooser',{timeout:60000});
  // Select the canvas fallback so this two-browser test needs no GPU.
  await player.route('**/lens-host-gl.mjs*',r=>r.abort());
  player.on('pageerror',e=>errors.push(e.message));
  player.on('console',m=>{if(m.text().startsWith('Oskie panel:')) errors.push(m.text());});
  await player.addInitScript(()=>{if(window===top)sessionStorage.setItem('ac-density','3')});
  await player.addInitScript(probeGarden);
  await player.goto(base+'/~bell-garden?debug&gl=1');
  await player.waitForFunction(()=>window.raxDebug?.().dock?.t===1 && raxDebug().inside?.id==='oskie-panel');
  const game=starterGame('light','Test light');
  game.files['game.mjs'].text=`
    let red=false;
    export function sim(a){if(!red && a.keys().includes('KeyW')){red=true; a.tone(660,.1);}}
    export function paint(a){red?a.wipe(255,0,0):a.wipe(0,255,0);}
  `;
  await player.keyboard.press('Control+o');
  const chooser=await picker;
  await chooser.setFiles({name:'light.oskie',mimeType:'application/json',buffer:Buffer.from(JSON.stringify(game))});
  const frame=await player.waitForSelector('iframe[title="Test light"]',{state:'attached'});
  assert.equal(await frame.getAttribute('sandbox'),'allow-scripts');
  console.log('File opened in sandbox');
  await viewer.waitForFunction(()=>window.framesSeen>0 && pixel[1]>245 && pixel[0]<10);
  console.log('Viewer sees game');
  await player.keyboard.down('w');
  await viewer.waitForFunction(()=>window.synced);
  await player.keyboard.up('w');
  // Swap without leaving the stone. A selected file and a dropped file
  // follow the same validation and worker path.
  game.manifest.title='Blue light';
  game.files['game.mjs'].text='export function paint(a){a.wipe(0,0,255)}';
  await player.evaluate(game=>{
    const dataTransfer=new DataTransfer();
    dataTransfer.items.add(new File([JSON.stringify(game)],'blue.oskie'));
    window.dispatchEvent(new DragEvent('drop',{dataTransfer}));
  },game);
  await viewer.waitForFunction(()=>pixel[2]>245 && pixel[0]<10);
  await viewer.evaluate(()=>window.stopped=false);
  await player.keyboard.press('Escape');
  await viewer.waitForFunction(()=>window.stopped);
  assert.deepEqual(await viewer.evaluate(()=>notes.map(n=>n.hz)),[660]);
  assert.ok(await viewer.evaluate(()=>notes[0].x<0 && !document.querySelector('iframe')));
  assert.deepEqual(errors,[]);
  console.log('Second browser saw the changed pixels and heard one spatial note. Escape released the panel.');
} finally {
  await browser?.close();
  await app.close();
}
