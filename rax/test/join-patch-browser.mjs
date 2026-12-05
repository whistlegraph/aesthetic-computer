// Check the patch against its actual framebuffer, including split-pane pixel scales.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm, writeFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { execFileSync } from 'node:child_process';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';
import { joinCode } from '../hud.mjs';
import { ErrorCorrectLevel } from '../qr.mjs';

const url = 'https://rax.ac/pair#sample7', matrix = joinCode(url, ErrorCorrectLevel.L);
const fixture = `import { createView } from './view.mjs';
const canvas = document.querySelector('#game'), view = await createView(canvas);
const camera = {x:0,y:3,z:0,yaw:90,pitch:0,zoom:1}, self = {handle:'pilot',owner:'fixture',seat:-1};
window.patch = async () => {
  for(let i=0;i<3;i++) {
    view.render({stats:true,camera,self,owner:'fixture',seat:-1,spectator:true,members:[self],shadows:false,
      pair:{url:${JSON.stringify(url)},address:'1954',number:'6382'}});
    await new Promise(requestAnimationFrame);
  }
  const {grid,hudRegions,backend}=canvas.raxStats;
  return {grid,backend,box:hudRegions.find(r=>r.id==='pair')};
};`;
const dir = await mkdtemp(join(tmpdir(), 'rax-join-patch-'));
const server = createRaxServer({stateDir:dir,guests:false,listHandles:async()=>[]});
let browser;
try {
  await server.ready; server.server.listen(0,'127.0.0.1'); await once(server.server,'listening');
  browser = await chromium.launch({channel:'chrome',args:['--enable-unsafe-webgpu']});
  for(const [kind,width,height] of [['desktop',960,540],['ff1',960,540],['ff1-half',480,270],['ff1-narrow',320,270]]) {
    const page = await browser.newPage({viewport:{width,height}});
    if (kind !== 'desktop') await page.addInitScript(()=>Object.defineProperty(navigator,'gpu',{value:undefined}));
    await page.route('**/client.mjs*',route=>route.fulfill({contentType:'application/javascript',body:fixture}));
    await page.goto('http://127.0.0.1:'+server.server.address().port+'/?grain=0'+(kind==='desktop'?'':'&console=ff1'));
    await page.waitForFunction(()=>window.patch);
    const {grid,box,backend} = await page.evaluate(()=>patch());
    assert(box,kind);
    assert.equal(backend,kind==='desktop'?'webgpu':'webgl2');
    const canvas = await page.locator('#game').boundingBox();
    const screen = PNG.sync.read(await page.screenshot());
    const pixel = (x,y) => {
      const col=Math.floor(canvas.x+(box.x+x+.5)*canvas.width/grid.width);
      const row=Math.floor(canvas.y+(box.y+y+.5)*canvas.height/grid.height);
      return screen.data.readUIntBE((row*screen.width+col)*4,3);
    };
    const pitch = (box.w-2)/(matrix.length+8);
    assert(Number.isInteger(pitch)&&pitch>=1,JSON.stringify({kind,box}));
    for(let row=-4;row<matrix.length+4;row++) for(let col=-4;col<matrix.length+4;col++) {
      assert.equal(pixel(1+(col+4)*pitch,1+(row+4)*pitch),matrix[row]?.[col]?0:0xffffff,kind+' code and quiet zone');
    }
    for(const y of [2,box.w-2,box.w+2,box.h-3]) {
      assert.equal(pixel(0,y),0x65899a,'the left frame shares one edge');
      assert.equal(pixel(box.w-1,y),0x52617e,'the right frame shares one edge');
    }
    const colors = new Set();
    for(let y=box.w;y<box.h-1;y++) for(let x=1;x<box.w-1;x++) colors.add(pixel(x,y));
    for(const ink of [0xff83c6,0x80f4cf,0xa9dfff]) assert(colors.has(ink),kind+' full slash and address');
    const topInk=pixel(1,box.w+1), bottomInk=pixel(1,box.h-2);
    assert.notEqual(topInk,bottomInk,'gradient runs through the URL panel');
    if(process.platform==='darwin') {
      const path=join(dir,kind+'.png');
      await writeFile(path,PNG.sync.write(screen));
      const scan=execFileSync('osascript',['-l','JavaScript','-',path],{encoding:'utf8',input:`ObjC.import('CoreImage');
function run(args) {
  const image=$.CIImage.imageWithContentsOfURL($.NSURL.fileURLWithPath(args[0])), ctx=$.CIContext.contextWithOptions($({}));
  const detector=$.CIDetector.detectorOfTypeContextOptions($.CIDetectorTypeQRCode,ctx,$.NSDictionary.dictionaryWithObjectForKey($.CIDetectorAccuracyHigh,$.CIDetectorAccuracy));
  const codes=detector.featuresInImage(image);
  return codes.count?ObjC.unwrap(codes.objectAtIndex(0).messageString):'';
}`}).trim();
      assert.equal(scan,url,kind+' OS camera decoder');
    }
    if(process.env.RAX_JOIN_PATCH_CAPTURE) await page.screenshot({path:join(process.env.RAX_JOIN_PATCH_CAPTURE,kind+'.png')});
    console.log(kind,backend,box.w+'×'+box.h,'pitch',pitch);
    await page.close();
  }
} finally {await browser?.close();await server.close();await rm(dir,{recursive:true,force:true});}
