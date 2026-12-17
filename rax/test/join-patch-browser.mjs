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
import { joinCode, joinPatchQr, joinPatchNight } from '../hud.mjs';
import { ErrorCorrectLevel } from '../qr.mjs';

const url = 'https://rax.ac/pair#sample7', matrix = joinCode(url, ErrorCorrectLevel.L);
const fixture = `import { createView } from './view.mjs';
const canvas = document.querySelector('#game'), view = await createView(canvas);
const camera = {x:0,y:3,z:0,yaw:90,pitch:0,zoom:1}, self = {handle:'pilot',owner:'fixture',seat:-1};
window.patch = async () => {
  // The fixture replaces the client that normally lifts the boot cover.
  document.documentElement.classList.remove('rax-boot');
  for(let i=0;i<3;i++) {
    // The address and plate below use the night palette.
    view.render({sunAt:0,stats:true,camera,self,owner:'fixture',seat:-1,spectator:true,members:[self],shadows:false,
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
    const page = await browser.newPage({viewport:{width,height},colorScheme:'dark'});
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
    const {margin,marginX,width:cols,size:rows} = joinPatchQr(matrix);
    const pitch = box.w/(cols+2);
    assert(Number.isInteger(pitch)&&pitch>=1,JSON.stringify({kind,box}));
    for(let row=-margin;row<matrix.length+margin;row++) for(let col=-marginX;col<matrix.length+marginX;col++) {
      assert.equal(pixel((1+col+marginX)*pitch,(1+row+margin)*pitch),matrix[row]?.[col]?0:0xffffff,kind+' code and quiet zone');
    }
    const caption = (rows+4)*pitch;
    for(const y of [2*pitch,caption-4*pitch,caption+2*pitch,box.h-3*pitch]) {
      assert.notEqual(pixel(0,y),joinPatchNight.sides[0],'no left border');
      assert.notEqual(pixel(box.w-1,y),joinPatchNight.sides[1],'no right border');
    }
    const colors = new Set();
    for(let y=caption;y<box.h-1;y++) for(let x=1;x<box.w-1;x++) colors.add(pixel(x,y));
    for(const ink of [0xff83c6,0x80f4cf,0xa9dfff]) assert(colors.has(ink),kind+' full slash and address');
    assert(colors.has(joinPatchNight.plate),kind+' label backing');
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
