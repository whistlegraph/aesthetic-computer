import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';

const app = createRaxServer({ guests: true, listHandles: async () => [] });
let browser;
const fixture = `import {createView} from './view.mjs';
import {STAGE,STAGE_HALF,CFG,skyEntry,spawn} from './world.mjs';
import {BowlPaint,LocalBowlPaint,PAINT_SCALE,PAINT_SIZE,PAINT_TILE,PAINT_TILES} from './bowl-paint.mjs';
import {paintScale} from './bowl-surface.mjs';
import {WALK} from './bowl-walk.mjs';
import {padMounts} from './bell-grip.mjs';
import {musicPads} from './pool-view.mjs';
import {bowlHeight,GLOW_INK} from './skate-bowl.mjs';
import {PAGE_COUNT,PAGE_GRID,mergeRegion,pageTiles} from './bowl-stream.mjs';
// Exercise the WebGPU paint pipeline on headless software adapters too.
if (!location.search) {
  const {LensScene3D}=await import('./lens-host.mjs');
  LensScene3D.create=async(canvas,options)=>{
    const device=await (await navigator.gpu.requestAdapter()).requestDevice();
    const host=new LensScene3D(canvas,device,options);
    await host.ready;
    return host;
  };
}
const view=await createView(document.querySelector('#game'));let paint=new BowlPaint(), detail;
// Hold the pose and the sun still to separate illumination from animation.
// Run the same key through a dry step and two dense coats of spray paint.
window.keyLight=async(color,pressed)=>{
  const pad=padMounts()[0], paint=new BowlPaint();
  const at=(r,t)=>({x:pad.x-r,z:t});
  const p={...spawn(0,2,STAGE_HALF),...at(0,0),yaw:100,pitch:0,y:WALK.y+CFG.eyeHeight,alive:true,onGround:true};
  const camera={...at(-3.1,-.97),y:WALK.y+2.1,yaw:-72.63,pitch:-23};
  const chimes=[], windSeconds=Date.UTC(2026,11,13)/1000+72;
  chimes.pads=musicPads()(windSeconds,pressed ? new Map([[0,p]]) : new Map());
  let seed=0;
  if (color) for(let i=-6;i<=6;i++) for(let m=0;m<4;m++)
    paint.spray(at(-.95,i*.12),at(.98,i*.12),color,seed++,1.85);
  for(let i=0;i<3;i++) {
    view.render({players:[p],seat:-1,me:null,half:STAGE_HALF,roomKey:STAGE,roof:true,stageScheme:'practice',camera,
      chimes,windSeconds,worldTime:10,bare:true,shadows:false,bowlPaint:paint,sunAt:0});
    await new Promise(requestAnimationFrame);
  }
  return [[-.67,0,0],[0,0,.89],[0,0,1.57],[0,1.7,0]].map(([r,t,h])=>{
    const {x,z}=at(r,t), q=window.raxProjector.project(x,WALK.y+h,z);
    return [(1+q.x)/2,(1-q.y)/2];
  });
};
window.floorLight=async mode=>{
  const p={x:0,y:CFG.eyeHeight,z:6,onGround:true}, q={...p,x:2};
  const camera={x:.65,y:4,z:3,yaw:0,pitch:-53};
  const chimes=[], windSeconds=Date.UTC(2026,11,13)/1000+99;
  const song=view.stoneSong, both=new Map([[1,p],[2,q]]);
  song.reset();
  if (mode>0) song.step(windSeconds-1,both);
  chimes.stones=song.step(windSeconds,mode===1 ? both : new Map());
  if (mode===2) song.step(windSeconds+1,new Map());
  for (let i=0;i<2;i++) {
    view.render({players:[],seat:-1,me:null,half:STAGE_HALF,roomKey:STAGE,roof:true,stageScheme:'practice',camera,
      chimes,windSeconds:windSeconds+(mode===2 ? 1 : 0),worldTime:10,bare:true,shadows:false,bowlPaint:new BowlPaint(),sunAt:0});
    await new Promise(requestAnimationFrame);
  }
  return [p,q,{...p,x:-1.7}].map(body=>{
    const {x,y,z}=song.under(body), at=window.raxProjector.project(x,y,z);
    return [(1+at.x)/2,(1-at.y)/2];
  });
};
window.draw=async(mode)=>{
  if (mode.ink==='blank') paint=new BowlPaint();
  else if (mode.ink) {
    // The same spray grains, one blue step apart. Only the phosphor
    // should light the unpainted stone around the crescent at night.
    paint=new BowlPaint();
    const ink=mode.ink==='glow' ? GLOW_INK : GLOW_INK-1;
    let seed=0;
    const stroke=(a,b)=>paint.spray(a,b,ink,seed++,1.3);
    const point=(x,z)=>({x,z:z+6.2});
    const arc=j=>point(-.55+1.05*Math.cos(j*Math.PI/24),1.05*Math.sin(j*Math.PI/24));
    const inner=j=>point(.60+1.10*Math.cos(j*Math.PI/48),1.05*Math.sin(j*Math.PI/48));
    for (let i=0;i<32;i++) {
      stroke(arc(8+i),arc(9+i));
      stroke(inner(32+i),inner(33+i));
    }
    for (const [x,z,r] of [[.81,.17,.47],[1.66,.82,.17],[.28,-.56,.15]]) {
      stroke(point(x-r,z),point(x+r,z));
      stroke(point(x,z-r),point(x,z+r));
    }
  }
  if(mode===5) {
    const local = new LocalBowlPaint();
    for(let id=0;id<1114;id++) local.install(id,{rev:1,bytes:new Uint8Array(PAINT_TILE*PAINT_TILE*4)});
    for(const [id,tile] of paint.tiles) local.install(id,tile);
    paint=local;
  }
  // Hold the pre-wave frame until mode 7, even on a slow software GPU.
  if(mode===6) paint.applyWash({revision:paint.revision+1,ids:[...paint.tiles.keys()]},Infinity);
  if(mode===7) {
    paint.fade.start=performance.now()-2500;
    const rev=paint.revision+1;
    for(const [id,tile] of paint.tiles) if(tile.bytes.some(Boolean))
      paint.install(id,{rev,bytes:new Uint8Array(tile.bytes.length)});
  }
  if(mode===1 || mode===8) {
    paint.line({x:-.7,z:11.8},{x:.7,z:11.8},.26,0xff00ff,255);
    paint.line({x:0,z:11.1},{x:0,z:12.4},.26,0xff00ff,255);
  }
  if(mode===0 || mode===2) paint=new BowlPaint();
  if(mode===3) paint.spray({x:-15.2,z:-.7},{x:-15.2,z:.7},0xff00ff,71,1.7);
  // A raw texture disc on the steepest band tests the projection itself,
  // independently of any slope compensation in the brush.
  const r=13.525, c=Math.cos(Math.PI/6);
  if(mode===9) {
    paint=new BowlPaint();
    const q = r*paintScale(r)*PAINT_SCALE, u=PAINT_SIZE/2+Math.floor(.5*q), v=PAINT_SIZE/2+Math.floor(c*q);
    for(let y=-8;y<=8;y++) for(let x=-8;x<=8;x++)
      if(x*x+y*y<=64) paint.pixel(u+x,v+y,0xff00ff,255);
    paint.finish();
  }
  if(mode==='sky') {
    paint=new LocalBowlPaint();
    const pink = new Uint8Array(new Uint32Array(1024).fill(0xffff00ff).buffer);
    for(let id=0; id<PAINT_TILES; id++) paint.tiles.set(id,{rev:1,bytes:pink});
    paint.generation++;
  }
  if(mode==='soft') {
    const blue = new Uint8Array(new Uint32Array(1024).fill(0xffff2211).buffer);
    detail = new Map(paint.tiles);
    paint.detail={arrived:new Float64Array(PAGE_COUNT).fill(Infinity),tiles:new Map()};
    for(let id=0; id<PAINT_TILES; id++) paint.tiles.set(id,{rev:0,bytes:blue});
    paint.generation++;
  }
  if(mode==='region' || mode==='sharp') {
    // The larger trampoline covers the middle page. Pick the first
    // adjacent strip of visible court and a clipped rectangular edge.
    for(const [i, ids] of pageTiles.entries()) {
      if (mode==='region' && i!==Math.floor(PAGE_COUNT/2)+PAGE_GRID && i!==Math.floor(PAGE_GRID/2)) continue;
      mergeRegion(paint,i,new Map(ids.map(id=>[id,detail.get(id)])),-Infinity);
    }
  }
  const player = typeof mode === 'string' ? skyEntry(spawn(0,2,STAGE_HALF),mode==='dive') : null;
  if (player && mode!=='sky') player.y = CFG.eyeHeight+15;
  if (player && mode!=='sky' && mode!=='dive') delete player.skyEntry;
  // Keep the fixed magenta thresholds in daylight and the tide between waves.
  const camera=mode.ink ? {x:0,y:4.1,z:4.87,yaw:0,pitch:-72} :
    player ? null : mode===9 ? {x:5.95,y:bowlHeight(r,0,14)+.29,z:11.9*c,yaw:30,pitch:-10} :
    (mode===3||mode===4) ? {x:-15.2,y:6.1,z:-.65,yaw:0,pitch:-72} : {x:0,y:4.6,z:8.1,yaw:0,pitch:-41};
  for(let i=0;i<(player || mode.ink ? 3 : 6);i++){
    view.render({players:player?[player]:[],seat:player?0:-1,me:player,half:STAGE_HALF,roomKey:STAGE,roof:true,stageScheme:'practice',camera,windSeconds:Date.UTC(2026,11,13)/1000+72,worldTime:10,bare:true,shadows:false,bowlPaint:paint,sunAt:mode.sun??.5});
    await new Promise(requestAnimationFrame);
  }
  return document.querySelector('#game').raxStats.backend;
};`;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const native = process.env.RAX_XVFB==='1';
  const gpu = native ? ['--ozone-platform=x11','--enable-gpu','--enable-features=Vulkan','--use-vulkan=native','--use-angle=vulkan']
    : process.platform==='linux' ? ['--enable-gpu','--use-angle=gl'] : [];
  browser = await chromium.launch({ channel:'chrome', headless:!native,
    args:['--enable-unsafe-webgpu','--ignore-gpu-blocklist','--enable-unsafe-swiftshader',...gpu] });
  for (const backend of ['webgpu', 'webgl2', 'canvas2d']) {
    const page = await browser.newPage({ viewport: { width: 640, height: 360 } }),
      errors = [];
    page.on('pageerror', (e) => {
      errors.push(e.message);
      console.error(e.message);
    });
    page.on('console', (m) => {
      if (/validation error|error while parsing WGSL|INVALID_OPERATION/i.test(m.text())) errors.push(m.text().slice(0,320));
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
        process.env.RAX_BOWL_PAINT_CAPTURE && (mode === 1 || mode === 3)
          ? process.env.RAX_BOWL_PAINT_CAPTURE + (mode === 3 ? '-deck-' : '-') + backend + '.png'
          : undefined;
      const { data, width, height } = PNG.sync.read(await page.screenshot({ path: file }));
      let n = 0, left = width, right = 0, top = height, bottom = 0;
      for (let i = 0; i < data.length; i += 4) {
        if (data[i] <= 170 || data[i+1] >= 90 || data[i+2] <= 170) continue;
        n++;
        if (mode === 9) {
          const x = i/4 % width, y = Math.floor(i/4/width);
          left=Math.min(left,x); right=Math.max(right,x);
          top=Math.min(top,y); bottom=Math.max(bottom,y);
        }
      }
      if (mode === 9) {
        const w=right-left+1, h=bottom-top+1;
        console.log(backend, 'lip disc', w, h);
        assert.ok(w>20 && h>20 && Math.abs(w/h-1)<.15,backend+' keeps a raster disc round at the lip');
      }
      return n;
    };
    const {width,height}=page.viewportSize();
    for (const sun of (backend==='canvas2d' ? [.5,0] : [.5,.785,0])) {
      const light=sun===.5 ? 'day' : sun ? 'dusk' : 'night';
      const sample=async ink=>{
        assert.equal(await page.evaluate(m=>draw(m),{ink,sun}),backend);
        const prefix=process.env.RAX_BOWL_PAINT_CAPTURE;
        const path=prefix && prefix+'-'+backend+'-'+ink+'-'+light+'.png';
        return PNG.sync.read(await page.screenshot({path})).data;
      };
      const blank=light==='night' && backend!=='canvas2d' ? await sample('blank') : null;
      const control=await sample('ordinary'), glow=await sample('glow');
      let bright=0, spill=0, far=0, dimmed=0;
      for (let i=0;i<glow.length;i+=4) {
        if (control[i+1]-glow[i+1]>45) dimmed++;
        if (glow[i+1]-control[i+1]<25 || glow[i+1]-glow[i]<25) continue;
        bright++;
        if (blank && Math.abs(control[i+1]-blank[i+1])<4 && Math.abs(control[i]-blank[i])<4) spill++;
        const x=i/4%width, y=Math.floor(i/(4*width));
        if (Math.abs(x-width/2)>width*.21 || Math.abs(y-height/2)>height*.27) far++;
      }
      console.log(backend,{sun,bright,spill,dimmed});
      assert.ok(light==='day' ? bright<100 : bright>300,backend+' responds to '+light);
      assert.ok(dimmed<100,backend+' keeps the phosphor grains bright');
      assert.ok(far<100,backend+' keeps the glow near the spray');
      if (blank) assert.ok(spill>100,backend+' lights the neighbouring stone');
    }
    const samples=async (points,name)=>{
      const prefix=process.env.RAX_BOWL_PAINT_CAPTURE;
      const {data}=PNG.sync.read(await page.screenshot({path:prefix && prefix+'-'+backend+'-key-'+name+'.png'}));
      return points.map(([u,v])=>{
        const rgb=[0,0,0];
        for(let y=-2;y<=2;y++) for(let x=-2;x<=2;x++){
          const i=4*((Math.floor(v*height)+y)*width+Math.floor(u*width)+x);
          for(let c=0;c<3;c++) rgb[c]+=data[i+c]/25;
        }
        return rgb.map(Math.round);
      });
    };
    const key=async (color,pressed,name)=>samples(await page.evaluate(args=>keyLight(...args),[color,pressed]),name);
    const idle=await key(null,false,'idle'), dry=await key(null,true,'dry');
    const red=await key(0xff2136,true,'red'), blue=await key(0x116dff,true,'blue');
    console.log(backend,{idle,dry,red,blue});
    assert.ok(dry[0][0]>idle[0][0]+55,backend+' lights the stone under a foot');
    assert.ok(red[0][0]>blue[0][0]+90 && blue[0][2]>red[0][2]+90,backend+' transmits the painted colours');
    assert.ok(red[1][0]>blue[1][0]+16 && blue[1][2]>red[1][2]+16,backend+' casts painted light onto the player');
    assert.ok(blue[1][2]-red[1][2]>blue[2][2]-red[2][2],backend+' lights the body from below');
    assert.ok(Math.abs(dry[3][0]-idle[3][0])<18,backend+' leaves the next key at rest');
    const floor=async mode=>samples(await page.evaluate(n=>floorLight(n),mode),'floor-'+mode);
    const before=await floor(0), lit=await floor(1), fading=await floor(2);
    const energy=rgb=>rgb[0]+rgb[1]+rgb[2];
    console.log(backend,{before,lit,fading});
    for (const i of [0,1]) {
      assert.ok(energy(lit[i])>energy(fading[i])+35,backend+' holds both players’ stones');
      assert.ok(energy(fading[i])>energy(before[i])+35,backend+' remembers the path');
    }
    assert.ok(Math.abs(energy(lit[2])-energy(before[2]))<35,backend+' keeps the rest of the floor quiet');
    const clean = await count(0), painted = await count(1);
    if (backend !== 'canvas2d') {
      assert(await count(5) > clean+50, backend+' restores the dense bowl');
      assert(await count(6) > clean+50, backend+' keeps the pre-wave image');
      assert(await count(7) <= clean+5, backend+' switches to the washed image');
      assert(await count(8) > clean+50, backend+' paints into the switched image');
    }
    const reset = await count(2),
      deck = await count(4),
      sprayed = await count(3);
    console.log(backend, { clean, painted, reset, deck, sprayed });
    assert(sprayed > deck + 30, backend + ' shows spray on the walkway');
    assert(painted > clean + 50, backend + ' shows the bank mark');
    assert(reset <= clean + 5, backend + ' clears the old source');
    await count(9);
    const sky = await count('sky'), dive = await count('dive'), jump = await count('jump');
    const soft = await count('soft'), region = await count('region'), sharp = await count('sharp');
    await page.emulateMedia({reducedMotion:'reduce'});
    const reduced = await count('sky');
    console.log(backend, {sky, dive, jump, soft, region, sharp, reduced});
    assert(dive > sky+1000 && dive < jump*.95, backend+' reveals part of the paint during a respawn dive');
    assert(reduced > sky+1000, backend+' skips the entry effect with reduced motion');
    assert(soft < jump*.05 && region > soft+100 && region < jump*.35 && sharp > jump*.95,
      backend+' develops the preview one region at a time');
    assert.deepEqual(errors, []);
    await page.close();
  }
} finally {
  await browser?.close();
  await app.close();
}
