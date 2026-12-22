// node rax/test/bang-lens-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { chestPulse } from '../gait.mjs';
import { binocularView, eyeCones, faceSample } from '../binocular.mjs';
import { lensWide, unlens } from '../planet.mjs';
import { LOOK_LENS } from '../project.mjs';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';
const app = createRaxServer({guests:true});
await app.ready;
app.server.listen(0,'127.0.0.1');
await once(app.server,'listening');
const native = process.env.RAX_XVFB==='1';
const gpu = native ? ['--ozone-platform=x11','--enable-gpu','--enable-features=Vulkan','--use-vulkan=native','--use-angle=vulkan'] : [];
const browser = await chromium.launch({channel:'chrome',headless:!native,
  args:['--enable-unsafe-webgpu','--enable-unsafe-swiftshader','--ignore-gpu-blocklist',...gpu]});
try {
  for (const backend of ['Canvas','WebGPU','WebGL']) {
    const page = await browser.newPage();
    page.on('console', msg => {
      if (/validation error|error while parsing WGSL/i.test(msg.text())) console.error(msg.text().slice(0,800));
    });
    await page.route('**/lens-test', route=>route.fulfill({contentType:'text/html',body:'<canvas></canvas>'}));
    await page.goto('http://127.0.0.1:'+app.server.address().port+'/lens-test');
    await page.evaluate(async backend=>{
      const canvas = document.querySelector('canvas');
      let host;
      if (backend === 'Canvas') host = new (await import('./scene-canvas.mjs')).CanvasScene(canvas, {maxTriangles: 256});
      else if (backend === 'WebGPU') {
        // Exercise the hardware pipeline even on a software test adapter.
        const { LensScene3D } = await import('./lens-host.mjs');
        const adapter = await navigator.gpu.requestAdapter();
        host = new LensScene3D(canvas, await adapter.requestDevice(), {});
        await host.ready;
      } else host = await (await import('./lens-host-gl.mjs')).LensScene3DGL.create(canvas);
      host.resize(128,96);
      window.picture = ({bang, depth, firstPerson, binocular, cones, occluder=false, fogWall=false, projection, rocketWaves, warble, spray, pulse, saveSea, crossing, still, seaBend, seaFront, eyeX=0, offset=0, water=0, flow=0, paving=false, calmSea=false})=>{
        host.beginFrame();
        const tri = (a,b,c,ink=180)=>host.scene.triangle(...a,0,...b,0,...c,0,ink,ink,ink,128,96);
        tri([0,0],[128,0],[0,96],4); tri([0,96],[128,0],[128,96],4);
        for(let x=4+offset;x<128;x+=8) {
          tri([x,0],[x+3,0],[x,96]); tri([x,96],[x+3,0],[x+3,96]);
        }
        if (fogWall) {
          host.scene.triangleCount = 0;
          tri([0,0],[128,0],[0,96]); tri([0,96],[128,0],[128,96]);
        }
        for(let i=2;i<host.scene.triangleCount*12;i+=4) {
          host.scene.uvs[i] = depth > 0 ? 1/depth : 0;
          host.scene.uvs[i+1] = paving ? 0 : -1;
          if (paving) host.scene.uvs[i-2] = Math.floor(i/24)%16 * 64/depth;
        }
        // From the middle of the head, the green target is completely
        // hidden by the blue post. Both eyes can see around its edges.
        if (occluder) {
          host.scene.triangleCount=0;
          const bar = (w,z,d,color) => {
            for (const [x,y] of [[-w,-1],[w,-1],[-w,1],[-w,1],[w,-1],[w,1]]) {
              host.scene.vertices.set([x,y,z,...color],6*index);
              host.scene.uvs.set([0,0,1/d,-1],4*index++);
            }
            host.scene.triangleCount=index/3;
          };
          let index=0;
          bar(.024,.4,1.7,[0,1,0]);
          bar(.030,.1,.5,[0,0,1]);
        }
        // A translucent room tint covers the whole software HUD. Its
        // depth must not replace the stripes before the eyes resolve.
        if (firstPerson && backend === 'Canvas') {
          host.scene.vertices.set([-1,-1,-.9999,4,1,0, 3,-1,-.9999,4,1,0, -1,3,-.9999,4,1,0],
            host.scene.triangleCount++ * 18);
        }
        const lens = {firstPerson,binocular,cones,spray,pulse,water,flow,calmSea,saveSea, crossing, still, seaBend, seaFront, sx:1,sy:1,wide:1,lens:0,...projection,fovea:.5,over:2,glaze:0,dof:0,mist:0,time:1,unit:1/128,bang,rocketWaves,warble,warbleBass:[.8,.9,0,0]};
        if (fogWall) Object.assign(lens, {fovea:.36, core:true, mist:1, qualityLevel:3, worldScale:.6});
        // Aim down at the bowl from twelve metres above its centre.
        const metal = {layer:-1, east:[1,0,0], up:[0,0,-1], seaEye:[eyeX,12,0], shift:[0,0],lamp:[0,0,-1]};
        host.present({metal,flagstoneLayer:paving ? 0 : -1,clear:[0,0,0,1],lens: backend === 'Canvas' ? null : lens, worldWaves:lens});
        return host.canvas.toDataURL();
      };
    },backend);
    const frame = async (bang,depth) => PNG.sync.read(Buffer.from((await page.evaluate(input=>window.picture(input),{bang,depth})).split(',')[1],'base64'));
    const cones=eyeCones(1.7);
    const sight = async (input) => PNG.sync.read(Buffer.from((await page.evaluate(
      input=>window.picture(input),input)).split(',')[1],'base64')).data;
    if (backend !== 'Canvas') {
      // A flat wall in the fog stays equally bright across both layers.
      const wall = await sight({fogWall:true, depth:400, firstPerson:true, cones});
      const line = Array.from({length:57}, (_,i)=>wall[4*(128*48+36+i)]);
      const range = Math.max(...line) - Math.min(...line);
      assert.ok(Math.min(...line)>0 && Math.max(...line)<128, backend+' distant wall receives fog');
      assert.ok(range <= 4, backend+' focus edge changes a uniform wall by '+range);
    }
    const blocked=await sight({occluder:true,firstPerson:true});
    const visible=await sight({occluder:true,firstPerson:true,cones});
    const center=4*(128*48+64);
    console.log(backend,'sees the target behind the post through two eyes');
    assert.ok(blocked[center+2]-blocked[center+1]>90, backend+' post covers the target from the centre');
    assert.ok(visible[center+1]-visible[center+2]>90, backend+' two eyes see the hidden target '+visible.slice(center,center+3));
    assert.deepEqual(await sight({occluder:true,cones}),await sight({occluder:true}),backend+' no eye passes in third person');
    // Check convergence on a striped plane and a downward glance separately.
    const glance = (depth,binocular,projection,pair) => sight({depth,firstPerson:true,binocular,projection,cones:pair});
    // Moving just one eye steers its side more strongly, even with
    // no glasses and a level chin. The fixation remains legible.
    const level=await glance(1.7,null,null,cones);
    for (const side of [-1,1]) {
      const drift=[.021,-.006];
      const moved=await glance(1.7,null,null,eyeCones(1.7,1,side<0?drift:undefined,side>0?drift:undefined));
      let own=0,other=0,core=0;
      for(let x=5;x<123;x++) {
        const i=4*(128*48+x), delta=Math.abs(moved[i]-level[i]);
        if(Math.abs(x-63.5)<6) core+=delta;
        else if((x-63.5)*side>32) own+=delta;
        else if((x-63.5)*side<-32) other+=delta;
      }
      assert.ok(own>200 && own>other*3 && core<own*.28,backend+' side '+side+' differences '+[own,other,core]);
    }
    const reduced = binocularView(-85, 1, 1.7, [1,0,0]);
    const base = await glance(.5), face = await glance(.5, reduced), both = await glance(.5, reduced,null,cones);
    for (const x of [48, 79]) {
      const i = 4*(128*74+x);
      assert.ok(face[i] > face[i+2] + 65, backend+' sees nose at '+x);
    }
    assert.deepEqual(face.subarray(0,4*128*48),base.subarray(0,4*128*48), backend+' face below aim');
    let split = 0;
    for (let y=0; y<48; y++) for (let x=0; x<128; x++) {
      const i = 4*(128*y+x);
      if (Math.abs(both[i]-face[i]) < 16) continue;
      assert.ok(Math.hypot((x-63.5)/64,(y-47.5)/48) > .12, backend+' clear aim '+[x,y,both[i],face[i]]);
      split++;
    }
    assert.ok(split > 1000, backend+' foreground split '+split);
    assert.deepEqual(level,await glance(1.7),backend+' plane of fixation stays single');
    assert.deepEqual(await glance(.5), base, backend+' reset on leaving first person');
    // Change only the nose colour. The red difference isolates the two
    // silhouettes even where a portrait lens compresses the lower face.
    const sx = 1.1, sy = .56;
    const tall = {sx, sy, lens:LOOK_LENS, wide:lensWide(sx, sy, LOOK_LENS)};
    const red = await glance(2, reduced, tall);
    const black = await glance(2, {...reduced, skin:[0,0,0,1]}, tall);
    const rgb = [], gain = backend === 'Canvas' ? .875 : 1;
    for (let y=48; y<96; y+=2) for (let x=0; x<128; x+=3) {
      const qx = ((x+.5)/64-1)/sx, qy = (1-(y+.5)/48)/sy;
      const r = Math.hypot(qx,qy), k = unlens(r, LOOK_LENS)/r;
      const alpha = faceSample(reduced, qx*k, qy*k, rgb);
      const expected = alpha ? alpha * (rgb[0]-rgb[1]) * 255 * gain : 0;
      const p = 4*(128*y+x);
      assert.ok(Math.abs(red[p]-black[p]-expected) < 3, backend+' bent nose at '+[x,y]);
    }
    for (const centerX of [0,1.15]) {
      const centerZ = 6, worldRadius = 2.5;
      for (const surfaceDepth of [0,2,6,15]) {
        const still = await frame([0,0,0,0],surfaceDepth);
        const pulse = await frame([centerX,0,centerZ,worldRadius],surfaceDepth);
        let shell = 0, elsewhere = 0;
        for(let y=0;y<96;y++) for(let x=0;x<128;x++) {
          const i=4*(128*y+x);
          if (Math.abs(still.data[i]-pulse.data[i]) < 15) continue;
          const fx = ((x+.5)/64-1)*surfaceDepth - centerX, fy = (1-(y+.5)/48)*surfaceDepth;
          const distance = Math.hypot(fx,fy,surfaceDepth-centerZ);
          if (Math.abs(distance-worldRadius)<.66) shell++;
          else elsewhere++;
        }
        if (surfaceDepth===6) assert(shell>22 && elsewhere<12,backend+' intersecting surface '+shell+'/'+elsewhere);
        else assert.equal(shell+elsewhere,0,backend+' foreground/sky/distant surface at '+surfaceDepth);
      }
    }
    // A shell in the air pulls the background through it. A surface in
    // front shields the picture. The next frame must clear both sources.
    const blast = async (depth, rocketWaves) => PNG.sync.read(Buffer.from((await page.evaluate(
      args=>window.picture(args), {depth,rocketWaves})).split(',')[1],'base64')).data;
    const one=[-2.5,0,6,1.6,0,0,0,0], two=[...one.slice(0,4),2.5,0,6,1.6];
    for (const depth of [0,2,6,12]) {
      const clear=await blast(depth), left=await blast(depth,one), both=await blast(depth,two);
      let moved=0,second=0;
      for (let i=0;i<clear.length;i+=4) {
        const x=(i/4)%128;
        if (Math.abs(left[i]-clear[i])>12) { assert(x<64,backend+' wave on left'); moved++; }
        if (Math.abs(both[i]-left[i])>12) { assert(x>=64,backend+' wave on right'); second++; }
      }
      if (depth<6) assert.equal(moved+second,0,backend+' wave behind foreground');
      else assert(moved>30 && second>30,backend+' two rocket waves '+moved+'/'+second);
      assert.deepEqual(await blast(depth),clear,backend+' rocket waves cleared');
    }
    // Independent ear levels move their own half of the view. Clearing the source
    // on the following frame must also clear the previous uniform on the GPU.
    const earFrame = async warble => PNG.sync.read(Buffer.from((await page.evaluate(w =>
      window.picture({depth:6,warble:w}), warble)).split(',')[1],'base64'));
    const silent = await earFrame([]);
    const sea = async pulse => PNG.sync.read(Buffer.from((await page.evaluate(pulse =>
      window.picture({depth:6,pulse}),pulse)).split(',')[1],'base64')).data;
    const kick = await sea([1,0]), crack = await sea([0,1]), open = await sea([0,.4]), drop = await sea([-.8,0]);
    for (const [x,y] of [[2,48],[126,48],[64,2],[64,94]]) {
      const i = 4*(128*y+x);
      assert(kick[i]>kick[i+2]+40 && drop[i+2]>drop[i]+40,backend+' edge kicks');
    }
    const mid = 4*(128*48+64), above = 4*(128*31+64);
    for (const pixels of [kick,open,drop])
      assert.deepEqual(pixels.subarray(mid,mid+4),silent.data.subarray(mid,mid+4),backend+' clear centre');
    assert(crack[above]>210 && crack[above+2]<50 && crack[mid+1]>60,backend+' red flash and flatline');
    assert.deepEqual(await sea(null),silent.data,backend+' clear after landing');
    const pulse = await earFrame([chestPulse(1,1)]);
    const centerEnd = 4*128*70;
    assert.deepEqual(pulse.data.subarray(0,centerEnd),silent.data.subarray(0,centerEnd),backend+' clear center');
    assert(!pulse.data.subarray(centerEnd).equals(silent.data.subarray(centerEnd)),backend+' chest pulse');
    for (const side of [-1,1]) {
      const loud = await earFrame([[side*.8,0,.7,1]]);
      let moved=0;
      for (let y=0; y<96; y++) for (let x=0; x<128; x++) {
        const p=4*(y*128+x);
        if (Math.abs(loud.data[p]-silent.data[p])<15) continue;
        assert.equal(Math.sign(x-63.5),side,backend+' opposite ear');
        moved++;
      }
      assert(moved>40,backend+' headphone displacement');
    }
    assert.deepEqual((await earFrame([])).data,silent.data);
    if (backend !== 'Canvas') {
      const spray = PNG.sync.read(Buffer.from((await page.evaluate(async ()=>{
        const {LensWater}=await import('./lens-water.mjs');
        let seed=42;
        const lens=new LensWater(()=> (seed=seed*16807%2147483647)/2147483647);
        lens.aspect=4/3;
        lens.scatter(.25,.3,.19,240,0);
        return window.picture({depth:6,warble:[],spray:lens.draw(.2)});
      })).split(',')[1],'base64'));
      let touched=0;
      for(let y=0;y<96;y++) for(let x=0;x<128;x++) {
        const p=4*(x+y*128);
        if (Math.abs(spray.data[p]-silent.data[p])<5) continue;
        assert.ok(x<64 && y<51,backend+' misplaced spray at '+[x,y]);
        touched++;
      }
      assert.ok(touched>20,backend+' failed to refract spray');
      assert.deepEqual((await earFrame([])).data,silent.data);
      // Identical striped pictures. Change only the distance of one side
      // of the crossing at a time. A flat screen wipe cannot pass this.
      // At mid-dissolve either depth mask can move the dim stripes by
      // more than the 20 levels the difference check below requires.
      const cross = async (sea, sky, still = false, offset = 4, phase = .5) => PNG.sync.read(Buffer.from(
        (await page.evaluate(([sea,sky,still,offset,phase]) => {
          window.picture({depth:sea, saveSea:true});
          return window.picture({depth:sky, crossing:phase, still, offset});
        }, [sea,sky,still,offset,phase])).split(',')[1], 'base64')).data;
      const difference = (a,b) => a.reduce((n,v,i) => n + Number(Math.abs(v-b[i]) > 20), 0);
      // Hold the projection fixed and move the striped mesh through the bend.
      const bent = async (depth,eyeX=0,seaFront=12) => PNG.sync.read(Buffer.from((await page.evaluate(
        input => window.picture(input), {depth,eyeX,seaFront,seaBend:1})).split(',')[1], 'base64')).data;
      for (const depth of [.5,80]) {
        assert.deepEqual(await bent(depth), (await frame(null,depth)).data, backend+' near and far stay fixed');
      }
      const tiles = async seaBend => PNG.sync.read(Buffer.from((await page.evaluate(seaBend =>
        window.picture({depth:12,paving:true,seaFront:23,seaBend}),seaBend)).split(',')[1], 'base64')).data;
      assert(difference(await tiles(.55),await tiles(0))>1000,backend+' loose stones still move behind the wave');
      const bank = await bent(12);
      // With a fixed camera and grey geometry only the passing wave can
      // colour the triangle edges. Both sides of the wave return to grey.
      const lit = data => data.filter((v,i) => i%4===0 && Math.abs(v-data[i+2])>45).length;
      const ahead = await bent(12,0,3), behind = await bent(12,0,27);
      assert(lit(bank) > 100,backend+' lit wire edges: '+lit(bank));
      assert.equal(lit(ahead)+lit(behind),0,backend+' wire follows the wave');
      assert(difference(bank,ahead)>1000,backend+' move the wave through the bank');
      assert(difference(bank, (await frame(null,12)).data) > 1000, backend+' warped geometry');
      assert(difference(bank, await bent(6)) > 1000, backend+' depth-dependent folds');
      // At depth 15 every stripe corner is at least 15 m from centre.
      // A bend that stops at the 14 m coping leaves this entire mesh flat.
      const rim = difference(await bent(15), (await frame(null,15)).data);
      assert(rim > 1000, backend+' fold the outer walkway too: '+rim);
      assert.deepEqual(await bent(12,30), (await frame(null,12)).data, backend+' leave the ocean still at the same depth');
      assert.deepEqual((await earFrame([])).data, silent.data, backend+' release the bend');
      // Aligned stripes must stay put throughout the dissolve, even at different depths.
      const stripes = (await frame(null,60)).data;
      for (const phase of [.1,.34,.55,.8]) {
        const blend = await cross(1,25,false,0,phase);
        assert.equal(difference(stripes,blend),0,backend+' shifted the captured image at '+phase);
      }
      // Fog may darken the stripes. Their edges must stay on the same pixels.
      const wet = PNG.sync.read(Buffer.from((await page.evaluate(() =>
        window.picture({depth:1,water:1,calmSea:true}))).split(',')[1], 'base64')).data;
      assert(wet.some((v,i) => i%4===0 && v < stripes[i]-4),backend+' underwater fog');
      assert.equal(wet.filter((v,i) => i%4===0 && (v>90)!==(stripes[i]>90)).length,0,backend+' underwater wobble');
      const wake = async flow => PNG.sync.read(Buffer.from((await page.evaluate(flow =>
        window.picture({depth:1,water:1,calmSea:true,flow}),flow)).split(',')[1], 'base64')).data;
      const litWater = await wake(.61);
      assert(litWater.filter((v,i) => i%4===2 && v>wet[i]+40).length > 5000,backend+' illuminate dark water');
      assert(difference(litWater,await wake(.72))>800,backend+' bubbles keep moving');
      assert.deepEqual(await wake(2.8),wet,backend+' clear the wake');
      const distant = await cross(60,80);
      assert(difference(distant, await cross(1,80)) > 300, backend+' submerged depth');
      assert(difference(distant, await cross(60,25)) > 300, backend+' incoming depth');
      assert.deepEqual(await cross(1,80,true), await cross(60,25,true), backend+' reduced motion');
      assert.deepEqual((await earFrame([])).data, silent.data, backend+' release the crossing');
      console.log(backend+' responded to both depth masks and cleared the crossing.');
    }
    console.log(backend+' warped only surfaces intersecting the 3D wave at centred and offset views.');
    await page.close();
  }
} finally {
  await browser.close();
  await app.close();
}
