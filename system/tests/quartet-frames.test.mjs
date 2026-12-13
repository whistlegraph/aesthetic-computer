import {drawThroatHead} from "../scripts/vocal-puppet.mjs";
import test from "node:test";
import assert from "node:assert/strict";
import {readFile} from "node:fs/promises";
import {gunzipSync} from "node:zlib";
import {fileURLToPath} from "node:url";
import {createCanvas,loadImage} from "canvas";
import {projectRibbon,quartetRibbons,paintRibbons,paintQuartetPortrait} from "../scripts/quartet-wave.mjs";
import {portraitAperture} from "../public/aesthetic.computer/lib/instrument-disc.mjs";
import {openBakedTape} from "../public/aesthetic.computer/lib/baked-tape.mjs";
import {sliceScore,renderSlice} from "../public/aesthetic.computer/lib/synth-slices.mjs";

test("each projected ribbon turns behind and in front of the singer while staying pinned to the throat",()=>{
  for(const t of [0,2,4,6])for(const seat of [0,1,2,3])for(const incoming of [true,false]){
    const path=projectRibbon(320,180,156,96,t,seat,incoming);
    assert.deepEqual([path[0].x,path[0].y,path[0].u],[156,96,0]);
    assert.equal(path.at(-1).u,1);
    assert.ok(path.some(p=>p.z>.1) && path.some(p=>p.z<-.09));
    assert.ok(path.some(p=>p.ny<-.4) && path.some(p=>p.ny>.4));
    for(const [i,p] of path.entries()){
      assert.ok(p.x>=0 && p.x<320 && p.y>=0 && p.y<180);
      if(i)assert.ok(p.u>path[i-1].u);
    }
  }
});

test("Ada's finished frame occludes the far wave, retains the near wave and opens her mouth to her PCM",async()=>{
  const media=new URL("../public/aesthetic.computer/media/",import.meta.url);
  const style="adaair", score=sliceScore[style],t=2.25, width=320,height=180;
  const pcm=new Int16Array(8*48000);
  renderSlice(score,pcm,48000);
  const image=name=>loadImage(fileURLToPath(new URL("slipstream/"+name+".png",media)));
  const art={...score,style,duration:8,waveSamples:Float32Array.from(pcm,v=>v/32768),
    scenery:await image("recital"),discImage:await image("ada")};
  assert.equal(portraitAperture(art,.5),0);
  assert.ok(portraitAperture(art,t)>=4);
  const raw=gunzipSync(await readFile(new URL("silver-room/adaair.frames.gz",media)));
  const clip=openBakedTape(raw.buffer.slice(raw.byteOffset,raw.byteOffset+raw.byteLength));
  const baked=new Uint8ClampedArray(width*height*4);
  clip.decode(clip.indexAt(t),baked);
  function compose(layered,front) {
    const ctx=createCanvas(width,height).getContext("2d"),g=new Float32Array(11);
    ctx.antialias="none";
    let ribbons;
    paintQuartetPortrait(ctx,art,t,width,height,g,()=>{
      ribbons=quartetRibbons(art,t,width,height,g);
      if(layered)paintRibbons(ctx,ribbons,true);
    });
    if(!layered)paintRibbons(ctx,ribbons,true);
    if(front)paintRibbons(ctx,ribbons,false);
    drawThroatHead(ctx,g[4],g[5]);
    const throat=4*(Math.floor(g[5])*width+Math.floor(g[4]));
    assert.deepEqual(Array.from(baked.subarray(throat,throat+3)),[255,0,0]);
    return ctx.getImageData(0,0,width,height).data;
  }
  assert.deepEqual(compose(true,true),baked);
  const changedPixels=other=>other.reduce((n,v,i)=>n+(i%4===0 && v!==baked[i]),0);
  assert.ok(changedPixels(compose(false,true))>40,"the portrait actually hides the far part");
  assert.ok(changedPixels(compose(true,false))>40,"the near part stays visible");
});

test("each solo has 1,152 independent frames, including intermediate exposures and native GPU channel order",async()=>{
  const root=new URL("../public/aesthetic.computer/",import.meta.url);
  const {bags}=JSON.parse(await readFile(new URL("bags.json",root)));
  assert.equal(bags.solos.items.length,4);
  for(const {code,type} of bags.solos.items) {
    const [,style]=code.split("-");
    assert.equal(type,"tape");
    assert.equal(code,"s-"+style+"-8-144");
    assert.equal(sliceScore[style].bakedFps,144);
    const raw=gunzipSync(await readFile(new URL("media/silver-room/"+style+".frames.gz",root)));
    const clip=openBakedTape(raw.buffer.slice(raw.byteOffset,raw.byteOffset+raw.byteLength));
    assert.equal(clip.fps,144);
    assert.equal(clip.frames,8*144);
    const one=new Uint8Array(4*clip.width*clip.height),two=one.slice();
    clip.decode(300,one);
    clip.decode(301,two);
    assert.notDeepEqual(two,one);
    clip.decode(300,two,true);
    for(let i=0;i<one.length;i+=4) {
      assert.equal(two[i],one[i+2]);
      assert.equal(two[i+1],one[i+1]);
      assert.equal(two[i+2],one[i]);
      assert.equal(two[i+3],255);
    }
  }
});

test("the puppet bends at the throat and collar while the hem stays planted",async()=>{
  const {vocalMotion,puppetPoint}=await import("../scripts/vocal-puppet.mjs");
  const score=sliceScore.adaair, pcm=new Int16Array(48000*8);
  renderSlice(score,pcm,48000);
  const take={...score,duration:8,waveSamples:Float32Array.from(pcm,v=>v/32768)};
  const quiet=vocalMotion(take,.5), sung=vocalMotion(take,2.25),g=[0,0,160,160];
  assert.equal(quiet.strength,0);
  assert.ok(sung.strength>.4);
  assert.deepEqual(puppetPoint(80,159,g,sung),puppetPoint(80,159,g,quiet));
  assert.ok(puppetPoint(84,84,g,quiet)[1]-puppetPoint(84,84,g,sung)[1]>1);
  assert.ok(puppetPoint(103,104,g,sung)[0]>puppetPoint(103,104,g,quiet)[0]);
});

test("each strand spreads only a few real cycles across its full projected length",()=>{
  const hz=48000, duration=1, frequency=440;
  const pcm=Float32Array.from({length:hz},(_,i)=>.4*Math.sin(2*Math.PI*frequency*i/hz));
  const score={duration,voice:1,notes:[69],stepRate:1,waveSamples:pcm},g=[0,0,320,180,156,90];
  const zero={...score,waveSamples:new Float32Array(hz)};
  const sung=quartetRibbons(score,.5,320,180,g),rest=quartetRibbons(zero,.5,320,180,g);
  assert.equal(sung.length,6);
  for(const [k,ribbon] of sung.entries()){
    const path=projectRibbon(320,180,156,90,.5,0,ribbon.incoming);
    let last=0,crossings=0;
    for(const [i,p] of ribbon.points.entries()){
      const silent=rest[k].points[i],normal=path[i];
      const v=(p.x-silent.x)*normal.nx+(p.y-silent.y)*normal.ny;
      if(Math.abs(v)<.005)continue;
      if(last && Math.sign(v)!==last)crossings++;
      last=Math.sign(v);
    }
    assert.ok(crossings>=6 && crossings<=11, "zero crossings per strand: "+crossings);
  }
});
