import test from "node:test";
import assert from "node:assert/strict";
import {readFile} from "node:fs/promises";
import {gunzipSync} from "node:zlib";
import {fileURLToPath} from "node:url";
import {createCanvas,loadImage} from "canvas";
import {projectRibbon,quartetRibbons,paintRibbons} from "../scripts/quartet-wave.mjs";
import {drawInstrumentArt,drawWaveHead,portraitAperture} from "../public/aesthetic.computer/lib/instrument-disc.mjs";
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
    drawInstrumentArt(ctx,art,t,width,height,g,1,()=>{
      ribbons=quartetRibbons(art,t,width,height,g);
      if(layered)paintRibbons(ctx,ribbons,true);
    });
    if(!layered)paintRibbons(ctx,ribbons,true);
    if(front)paintRibbons(ctx,ribbons,false);
    drawWaveHead(ctx,g[4],g[5]);
    const throat=4*(Math.floor(g[5])*width+Math.floor(g[4]));
    assert.deepEqual(Array.from(baked.subarray(throat,throat+3)),[255,0,0]);
    return ctx.getImageData(0,0,width,height).data;
  }
  assert.deepEqual(compose(true,true),baked);
  const changedPixels=other=>other.reduce((n,v,i)=>n+(i%4===0 && v!==baked[i]),0);
  assert.ok(changedPixels(compose(false,true))>40,"the portrait actually hides the far part");
  assert.ok(changedPixels(compose(true,false))>40,"the near part stays visible");
});
