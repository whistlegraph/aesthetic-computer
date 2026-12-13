// Bake the ensemble's KidLisp poses and four-shot landscapes into small PNG atlases.
import {readFile} from "node:fs/promises";
import {fileURLToPath} from "node:url";
import sharp from "sharp";
import {Compiler} from "../../kidlisp-wasm/compiler.mjs";
import {discSize, discPoses} from "../public/aesthetic.computer/lib/instrument-disc.mjs";
const dir = new URL("../public/aesthetic.computer/media/slipstream/", import.meta.url);
const landscapes=new Set(["marsh","harbor","skyline","bandstand","recital"]);
const birds = {wren:[0,0], finch:[0,0], owl:[4,12], hatbird:[11,-12], heron:[0,0],
  swift:[0,0], dove:[0,0], starling:[0,0], rail:[0,2]};
async function bakeFrames(name,width,count) {
  const height=discSize, scenery=landscapes.has(name);
  const source = await readFile(new URL(name+".lisp", dir), "utf8");
  const {instance} = await WebAssembly.instantiate(new Compiler().compile(source), {math:Math});
  const frames = [];
  for (let pose=0; pose<count; pose++) {
    instance.exports.paint(width,height,pose);
    const input=Buffer.from(new Uint8Array(instance.exports.memory.buffer,0,width*height*4));
    if (!scenery) for (let i=0;i<input.length;i+=4) {
      if(input[i]===255 && input[i+1]===0 && input[i+2]===255) input[i+3]=0;
    }
    frames.push({input,raw:{width,height,channels:4},left:pose*width,top:0});
  }
  return frames;
}
const legs = await bakeFrames("stride",discSize,discPoses);
for (const name of ["drummer","bassist","bells","tug","buoy","horn","vent","subway","station","mina","remy","ada","june","ruth","bea",...Object.keys(birds),...landscapes]) {
  const width=landscapes.has(name)?320:discSize, count=landscapes.has(name)?4:discPoses;
  const frames=await bakeFrames(name,width,count);
  if (birds[name]) {
    const [dx,dy]=birds[name];
    for (const leg of legs) {
      // Keep the two layers independently addressable by note and by footstep.
      const crop={left:36,top:92,width:80,height:47};
      const input=await sharp(leg.input,{raw:leg.raw}).extract(crop).png().toBuffer();
      frames.push({input,left:leg.left+crop.left+dx,top:discSize+crop.top+dy});
    }
  }
  const height=birds[name]?2*discSize:discSize;
  await sharp({create:{width:count*width,height,channels:4,background:{r:0,g:0,b:0,alpha:0}}})
    .composite(frames).png({palette:true}).toFile(fileURLToPath(new URL(name+".png",dir)));
}
