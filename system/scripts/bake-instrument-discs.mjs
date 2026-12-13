// Bake the ensemble's KidLisp poses and four marsh shots into small PNG atlases.
import {readFile} from "node:fs/promises";
import {fileURLToPath} from "node:url";
import sharp from "sharp";
import {Compiler} from "../../kidlisp-wasm/compiler.mjs";
import {discSize, discPoses} from "../public/aesthetic.computer/lib/instrument-disc.mjs";
const dir = new URL("../public/aesthetic.computer/media/slipstream/", import.meta.url);
for (const name of ["drummer","bassist","bells","wren","finch","owl","hatbird","heron","swift","dove","starling","rail","marsh"]) {
  const scenery=name==="marsh", width=scenery?320:discSize, height=discSize, count=scenery?4:discPoses;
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
  await sharp({create:{width:count*width,height,channels:4,background:{r:0,g:0,b:0,alpha:0}}})
    .composite(frames).png({palette:true}).toFile(fileURLToPath(new URL(name+".png",dir)));
}
