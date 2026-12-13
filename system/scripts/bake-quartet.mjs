// Bake the performer, room, PCM cycle trace, phrase envelope and reading head together.
import {mkdir,writeFile} from "node:fs/promises";
import {fileURLToPath} from "node:url";
import {gzipSync} from "node:zlib";
import {createCanvas,loadImage} from "canvas";
import {quartetScore,quartetSolos} from "../public/aesthetic.computer/lib/quartet-score.mjs";
import {renderSlice} from "../public/aesthetic.computer/lib/synth-slices.mjs";
import {paintRibbons,quartetRibbons} from "./quartet-wave.mjs";
import {drawInstrumentArt,drawWaveHead} from "../public/aesthetic.computer/lib/instrument-disc.mjs";
const media=new URL("../public/aesthetic.computer/media/",import.meta.url);
const width=320,height=180,duration=8,rate=48000;
const dir=new URL("silver-room/",media);await mkdir(dir,{recursive:true});
const image=name=>loadImage(fileURLToPath(new URL("slipstream/"+name+".png",media)));
const scenery=await image("recital");
const scores=process.argv.includes("--solos") ? quartetSolos : {...quartetScore,...quartetSolos};
for(const [style,score] of Object.entries(scores)){
  const fps=score.bakedFps || 60,frames=duration*fps;
  const pcm=new Int16Array(duration*rate);
  renderSlice(score,pcm,rate);
  const samples=Float32Array.from(pcm,v=>v/32768);
  const art={...score,style,duration,scenery,discImage:await image(score.figure),waveSamples:samples};
  const canvas=createCanvas(width,height),ctx=canvas.getContext("2d"),geometry=new Float32Array(11);
  ctx.antialias="none"; // Keep the projected traces on the same pixel grid as the portraits.
  const header=Buffer.alloc(12+4*(frames+1)),runs=[],scratch=Buffer.alloc(2+width*height*6);
  header.write("ACF2");[width,height,frames,fps].forEach((v,i)=>header.writeUInt16LE(v,4+i*2));
  let offset=0;
  for(let frame=0;frame<frames;frame++){
    ctx.clearRect(0,0,width,height);
    const t=frame/fps;
    let ribbons;
    drawInstrumentArt(ctx,art,t,width,height,geometry,1,()=>{
      ribbons=quartetRibbons(art,t,width,height,geometry);
      paintRibbons(ctx,ribbons,true);
    });
    paintRibbons(ctx,ribbons,false);
    drawWaveHead(ctx,geometry[4],geometry[5]);
    const rgba=ctx.getImageData(0,0,width,height).data;
    const colors=new Uint32Array(rgba.buffer,rgba.byteOffset,width*height);
    const palette=new Map();
    for(const color of colors)if(!palette.has(color))palette.set(color,palette.size);
    const wide=palette.size>256;
    let written=2;
    scratch.writeUInt16LE(palette.size);
    for(const color of palette.keys()) {
      scratch[written++]=color&255;
      scratch[written++]=(color>>>8)&255;
      scratch[written++]=(color>>>16)&255;
    }
    for(let p=0;p<colors.length;){
      const color=colors[p];let n=1;
      while(n<255 && colors[p+n]===color)n++;
      const index=palette.get(color);
      scratch[written++]=n;
      scratch[written++]=index&255;
      if(wide)scratch[written++]=index>>>8;
      p+=n;
    }
    header.writeUInt32LE(offset,12+frame*4);runs.push(Buffer.from(scratch.subarray(0,written)));offset+=written;
  }
  header.writeUInt32LE(offset,12+frames*4);
  const packed=gzipSync(Buffer.concat([header,...runs]),{level:6});
  await writeFile(new URL(style+".frames.gz",dir),packed);
  console.log(style,packed.length,offset);
}
