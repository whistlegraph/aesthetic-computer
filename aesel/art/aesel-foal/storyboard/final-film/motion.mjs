import fs from 'node:fs';
import path from 'node:path';
import {fileURLToPath} from 'node:url';
import {createCanvas,loadImage} from 'canvas';
import {generateSeedance25ReferenceShot} from '../../../../../pop/lib/fal.mjs';

const dir=path.dirname(fileURLToPath(import.meta.url));
async function crop(source,name,x,y,w,h){
  const img=await loadImage(path.join(dir,source));
  const canvas=createCanvas(w,h);
  canvas.getContext('2d').drawImage(img,x,y,w,h,0,0,w,h);
  const file=path.join(dir,'refs',name+'.png');
  fs.writeFileSync(file,canvas.toBuffer());
  return file;
}
const meadow=await crop('../field/field.png','meadow',370,3,1152,506);
const easel=await crop('../field/field.png','working',0,519,500,496);
const motifs={
  print:'An indigo relief-printed radish comet with a coral tail is on the studio easel. A little fleck of printing ink leaps off the work and becomes the foal. In the meadow the foal pulls a print on the grass, with another color.',
  kidlisp:'A pulsing spiral drawn in pink and cyan light spins on the canvas. A tiny ribbon of light leaps off the work and becomes the foal. Follow the foal at grass height in a tracking shot, sweeping through a spiral of grass. At the outdoor easel it turns one spiral into two.',
  hum:'Two soft wooden knocks and one ringing bell are the piece. Close up on a hoof striking a small wooden block. The block vibrates and a spark becomes the foal. Follow its hooves moving across the threshold, across clover, then discovering a little bell to tap out in the field.'
};
const base='Create a fully animated 12 second widescreen hand-painted short. A gentle funny pencil-and-gouache animation on warm paper, with confident silhouettes and visible paper tooth. Use [Image1] for adult character, glasses, bandana, and the studio. [Image2] shows the baby donkey and field, [Image3] shows the same baby working. Stage an actual scene with expressive physical acting, body weight, motion through space, and camera following the character. 0-3s the adult artist finishes a work at the easel and smiles at it. 3-5s a single small lavender donkey foal with a pink bow magically springs out of the artwork, lands on four hooves and turns towards the sunny open door. 5-8s the foal gallops rightward out into the green field; wide tracking shot with ears and mane bouncing. 8-12s settle at an outdoor art station where the foal uses its hoof to make something new, looks up pleased. Adult stays in the studio. Only one foal. Keep the little donkey expressive and anatomically coherent. Occupy the whole screen throughout, no inset images, typography, lettering or panel borders.';
const jobs=await Promise.allSettled(Object.entries(motifs).map(async ([name,motif])=>{
  const artist=await crop('../mime-studies/'+name+'/aesel-frame.jpg',name,30,160,360,360);
  const outPath=path.join(dir,name+'-motion.mp4');
  if(fs.existsSync(outPath))return;
  const prompt=base+' '+motif;
  fs.writeFileSync(path.join(dir,name+'-prompt.txt'),prompt+'\n');
  const result=await generateSeedance25ReferenceShot({images:[artist,meadow,easel],prompt,duration:'12',ratio:'16:9',resolution:'720p',audio:false,outPath,label:name,log:line=>console.log(name,String(line).replace(/https?:\/\/\S+/g,'[url]').slice(0,200))});
  fs.writeFileSync(path.join(dir,name+'-motion.json'),JSON.stringify({model:'bytedance/seedance-2.5/reference-to-video',...result},null,2));
  if(!result.ok)throw Error(result.error);
}));
for(const job of jobs)if(job.status==='rejected'){console.log(String(job.reason).slice(0,180));process.exitCode=1;}
