import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { execFileSync } from "node:child_process";
import { createCanvas, loadImage } from "canvas";
import { instantiatePiece, renderFrame } from "../../../../../kidlisp-wasm/runtime.mjs";
import { renderBed } from "../../../../../marketing/podcast/bin/jingle.mjs";

const home = path.dirname(fileURLToPath(import.meta.url));
const previous = path.resolve(home, "../book-radio");
const scratch = fs.mkdtempSync(path.join(os.tmpdir(), "foal-field-"));
const w = 960, h = 432, fps = 15, seconds = 24;
const surface = createCanvas(w, h), g = surface.getContext("2d");
const board = createCanvas(w * 2, h * 3), grid = board.getContext("2d");
const field = await loadImage(path.join(home, "field.png"));
const gallop = await loadImage(path.join(home, "gallop.png"));
const studio = await loadImage(path.join(previous, "story-art.png"));
const names = fs.readdirSync(path.join(previous, "media")).filter(n => /^f\d+\.png$/.test(n)).sort();
const roz = await Promise.all(names.map(n => loadImage(path.join(previous, "media", n))));
const voices = JSON.parse(fs.readFileSync(path.join(home, "story.json")));
const crops = [[94,84,515,504],[24,81,668,509],[85,85,552,561]];
const anchors = [[278,355,158,156],[480,355,160,156],[686,355,159,156]];
const variants = await Promise.all(["ribbon","twins","orbit"].map(async name => {
  const src = fs.readFileSync(path.join(home,name+".lisp"),"utf8");
  const {instance} = await instantiatePiece(src);
  const image = createCanvas(96,96), ctx = image.getContext("2d"), pixels = ctx.createImageData(96,96);
  let tick = 0;
  return {image, advance(to) {
    while(tick <= to) {
      pixels.data.set(renderFrame(instance,96,96,tick++));
    }
    ctx.putImageData(pixels,0,0);
  }};
}));
const clamp = value => Math.max(0, Math.min(1, value));
const ease = u => {u=clamp(u); return u*u*(3-2*u);};
function footage(t) { return roz[Math.floor(t*9)%roz.length]; }
function fillArt(image,x=0,y=0,width=w,height=h) {
  const cut=image.height*height/width;
  g.imageSmoothingEnabled=false;
  g.drawImage(image,0,(image.height-cut)/2,image.width,cut,x,y,width,height);
  g.imageSmoothingEnabled=true;
}
function artist(reaction,frame) {
  const cell=studio.width/4;
  g.save();g.scale(432/450,432/450);
  g.drawImage(studio,reaction?cell:0,0,cell-1,studio.height/2-1,0,0,450,450);
  // Preserve Aesel's hoof in front of the projected picture.
  const corners=reaction?[[269,109],[419,93],[381,290],[225,294]]:[[293,120],[424,104],[396,297],[251,301]];
  const mask=reaction?corners:[...corners,[266,246],[280,242],[294,232],[303,214],[305,205],[293,202],[276,206]];
  g.beginPath(); mask.forEach(([x,y],i)=>i?g.lineTo(x,y):g.moveTo(x,y));g.closePath();g.clip();
  g.imageSmoothingEnabled=false;
  for(let j=0;j<36;j++) {
    const p=j/36;
    const [[ax,ay],[bx,by],[cx,cy],[dx,dy]]=corners;
    const x=ax+(dx-ax)*p,y=ay+(dy-ay)*p;
    const right=bx+(cx-bx)*p,top=by+(cy-by)*p;
    g.save();g.transform(right-x,top-y,(dx-ax)/36,(dy-ay)/36,x,y);
    g.drawImage(frame,0,frame.height*p,frame.width,frame.height/36,0,0,1,1.18);g.restore();
  }
  g.restore();
  fillArt(frame,432,0,w-432,h);
}
function foal(x,y,height,pose) {
  const [sx,sy,sw,sh]=crops[pose], width=sw*height/sh;
  g.drawImage(gallop,pose*724+sx,sy,sw,sh,x-width/2,y-height,width,height);
}
function meadow(t) {
  // The empty meadow at the left of the running plate, in two mirrored passes.
  const sw=field.width*0.412,sh=field.height*.49;
  const offset=18+t*29, tile=620;
  g.drawImage(field,0,0,sw,sh,-offset,0,tile,h);
  g.save();g.translate(tile*2-offset,0);g.scale(-1,1);g.drawImage(field,0,0,sw,sh,0,0,tile,h);g.restore();
}
function wall(t) {
  // Fit the entire field, including its edges, into the wide shot.
  const sy=field.height/2+3, sh=field.height-sy;
  const pad=(h-300*w/900)/2;
  g.drawImage(field,0,sy,field.width,20,0,0,w,pad+1);
  g.drawImage(field,0,field.height-20,field.width,20,0,h-pad-1,w,pad+1);
  g.save();g.translate(0,pad);g.scale(w/900,w/900);
  g.drawImage(field,0,sy,field.width,sh,0,0,900,300);
  anchors.forEach(([x,y,cw,ch],i)=>{
    const seen=ease((t-[12.75,14.05,15.35][i])/.48);
    if(!seen)return;
    g.save();g.beginPath();g.rect(x,y-300,cw*seen,ch);g.clip();
    g.imageSmoothingEnabled=false;g.drawImage(variants[i].image,x,y-300,cw,ch);
    g.restore();
  });
  g.restore();
}
function shot(t) {
  const im=footage(t);
  g.fillStyle="#fcf1df";g.fillRect(0,0,w,h);
  if(t<3.5) return artist(false,im);
  if(t<8.55) {
    // Hold on the exact curl the maker likes. One small gesture releases it.
    const chosen=footage(4.7+Math.max(0,t-5.7)*.24);
    if(t<5.6) artist(true,t<4.7?im:chosen);
    else fillArt(chosen);
    if(t>4.35 && t<5.8){
      g.fillStyle=t<5.43?"#463264":"#ffd18b";g.fillRect(464,h-57,156,39);
      g.fillStyle=t<5.43?"#ffc675":"#30233c";g.font="bold 24px Menlo";g.fillText("[Foal F6]",473,h-29);
    }
    if(t>=5.55) {
      const age=t-5.55, emergence=clamp(age/.51);
      const size=(220+22*Math.sin(age*11)*Math.exp(-age*3))*ease(emergence);
      const x=470+(t>7?360*(t-7):0);
      const y=305-Math.sin(emergence*Math.PI)*84-10*Math.abs(Math.sin(age*7));
      foal(x,y,size,t<7?0:Math.floor(age*7)%3);
    }
    return;
  }
  if(t<12.65) {
    const u=(t-8.55)/4.1;
    meadow(t-8.55);
    const phase=(t-8.55)*2.05;
    const height=221-81*u;
    const x=55+880*u;
    const y=389-99*u-18*Math.sin(phase*Math.PI*2);
    g.fillStyle="#78694728";g.beginPath();g.ellipse(x,y+10,height*.45,6,0,0,2*Math.PI);g.fill();
    foal(x,y,height,Math.floor(phase*3)%3);
    return;
  }
  if(t<16.75 || t>=21.75) return wall(t);
  const which=Math.min(2,Math.floor((t-16.75)/1.67));
  fillArt(variants[which].image);
}
function encode(inputs,out,length,args) {
  execFileSync("ac-render",["--remote-only",...Object.entries(inputs).flatMap(([k,v])=>["--input",k+"="+v]),"--output",out,"--duration",String(length),"--",...args],{stdio:"inherit"});
}
try {
  const frames=path.join(scratch,"pictures.mjpg"),bed=path.join(scratch,"music.wav");
  const stream=fs.openSync(frames,"w");
  const keyframes=[27,81,98,161,205,342];
  for(let j=0;j<seconds*fps;j++){
    const t=j/fps;
    if(t>=12.65) variants.forEach(v=>v.advance(48+Math.floor((t-12.65)*25)));
    shot(t);
    const key=keyframes.indexOf(j);
    if(key!==-1)grid.drawImage(surface,(key%2)*w,Math.floor(key/2)*h);
    fs.writeSync(stream,surface.toBuffer("image/jpeg",{quality:.91}));
  }
  fs.closeSync(stream);
  fs.writeFileSync(path.join(home,"board.jpg"),board.toBuffer("image/jpeg",{quality:.91}));
  renderBed(seconds,bed,{kit:"felt"});
  const inputs={frames,bed};voices.forEach((v,i)=>inputs["v"+i]=path.join(home,v.file));
  const instructions=voices.map((v,i)=>`[${2+i}:a]highpass=f=75,adelay=${Math.round(v.at*1000)}:all=1[v${i}]`);
  instructions.push("[1:a]volume=0.20,afade=t=in:d=0.25,afade=t=out:st=22.8:d=1.2[m]",
    "sine=frequency=660:duration=0.18,afade=t=out:st=0:d=0.18,volume=0.48,adelay=5550:all=1[pop]",
    "[m][pop]"+voices.map((_,i)=>"[v"+i+"]").join("")+`amix=inputs=${voices.length+2}:normalize=0,alimiter=limit=0.94[a]`);
  encode(inputs,path.join(home,"out-in-the-field.mp4"),seconds,["-f","mjpeg","-framerate",String(fps),"-i","@input:frames","-i","@input:bed",
    ...voices.flatMap((_,i)=>["-i","@input:v"+i]),"-filter_complex",instructions.join(";"),"-map","0:v","-map","[a]","-c:v","libx264","-preset","veryfast","-crf","17","-pix_fmt","yuv420p","-c:a","aac","-b:a","160k","-t",String(seconds),"-movflags","+faststart","@output"]);
}finally{fs.rmSync(scratch,{recursive:true,force:true});}
