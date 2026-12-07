import fs from 'node:fs';
import path from 'node:path';
import {fileURLToPath} from 'node:url';
import {execFileSync} from 'node:child_process';
import {createHash} from 'node:crypto';
import {createCanvas,loadImage} from 'canvas';
import {instantiatePiece,renderFrame} from '../../../../../kidlisp-wasm/runtime.mjs';

const base=path.dirname(fileURLToPath(import.meta.url));
const source=path.join(base,'../mime-studies');
const temp='/tmp/aesel-field-film';
fs.mkdirSync(temp,{recursive:true});
const chapters=JSON.parse(fs.readFileSync(path.join(source,'runs.json')));
const W=1280,H=720,FPS=24;
const canvas=createCanvas(W,H),ctx=canvas.getContext('2d');
const paper='#fff2d9',ink='#241a2a';
function label(text,x,y,size=28){
  ctx.font='bold '+size+'px Menlo';
  ctx.fillStyle=ink;
  ctx.fillRect(x,y,ctx.measureText(text).width+32,size+22);
  ctx.fillStyle=paper;
  ctx.fillText(text,x+16,y+size+4);
}

async function media(item,mime) {
  const file=path.join(source,item.file),bytes=fs.readFileSync(file);
  if(createHash('sha256').update(bytes).digest('hex')!==item.sha256)throw Error('Source hash mismatch for '+file);
  if(mime==='image/svg+xml'){
    const img=await loadImage(execFileSync('rsvg-convert',['-w','790','-h','790','-a',file],{maxBuffer:16<<20}));
    return ()=>img;
  }
  if(mime==='text/x-lisp'){
    const {instance}=await instantiatePiece(bytes.toString());
    const c=createCanvas(192,192),g=c.getContext('2d'),pixels=g.createImageData(192,192);
    let frame=-1;
    return t=>{
      const target=20+Math.floor(t*24);
      while(frame<target)pixels.data.set(renderFrame(instance,192,192,++frame));
      g.putImageData(pixels,0,0);
      return c;
    };
  }
  const rate=bytes.readUInt32LE(24),start=bytes.indexOf(Buffer.from('data'))+8;
  if(start<12||bytes.readUInt16LE(22)!==1||bytes.readUInt16LE(34)!==16)throw Error('Expected mono PCM16');
  const n=bytes.readUInt32LE(start-4)/2;
  const c=createCanvas(1120,440),g=c.getContext('2d'),bars=500;
  const peaks=Array.from({length:bars},(_,i)=>{
    let lo=0,hi=0;
    for(let j=Math.floor(i*n/bars);j<Math.floor((i+1)*n/bars);j++){
      const s=bytes.readInt16LE(start+j*2)/32768;
      lo=Math.min(lo,s);hi=Math.max(hi,s);
    }
    return [lo,hi];
  });
  return t=>{
    g.fillStyle='#232837';g.fillRect(0,0,c.width,c.height);
    g.fillStyle='#59606b';g.fillRect(18,220,1084,1);
    const progress=t*rate/n;
    for(const [i,[lo,hi]] of peaks.entries()){
      g.fillStyle=i/bars<progress?'#f4bb81':'#c6dfdf';
      g.fillRect(18+i*1084/bars,220-hi*235,1.8,Math.max(1,(hi-lo)*235));
    }
    if(progress>=0&&progress<=1){g.fillStyle='#fff4cd';g.fillRect(17+1084*progress,52,2,337);}
    return c;
  };
}
const clear=()=>ctx.clearRect(0,0,W,H);
const encode=()=>canvas.toBuffer('image/png',{compressionLevel:1});
clear();
const transparent=encode();
for(const [chapterIndex,ch] of chapters.entries()){
  const name=ch.chapter.split('/')[0];
  if(process.argv[2]&&process.argv[2]!==name)continue;
  const renders=await Promise.all(ch.files.map(f=>media(f,ch.mime)));
  const fd=fs.openSync(path.join(temp,name+'.pngs'),'w');
  const stamps=[3.1,9.95,13.22],starts=[2.12,9.92,13.17],ends=[4.54,11.92,15.42];
  const palette=['#2b132f','#28173c','#232837'][chapterIndex];
  const stillCache=new Map();
  for(let j=0;j<18*FPS;j++){
    const t=j/FPS;
    const index=starts.findIndex((s,i)=>t>=s&&t<ends[i]);
    const button=t>=4.54&&t<5.84;
    if(index<0&&!button){
      if(name==='kidlisp'&&t>=15.42){
        clear();
        const art=renders[2](t-starts[2]);
        ctx.save();
        ctx.imageSmoothingEnabled=false;
        ctx.globalAlpha=Math.min(.9,(t-15.42)*4);
        ctx.drawImage(art,985,175,288,288);
        ctx.restore();
        fs.writeSync(fd,encode());
      }else if(name==='print'&&((t>=11.92&&t<13.17)||t>=15.42)){
        clear();
        ctx.save();ctx.scale(W/448,H/252);
        function printOnPaper(img,tl,tr,br,bl){
          for(let row=0;row<40;row++){
            const f=row/40,x=tl[0]+(bl[0]-tl[0])*f,y=tl[1]+(bl[1]-tl[1])*f;
            ctx.save();
            ctx.transform(tr[0]+(br[0]-tr[0])*f-x,tr[1]+(br[1]-tr[1])*f-y,(bl[0]-tl[0])/40,(bl[1]-tl[1])/40,x,y);
            ctx.drawImage(img,0,img.height*f,img.width,img.height/40,0,0,1,1.18);
            ctx.restore();
          }
        }
        printOnPaper(renders[1](0),[298,57],[368,56],[355,138],[283,136]);
        if(t>=15.42)printOnPaper(renders[2](0),[203,194],[262,194],[233,215],[164,215]);
        ctx.restore();fs.writeSync(fd,encode());
      }else fs.writeSync(fd,transparent);
      continue;
    }
    clear();
    if(index>=0){
      if(ch.mime==='image/svg+xml'&&stillCache.has(index)){fs.writeSync(fd,stillCache.get(index));continue;}
      ctx.fillStyle=palette;ctx.fillRect(0,0,W,H);
      const art=renders[index](ch.mime==='audio/wav'?t-stamps[index]:t-starts[index]);
      ctx.imageSmoothingEnabled=ch.mime!=='text/x-lisp';
      if(ch.mime==='audio/wav'){
        ctx.drawImage(art,80,130);
      }else{
        // Use the artwork's edge colors to extend its square into a widescreen matte.
        const back=createCanvas(2,2),b=back.getContext('2d');
        b.drawImage(art,0,0,2,2);
        ctx.save();ctx.globalAlpha=.48;ctx.imageSmoothingEnabled=true;ctx.drawImage(back,0,0,W,H);ctx.restore();
        ctx.drawImage(art,280,0,720,720);
      }
      label(index?'Foal '+index:'Aesel',32,35,45);
      if(index===0)label(ch.mime,32,111,36);
    }else{
      const clicked=t>=5.69;
      const height=79;
      ctx.fillStyle='#241a2af5';ctx.fillRect(0,H-height,W,height);
      ctx.font='bold 32px Menlo';ctx.fillStyle=clicked?'#fed47e':'#eee0ed';
      ctx.fillRect(31,H-66,218,52);
      ctx.fillStyle=ink;ctx.fillText('[Foal F6]',49,H-29);
      ctx.font='24px Menlo';ctx.fillStyle='#f5e6d5';ctx.fillText(ch.files[0].file.split('/').at(-1),278,H-31);
      const p=Math.min(1,(t-4.7)/.88),u=Math.max(0,p);
      const x=143+210*(1-u)*(1-u),y=H-44-102*(1-u)*(1-u);
      ctx.save();ctx.translate(x,y);ctx.beginPath();ctx.moveTo(0,0);ctx.lineTo(6,29);ctx.lineTo(13,22);ctx.lineTo(20,34);ctx.lineTo(26,30);ctx.lineTo(19,18);ctx.lineTo(30,15);ctx.closePath();
      ctx.fillStyle='white';ctx.strokeStyle=ink;ctx.lineWidth=3;ctx.fill();ctx.stroke();ctx.restore();
    }
    const frame=encode();
    if(index>=0&&ch.mime==='image/svg+xml')stillCache.set(index,frame);
    fs.writeSync(fd,frame);
  }
  fs.closeSync(fd);
  console.log(name+' inserts ready');
}
