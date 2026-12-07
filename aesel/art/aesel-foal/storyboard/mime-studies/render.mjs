import fs from 'node:fs';
import path from 'node:path';
import os from 'node:os';
import {fileURLToPath} from 'node:url';
import {execFileSync} from 'node:child_process';
import {createHash} from 'node:crypto';
import {createCanvas, loadImage} from 'canvas';
import {instantiatePiece,renderFrame} from '../../../../../kidlisp-wasm/runtime.mjs';
import {renderBed} from '../../../../../marketing/podcast/bin/jingle.mjs';

const dir = path.dirname(fileURLToPath(import.meta.url));
const tmp = fs.mkdtempSync(path.join(os.tmpdir(),'foal-mimes-'));
const stillsOnly=process.argv.includes('--stills-only');
const w=960, h=540, fps=15, length=18;
const surface=createCanvas(w,h), g=surface.getContext('2d');
const gallery=createCanvas(1440,1008), proof=gallery.getContext('2d');
const field=await loadImage(path.join(dir,'../field/field.png'));
const runner=await loadImage(path.join(dir,'../field/gallop.png'));
const studio=await loadImage(path.join(dir,'../book-radio/story-art.png'));
const ink='#2b1730',paper='#fcf1e0', accent='#94414d';
const chapters=[
  {folder:'print', thing:'a sticker', title:'Sticker', colors:['#f65543','#fff4ae','#aedb81']},
  {folder:'kidlisp', thing:'an animation', title:'KidLisp animation', colors:['#b175ff','#24215f','#85e7ff']},
  {folder:'hum', thing:'a sound effect', title:'Hoof chime', colors:['#f28f64','#34354f','#a2d9ce']},
];
function type(ctx,s,x,y,font,color){ctx.font=font;ctx.fillStyle=color;ctx.fillText(s,x,y);}
function rect(ctx,x,y,width,height,color){ctx.fillStyle=color;ctx.fillRect(x,y,width,height);}
function bounded(u){return Math.min(1,Math.max(0,u));}
function ease(u){u=bounded(u);return u*u*(3-2*u);}
const hash=bytes=>createHash('sha256').update(bytes).digest('hex');

async function visual(file,mime,palette) {
  const bytes=fs.readFileSync(file);
  if(mime==='image/svg+xml'){
    const png=execFileSync('rsvg-convert',['-w','640','-h','640','-a',file],{maxBuffer:8<<20});
    const image=await loadImage(png);
    return {frame:()=>image};
  }
  if(mime==='text/x-lisp'){
    const {instance}=await instantiatePiece(bytes.toString());
    const cell=createCanvas(128,128),c=cell.getContext('2d'),pixels=c.createImageData(128,128);
    let done=-1;
    return {frame(t){const end=26+Math.floor(t*17);
      while(done<end)pixels.data.set(renderFrame(instance,128,128,++done));
      c.putImageData(pixels,0,0);return cell;}};
  }
  // The actual mono PCM drives the picture. Each column shows its peak and RMS.
  if(bytes.toString('ascii',0,4)!=='RIFF'||bytes.readUInt16LE(22)!==1||bytes.readUInt16LE(34)!==16)throw Error('Expected mono PCM16');
  const samples=(bytes.length-44)/2, bins=160;
  const rate=bytes.readUInt32LE(24),duration=samples/rate;
  const envelope=Array.from({length:bins},(_,i)=>{
    let peak=0,power=0;const start=Math.floor(i*samples/bins),end=Math.floor((i+1)*samples/bins);
    for(let j=start;j<end;j++){const a=bytes.readInt16LE(44+j*2)/32768;peak=Math.max(peak,Math.abs(a));power+=a*a;}
    return [peak,Math.sqrt(power/(end-start))];
  });
  const cell=createCanvas(512,512),c=cell.getContext('2d');
  return {frame(t,playhead){rect(c,0,0,512,512,palette[1]);
    rect(c,20,255,472,2,'#827b80');
    envelope.forEach(([peak,rms],i)=>{const x=20+i*472/bins,amp=Math.min(197,peak*242);
      rect(c,x,256-amp,2.5,Math.max(2,amp*2),palette[0]);rect(c,x,256-rms*190,2,Math.max(2,rms*380),palette[2]);});
    if(playhead>=0&&playhead<=duration)rect(c,18+472*playhead/duration,94,3,324,'#fff5dc');
    return cell;}};
}
function art(ctx,img,x,y,size,mime){
  ctx.save();ctx.imageSmoothingEnabled=mime!=='text/x-lisp';
  const scale=Math.min(size/img.width,size/img.height);
  const dw=img.width*scale,dh=img.height*scale;ctx.drawImage(img,x+(size-dw)/2,y+(size-dh)/2,dw,dh);ctx.restore();
}
function studioShot(reaction,seed,mime){
  const q=reaction?[[269,109],[419,93],[381,290],[225,294]]:[[293,120],[424,104],[396,297],[251,301]];
  const mask=reaction?q:[...q,[266,246],[280,242],[294,232],[303,214],[305,205],[293,202],[276,206]];
  g.save();g.translate(30,160);g.scale(.80,.80);
  g.drawImage(studio,reaction?studio.width/4:0,0,studio.width/4-1,studio.height/2-1,0,0,450,450);
  g.beginPath();mask.forEach(([x,y],i)=>i?g.lineTo(x,y):g.moveTo(x,y));g.closePath();g.clip();
  g.imageSmoothingEnabled=mime!=='text/x-lisp';
  const [[ax,ay],[bx,by],[cx,cy],[dx,dy]]=q;
  for(let j=0;j<32;j++){
    const p=j/32,x=ax+(dx-ax)*p,y=ay+(dy-ay)*p;
    g.save();g.transform(bx+(cx-bx)*p-x,by+(cy-by)*p-y,(dx-ax)/32,(dy-ay)/32,x,y);
    g.drawImage(seed,0,seed.height*p,seed.width,seed.height/32,0,0,1,1.16);g.restore();
  }g.restore();
}
function foal(x,base,size,pose) {
  const crops=[[94,84,515,504],[24,81,668,509],[85,85,552,561]];
  const [sx,sy,sw,sh]=crops[pose],width=sw*size/sh;
  g.drawImage(runner,pose*724+sx,sy,sw,sh,x-width/2,base-size,width,size);
}
function meadow(t) {
  const sw=field.width*.40,sh=field.height*.49,tile=728,offset=40+t*60;
  g.drawImage(field,0,0,sw,sh,-offset,0,tile,h);
  g.save();g.translate(2*tile-offset,0);g.scale(-1,1);g.drawImage(field,0,0,sw,sh,0,0,tile,h);g.restore();
}
function fieldWork(ctx,imgs,t,mime){
  const sy=field.height/2+3;
  ctx.drawImage(field,0,sy,field.width,field.height-sy,0,0,900,300);
  // The near easel is behind the hoof. Replace its painted placeholder, too.
  ctx.save();ctx.beginPath();
  [[157,64],[228,62],[218,163],[145,160],[151,146],[163,135],[177,134],[187,121],[187,113],[180,111],[168,124],[155,128],[159,115],[151,104]].forEach(([x,y],i)=>i?ctx.lineTo(x,y):ctx.moveTo(x,y));
  ctx.closePath();ctx.clip();ctx.imageSmoothingEnabled=mime!=='text/x-lisp';
  ctx.drawImage(t<13.17?imgs[1]:imgs[2],144,62,86,104);ctx.restore();
  for(const [i,x] of [278,480,686].entries()){
    const amount=i===0?1:ease((t-[0,9.88,13.17][i])/.28);
    ctx.save();ctx.beginPath();ctx.rect(x,55,158*amount,157);ctx.clip();
    art(ctx,imgs[i],x,55,158,mime);ctx.restore();
  }
}
function actionButton(active){
  rect(g,244,470,152,42,active?'#fed783':'#4d3b64');
  type(g,'[Foal F6]',254,499,'bold 24px Menlo',active?ink:'#fce4ae');
}
function draw(ch,t,imgs){
  const {mime,title,thing}=ch;const [seed,first,second]=imgs;
  rect(g,0,0,w,h,paper);
  if(t<6.75){
    type(g,'Aesel is making',32,62,'38px Georgia',ink);
    g.font='bold 57px Georgia';
    const size=Math.min(57,Math.floor(57*371/g.measureText(thing+'.').width));
    type(g,thing+'.',30,119,'bold '+size+'px Georgia',ink);
    type(g,mime,34,154,'bold 23px Menlo',accent);
    studioShot(t>4.1,seed,mime);
    art(g,seed,425,16,510,mime);
    if(t>4.7&&t<5.95)actionButton(t>=5.72);
    if(t>=5.81){const age=t-5.81,scale=ease(age/.25);foal(684+90*age,350-64*Math.sin(age*3.14),206*scale,0);}
  } else if(t<9.88){
    const age=t-6.75,u=age/(9.88-6.75);
    meadow(age);const x=84+795*u,y=478-117*u-11*Math.sin(age*17.5);
    g.fillStyle='#6c54352b';g.beginPath();g.ellipse(x,y+4,62-21*u,7,0,0,Math.PI*2);g.fill();
    foal(x,y,240-94*u,Math.floor(age*8.1)%3);
  } else {
    if(t<11.1||t>=16.1){
      const top=87;
      type(g,title,24,49,'bold 37px Georgia',ink);
      type(g,mime,Math.max(360,w-268),48,'bold 23px Menlo',accent);
      g.save();g.translate(0,top);g.scale(w/900,w/900);fieldWork(g,imgs,t,mime);g.restore();
      const heads=[['Aesel',303],['Foal 01',517],['Foal 02',742]];
      heads.forEach(([name,x],i)=>{if(i!==2||t>=13.17)type(g,name,x,455,'bold 24px Menlo',ink);});
    } else {
      const index=t<13.17?1:2;
      type(g,title,32,124,'bold 37px Georgia',ink);
      type(g,mime,33,164,'23px Menlo',accent);
      type(g,'Foal 0'+index,32,248,'bold 31px Menlo',ink);
      g.save();g.translate(24,286);g.scale(.75,.75);
      g.beginPath();g.rect(0,0,245,300);g.clip();fieldWork(g,imgs,t,mime);g.restore();
      art(g,imgs[index],425,16,510,mime);
    }
  }
}
function encode(inputs,output,duration,args){
  execFileSync('ac-render',['--remote-only',...Object.entries(inputs).flatMap(([k,v])=>['--input',k+'='+v]),'--output',output,'--duration',String(duration),'--',...args],{stdio:'inherit'});
}
try{
  const foley=path.join(tmp,'foley.wav'),bed=path.join(tmp,'bed.wav');
  if(!stillsOnly){execFileSync('python3',[path.join(dir,'foley.py'),foley]);renderBed(length,bed,{kit:'felt'});}
  const records=[];
  for(const [row,ch] of chapters.entries()){
    const folder=path.join(dir,ch.folder);
    const lineage=JSON.parse(fs.readFileSync(path.join(folder,'lineage.json')));ch.mime=lineage.mime;
    const files=[lineage.seed,...lineage.variations].map(f=>path.join(folder,f));
    const visualizers=await Promise.all(files.map(f=>visual(f,ch.mime,ch.colors)));
    const stamps=[3.1,9.95,13.22];
    const frames=path.join(tmp,ch.folder+'.mjpg'),fd=fs.openSync(frames,'w');
    for(let j=0;j<fps*length;j++){
      if(stillsOnly && j!==3*fps && j!==17*fps)continue;
      const t=j/fps,imgs=visualizers.map((v,i)=>v.frame(t,t-stamps[i]));
      draw(ch,t,imgs);
      if(j===Math.round(3*fps))fs.writeFileSync(path.join(folder,'aesel-frame.jpg'),surface.toBuffer('image/jpeg',{quality:.94}));
      if(j===Math.round(17*fps)){
        fs.writeFileSync(path.join(folder,'foal-frame.jpg'),surface.toBuffer('image/jpeg',{quality:.94}));
        const yy=row*336;rect(proof,0,yy,1440,336,paper);
        type(proof,ch.folder==='kidlisp'?'KidLisp':ch.title,28,yy+109,'bold 37px Georgia',ink);type(proof,ch.mime,30,yy+150,'22px Menlo',accent);
        imgs.forEach((img,i)=>{const x=330+i*365;art(proof,img,x,yy+14,264,ch.mime);type(proof,i?'Foal 0'+i:'Aesel',x,yy+310,'bold 24px Menlo',ink);});
      }
      fs.writeSync(fd,surface.toBuffer('image/jpeg',{quality:.91}));
    }
    fs.closeSync(fd);
    const inputs={frames,bed,foley,intro:path.join(folder,'intro.mp3'),reaction:path.join(dir,'../field/liking.mp3')};
    const opt=['-f','mjpeg','-framerate',String(fps),'-i','@input:frames',...['bed','foley','intro','reaction'].flatMap(k=>['-i','@input:'+k])];
    const filters=['[1:a]volume='+(ch.folder==='hum'?'0.045':'0.13')+',afade=t=in:d=0.2,afade=t=out:st=17:d=1[m]','[2:a]volume=0.8[f]','[3:a]adelay=160:all=1[i]','[4:a]adelay=4700:all=1[r]'];
    let mix='[m][f][i][r]',count=4;
    if(ch.folder==='hum')files.forEach((file,i)=>{
      inputs['work'+i]=file;opt.push('-i','@input:work'+i);filters.push('['+(5+i)+':a]volume=0.83,adelay='+Math.round(stamps[i]*1000)+':all=1[a'+i+']');mix+='[a'+i+']';count++;
    });
    filters.push(mix+'amix=inputs='+count+':normalize=0,alimiter=limit=0.93[a]');
    if(!stillsOnly)encode(inputs,path.join(folder,'chapter.mp4'),length,[...opt,'-filter_complex',filters.join(';'),'-map','0:v','-map','[a]','-c:v','libx264','-pix_fmt','yuv420p','-crf','18','-preset','veryfast','-c:a','aac','-ar','48000','-ac','2','-b:a','160k','-t',String(length),'-movflags','+faststart','@output']);
    const seed=fs.readFileSync(files[0]),copy=fs.readFileSync(path.join(folder,lineage.foal,'seed.'+files[0].split('.').pop()));
    if(!seed.equals(copy))throw Error('Foal seed differs from parent');
    records.push({mime:ch.mime,chapter:ch.folder+'/chapter.mp4',start:row*length,seedMatchesFoal:true,files:files.map((f,i)=>({role:i?'foal-'+i:'aesel',file:path.relative(dir,f),sha256:hash(fs.readFileSync(f)),receipt:path.relative(dir,path.join(path.dirname(f),'run.json'))}))});
  }
  fs.writeFileSync(path.join(dir,'originals-and-foals.jpg'),gallery.toBuffer('image/jpeg',{quality:.95}));
  fs.writeFileSync(path.join(dir,'runs.json'),JSON.stringify(records,null,2)+'\n');
  const inputs=Object.fromEntries(chapters.map(ch=>[ch.folder,path.join(dir,ch.folder,'chapter.mp4')]));
  const metadata=chapters.map((ch,i)=>'[CHAPTER]\nTIMEBASE=1/1000\nSTART='+i*length*1000+'\nEND='+(i+1)*length*1000+'\ntitle='+ch.title+' · '+ch.mime);
  inputs.chapters=path.join(tmp,'chapters.ffmeta');
  fs.writeFileSync(inputs.chapters,';FFMETADATA1\n'+metadata.join('\n')+'\n');
  if(!stillsOnly)encode(inputs,path.join(dir,'aesel-foals-by-mime.mp4'),length*chapters.length,[...chapters.flatMap(c=>['-i','@input:'+c.folder]),'-f','ffmetadata','-i','@input:chapters','-map_chapters','3','-filter_complex','[0:v][0:a][1:v][1:a][2:v][2:a]concat=n=3:v=1:a=1[v][a]','-map','[v]','-map','[a]','-c:v','libx264','-preset','veryfast','-crf','17','-c:a','aac','-b:a','160k','-movflags','+faststart','@output']);
}finally{fs.rmSync(tmp,{recursive:true,force:true});}
