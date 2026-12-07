import path from 'node:path';
import fs from 'node:fs';
import {fileURLToPath} from 'node:url';
import {execFileSync} from 'node:child_process';

const dir=path.dirname(fileURLToPath(import.meta.url));
const tmp='/tmp/aesel-field-film',studies=path.join(dir,'../mime-studies');
const names=['print','kidlisp','hum'];
function encode(inputs,output,seconds,args){
  execFileSync('ac-render',['--remote-only',...Object.entries(inputs).flatMap(([k,f])=>['--input',k+'='+f]),'--output',output,'--duration',String(seconds),'--',...args],{stdio:'inherit'});
}
if(process.argv[2]==='review'){
  for(const n of names){
    const output=path.join(tmp,n+'-rushes.jpg');
    if(fs.existsSync(output))continue;
    encode({m:path.join(dir,n+'-motion.mp4')},output,12,['-i','@input:m','-vf','fps=1,scale=256:144,tile=4x3','-frames:v','1','@output']);
  }
}else{
  const timeline=JSON.parse(fs.readFileSync(path.join(dir,'timing.json')));
  for(const [i,name] of names.entries()){
    if(process.argv[2]&&process.argv[2]!==name)continue;
    const output=path.join(tmp,name+'-chapter.mp4');
    if(fs.existsSync(output))continue;
    const anchors=timeline[name];
    const dest=[0,2.12,4.54,5.84,9.92,11.92,13.17,15.42,18];
    let expr='18';
    for(let j=dest.length-2;j>=0;j--){
      const slope=(dest[j+1]-dest[j])/(anchors[j+1]-anchors[j]);
      expr='if(lt(T,'+anchors[j+1]+'),'+dest[j]+'+(T-'+anchors[j]+')*'+slope+','+expr+')';
    }
    const inputs={motion:path.join(dir,name+'-motion.mp4'),overlay:path.join(tmp,name+'.pngs'),audio:path.join(studies,name,'chapter.mp4')};
    const end=i===names.length-1?',fade=t=out:st=17.65:d=0.35':'';
    const filters="[0:v]scale=1280:720:force_original_aspect_ratio=increase,crop=1280:720,setsar=1,settb=AVTB,setpts='"+expr+"/TB',fps=24,tpad=stop_mode=clone:stop_duration=1[motion];[motion][1:v]overlay=format=auto,format=yuv420p"+end+"[v]";
    encode(inputs,output,18,['-i','@input:motion','-f','image2pipe','-framerate','24','-c:v','png','-i','@input:overlay','-i','@input:audio','-filter_complex',filters,'-map','[v]','-map','2:a:0','-c:v','libx264','-preset','veryfast','-crf','16','-c:a','copy','-t','18','-movflags','+faststart','@output']);
  }
  if(process.argv[2])process.exit(0);
  const meta=path.join(tmp,'chapters.ffmeta');
  const chapterTitles=['Sticker · image/svg+xml','KidLisp animation · text/x-lisp','Hoof chime · audio/wav'];
  fs.writeFileSync(meta,';FFMETADATA1\ntitle=Out in the Field\n'+chapterTitles.map((title,i)=>'[CHAPTER]\nTIMEBASE=1/1000\nSTART='+i*18000+'\nEND='+(i+1)*18000+'\ntitle='+title).join('\n')+'\n');
  const inputs=Object.fromEntries(names.map(n=>[n,path.join(tmp,n+'-chapter.mp4')]));
  // The continuous reference mix has identical chapter timing and avoids an AAC splice at the edits.
  inputs.audio=path.join(studies,'aesel-foals-by-mime.mp4');inputs.meta=meta;
  encode(inputs,path.join(dir,'out-in-the-field.mp4'),54,[...names.flatMap(n=>['-i','@input:'+n]),'-i','@input:audio','-f','ffmetadata','-i','@input:meta','-filter_complex','[0:v][1:v][2:v]concat=n=3:v=1:a=0[v]','-map','[v]','-map','3:a:0','-map_metadata','4','-map_chapters','4','-c:v','libx264','-pix_fmt','yuv420p','-preset','veryfast','-crf','16','-c:a','copy','-t','54','-movflags','+faststart','@output']);
}
