import { open, unlink } from 'node:fs/promises';
import { once } from 'node:events';
import { spawn } from 'node:child_process';
import { createRequire } from 'node:module';
import { BOWL_SPAN } from '../bowl-paint.mjs';
import { WALK } from '../bowl-walk.mjs';
import { stoneScale, RIM_SCALE } from '../bowl-surface.mjs';
import { flagstones } from '../flagstones.mjs';
import { bowlHeight, BOWL_COURT } from '../skate-bowl.mjs';

const sharp = createRequire(new URL('../../system/package.json',import.meta.url))('sharp');
const size = 1000;
const date = name => new Date(+name.slice(0,13)).toISOString().slice(0,19).replace('T',' ')+' UTC';
const label = name => ({clear:'Cleared',before:'Before clear',sample:'',import:'Checkpoint'})[name.slice(14,-5)];

// Use the actual stone layout in the same unrolled coordinates as the paint.
async function marble() {
  const scale=size/BOWL_SPAN;
  const stone = flagstones(WALK.inner,(x,z)=>bowlHeight(x,z,WALK.inner),{court:BOWL_COURT,bowlPaint:true});
  const path = ([x,y,z]) => {
    const k = stoneScale(Math.hypot(x,z),y)*scale;
    return (size/2+x*k).toFixed(2)+','+(size/2-z*k).toFixed(2);
  };
  const triangles = stone.map(([a,b,c,ink])=>{
    const hex = (Array.isArray(ink)?ink[1]:ink).toString(16).padStart(6,'0');
    return '<path fill="#'+hex+'" d="M'+path(a)+'L'+path(b)+'L'+path(c)+'Z"/>';
  });
  const lip=WALK.inner*RIM_SCALE*scale, outer=WALK.outer*RIM_SCALE*scale;
  return sharp(Buffer.from('<svg xmlns="http://www.w3.org/2000/svg" width="1000" height="1000">'+
    '<circle cx="500" cy="500" r="'+outer+'" fill="#99968e" stroke="#e6f8f2" stroke-width="2"/>'+
    '<circle cx="500" cy="500" r="'+lip+'" fill="#4b4740" stroke="#57544e" stroke-width="4"/>'+
    triangles.join('')+'</svg>')).png().toBuffer();
}

const top = `<!doctype html><html lang="en"><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1">
<title>Raxbowl · Paint history</title><style>
*{box-sizing:border-box}body{margin:0;color:#e8f5f5;background:#081721;font:14px system-ui}main{width:min(94vw,760px);margin:auto;padding:16px 0}
header,nav,footer{display:flex;align-items:center;justify-content:space-between;gap:8px}
h1{font-size:18px;font-weight:650;margin:0;letter-spacing:-.4px}time,output{font:13px ui-monospace,monospace;font-variant-numeric:tabular-nums}
figure{margin:15px auto;position:relative;width:min(100%,calc(100dvh - 203px));aspect-ratio:1;isolation:isolate}
img{width:100%;display:block;position:absolute;inset:0;user-select:none}
#base{filter:brightness(1.24)}#ink{clip-path:circle(49.1%);filter:url(#dense)}body.true #ink{filter:none}
input{width:100%;margin:13px 0;accent-color:#64f1dc}button,select{border:1px solid #365463;border-radius:6px;background:#102733;color:inherit;font:inherit;padding:9px 12px;cursor:pointer}
button:disabled{opacity:.4;cursor:auto}button:hover,button:focus-visible,button[aria-pressed=true]{border-color:#8ce1d5}
#run{min-width:76px;background:#79e6d4;color:#081721;font-weight:600}nav{justify-content:center;flex-wrap:wrap}
output{color:#8be2d4}footer{color:#b1c6cd;font-size:13px}svg{position:absolute}#mode{margin-left:auto}
@media(max-width:500px){time{font-size:11px}button,select{padding:8px}#mode{margin-left:0}h1{font-size:16px}}
</style><main><header><h1>Raxbowl</h1><time></time></header>
<svg width="0" height="0"><filter id="dense" color-interpolation-filters="sRGB"><feComponentTransfer><feFuncA type="linear" slope="3.5"/></feComponentTransfer></filter></svg>
<figure><img alt="" id="base"><img id="ink" alt="Paint on the floor, banks and walkway of Raxbowl, seen from above"></figure>
<footer><span id="what"></span><output></output></footer>
<input aria-label="Painting history" type="range" min="0" value="0" step="1">
<nav><button id="prev" aria-label="Previous frame">←</button><button id="run">Play</button><button id="next" aria-label="Next frame">→</button>
<select aria-label="Frames per second"><option value=".5">½ fps</option><option value="1">1 fps</option><option value="4">4 fps</option><option value="12">12 fps</option></select>
<button id="mode" aria-pressed="true">Boost pigment</button></nav>
</main><script>
const frames=[`;
const bottom = `];
const el=q=>document.querySelector(q), range=el('input'), run=el('#run'), speed=el('select');
range.max=frames.length-1; speed.value=frames.length>40?'4':'.5';let timer;
function show(i){
 i=Math.min(frames.length-1,Math.max(0,i));range.value=i;
 const [date,tag,data]=frames[i];el('time').textContent=date;el('#what').textContent=tag;
 el('output').textContent=(i+1)+' / '+frames.length;el('#ink').src='data:image/webp;base64,'+data;
 el('#prev').disabled=i===0;el('#next').disabled=i===frames.length-1;
}
function pause(){clearInterval(timer);timer=null;run.textContent='Play'}
function step(d){pause();show(+range.value+d)}
function play(){
 if(timer)return pause();
 if(+range.value===frames.length-1)show(0);
 run.textContent='Pause';timer=setInterval(()=>{show(+range.value+1);if(+range.value===frames.length-1)pause()},1000/+speed.value)
}
run.onclick=play;speed.onchange=()=>{if(timer){pause();play()}};
range.oninput=()=>step(0);el('#prev').onclick=()=>step(-1);el('#next').onclick=()=>step(1);
el('#mode').onclick=e=>e.currentTarget.setAttribute('aria-pressed',!document.body.classList.toggle('true'));
addEventListener('keydown',e=>{if(e.target.tagName==='SELECT'||e.target.tagName==='INPUT')return;
 if(e.key==='ArrowLeft'||e.key==='ArrowRight'){e.preventDefault();step(e.key==='ArrowLeft'?-1:1)}
 if(e.code==='Space'&&e.target.tagName!=='BUTTON'){e.preventDefault();play()}});
show(0);
</script></html>`;

// Stream exports so a long film need not hold every decoded frame.
export async function exportFilm(file, names, read) {
  const base=await marble();
  if (file.endsWith('.html')) {
    const out=await open(file,'wx',0o600);
    try {
      await out.writeFile(top.replace('alt="" id="base"', 'alt="" id="base" src="data:image/png;base64,'+base.toString('base64')+'"'));
      for (const name of names) {
        const data = await read(name);
        await out.writeFile(JSON.stringify([date(name),label(name),data.toString('base64')])+',\n');
      }
      await out.writeFile(bottom);
    } catch (e) { await unlink(file); throw e; }
    finally { await out.close(); }
    return;
  }
  const fps = names.length < 12 ? '.5' : names.length < 80 ? '2' : '8';
  const proc=spawn('ffmpeg',['-loglevel','error','-nostdin','-n','-framerate',fps,'-f','image2pipe','-c:v','png','-i','-',
    '-r','24','-c:v','libx264','-threads','2','-crf','16','-pix_fmt','yuv420p','-movflags','+faststart',file],{stdio:['pipe','inherit','inherit']});
  const closed=once(proc,'close');
  let failed;
  proc.stdin.on('error',e=>{failed=e;});
  try {
    for(const name of names) {
      const ink=await sharp(await read(name)).resize(size).linear([1,1,1,3.5],[0,0,0,0]).png().toBuffer();
      const caption=Buffer.from('<svg xmlns="http://www.w3.org/2000/svg" width="1080" height="1080"><g font-family="monospace" font-size="24" fill="#d9fffa"><text x="44" y="1053">'+date(name)+'</text><text x="1036" y="1053" text-anchor="end">'+label(name)+'</text></g></svg>');
      const frame=await sharp({create:{width:1080,height:1080,channels:3,background:'#081721'}})
        .composite([{input:base,left:40,top:12},{input:ink,left:40,top:12},{input:caption}]).png().toBuffer();
      if (failed) throw failed;
      if(!proc.stdin.write(frame)) await once(proc.stdin,'drain');
    }
  } finally { proc.stdin.end(); }
  const [status]=await closed;
  if(status!==0) throw Error('FFmpeg exited with status '+status);
}
