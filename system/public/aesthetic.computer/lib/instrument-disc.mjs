import {groundKickAt} from "./ground-glass.mjs";

import {sliceScore, pitchedStepTime} from "./synth-slices.mjs";

export const discSize = 160, discPoses = 12;
// Index the exposures from the score's own sample positions. A tie extends
// the sound without another strike. The same lookup works in reverse.
export function discPose(seconds, style) {
  const score = sliceScore[style];
  if (!score?.figure) return 6;
  const loop = score.percussion ? 128 : score.notes.length;
  const tick = score.percussion ? step => step / 8 : pitchedStepTime;
  let step = Math.floor(seconds * 8);
  if (seconds < tick(step)) step--;
  const attack = at => score.percussion ? groundKickAt(at) !== "." : score.notes[((at%loop)+loop)%loop] > 0;
  let since = Infinity, until = Infinity;
  for (let i=0; i<3; i++) {
    if (since === Infinity && attack(step-i)) since = seconds-tick(step-i);
    if (until === Infinity && attack(step+i+1)) until = tick(step+i+1)-seconds;
  }
  if (since < .035) return 0;
  if (until < .18) return Math.min(11, 6 + Math.floor((.18-until)/.03));
  const pose = Math.min(6, 1 + Math.floor(Math.max(0, since-.035)/.035));
  if (score.voice && pose === 6 && score.notes[((step%loop)+loop)%loop] !== 0) {
    // A tied vowel keeps the bill open between attacks, including on reverse.
    return 3 + (Math.floor(seconds*8) & 1);
  }
  return pose;
}

const atlases = new Map();
export function loadDisc(figure) {
  if (!atlases.has(figure)) {
    const image = new Image();
    image.src = new URL("../media/slipstream/" + figure + ".png", import.meta.url).href;
    atlases.set(figure, image.decode().then(() => image).catch(error => {atlases.delete(figure); throw error;}));
  }
  return atlases.get(figure);
}

// The live signal passes through the point on the drawing that makes the sound.
const contacts = {drummer:[105,76],bassist:[102,83],bells:[113,75],wren:[130,50],finch:[126,62],
  owl:[80,78],hatbird:[85,90],heron:[129,54],swift:[126,54],dove:[126,62],starling:[126,54],rail:[138,62]};
const framing = [[.90,.27],[1.12,.58],[1.32,.72],[1.03,.40]];
export function discGeometry(width,height,aspect,figure,out,t=0) {
  const scaleX=aspect*height/width;
  const shot=((Math.floor(t/2)%4)+4)%4;
  const [zoom,center]=framing[shot];
  const size=Math.min(width*scaleX*1.11,height*zoom);
  const w=size/scaleX, left=(width-w)*center, top=(height-size)*.50;
  const [x,y]=contacts[figure] || [80,80];
  out[0]=left; out[1]=top; out[2]=w; out[3]=size;
  out[4]=left+x*w/discSize; out[5]=top+y*size/discSize;
  out[6]=shot;
  const cropW=Math.min(320,160*aspect), cropH=cropW/aspect;
  out[7]=(320-cropW)*center; out[8]=(160-cropH)*.52; out[9]=cropW; out[10]=cropH;
}
export function drawInstrument(ctx,score,t,width,height,geometry) {
  const aspect=ctx.canvas.isConnected ? innerWidth/innerHeight : width/height;
  discGeometry(width,height,aspect,score.figure,geometry,t);
  const [left,top,w,h,x0,y0]=geometry;
  ctx.imageSmoothingEnabled=false;
  ctx.drawImage(score.scenery,geometry[6]*320+geometry[7],geometry[8],geometry[9],geometry[10],0,0,width,height);
  ctx.drawImage(score.discImage,discPose(t,score.style)*discSize,0,discSize,discSize,left,top,w,h);
  const count=score.waveMin.length;
  ctx.fillStyle=score.part==="bass" ? "#fcacca" : score.part==="kit" ? "#ffc47e" : "#9af1e1";
  for(let x=0;x<width;x++) {
    const col=((Math.floor(t*width*.5+x-x0)%count)+count)%count;
    const near=Math.max(0,1-Math.abs(x-x0)/(width*.24));
    const scale=height*(.13+.17*near);
    const lo=y0+score.waveMin[col]*scale, hi=y0+score.waveMax[col]*scale;
    ctx.globalAlpha=.48+.38*near;
    ctx.fillRect(x,Math.floor(lo),1,Math.max(1,Math.ceil(hi)-Math.floor(lo)));
  }
  ctx.globalAlpha=1;
}
