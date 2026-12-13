import {groundKickAt} from "./ground-glass.mjs";

import {sliceScore, scoreStepTime} from "./synth-slices.mjs";

export const discSize = 160, discPoses = 12;
// Index the exposures from the score's own sample positions. A tie extends
// the sound without another strike. The same lookup works in reverse.
export function discPose(seconds, style) {
  const score = sliceScore[style];
  if (!score?.figure) return 6;
  const loop = score.percussion ? 128 : score.notes.length;
  const tick = step => scoreStepTime(score,step);
  let step = Math.floor(seconds * (score.stepRate || 8));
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
    image.src = new URL("../media/slipstream/" + figure + ".png?atlas=2", import.meta.url).href;
    atlases.set(figure, image.decode().then(() => image).catch(error => {atlases.delete(figure); throw error;}));
  }
  return atlases.get(figure);
}

// Sprite-space sounding points. On profile bills the third coordinate tracks
// the midpoint between the fixed upper tip and the moving lower tip.
const contacts = {vent:[84,78],subway:[99,108],station:[116,64],tug:[130,103],buoy:[97,84],horn:[112,62],drummer:[105,76],bassist:[102,83],bells:[113,75],wren:[131,42,3.5],
  finch:[127,59,2.5],owl:[80,77],hatbird:[85,90],heron:[142,47.5,3.5],
  swift:[131,42,3.5],dove:[127,59,2.5],starling:[131,42,3.5],rail:[138,59,2.5]};
const defaultContact=[80,80];
export const pitchTints=[[125,126,255],[255,194,105]];
const tintInks=pitchTints.map(rgb=>"rgb("+rgb.join(",")+")");
export function pitchTint(pitch) {
  if (!(pitch>0) || pitch===1) return 0;
  return Math.max(-1,Math.min(1,Math.log2(pitch)))*.27;
}
const scenerySeats = {tug:0,buoy:1,horn:2,vent:0,subway:1,station:2};
const framing = [[.90,.27],[1.12,.58],[1.32,.72],[1.03,.40]];
export function sceneryFor(style) { return sliceScore[style]?.scenery || "marsh"; }
export function sceneryShot(style) { return sliceScore[style]?.shot; }
export function stridePose(t) {
  return ((Math.floor(t*24)%discPoses)+discPoses)%discPoses;
}

// The red ink spans the live waveform column and its immediate neighbors.
// A short outlined needle keeps the head legible even in a silent frame.
export const headRadius = 2;
export function drawWaveHead(ctx,x,y) {
  x=Math.floor(x); y=Math.floor(y);
  ctx.fillStyle="#241e27";
  ctx.fillRect(x-1,y-7,3,15);
  ctx.fillStyle="red";
  ctx.fillRect(x,y-6,1,13);
}

export function discGeometry(width,height,aspect,figure,out,t=0,running=false,pose=6,scene) {
  const scaleX=aspect*height/width;
  const shot=((Math.floor(t/2)%4)+4)%4;
  const [zoom,center]=framing[shot];
  const size=Math.min(width*scaleX*(scene===undefined ? 1.11 : .88),height*zoom);
  const [x,baseY,jawTravel=0]=contacts[figure] || defaultContact;
  const y=baseY+jawTravel*Math.cos(pose*Math.PI/6);
  const w=size/scaleX, left=Math.min((width-w)*center,width*.65-x*w/discSize);
  const bob=running ? (1-Math.cos(stridePose(t)*Math.PI/3))*size/160 : 0;
  const top=(height-size)*.50-bob;
  out[0]=left; out[1]=top; out[2]=w; out[3]=size;
  out[4]=left+x*w/discSize; out[5]=top+y*size/discSize;
  out[6]=scene ?? shot;
  const cropW=Math.min(320,160*aspect), cropH=cropW/aspect;
  const scroll=running || scene!==undefined ? ((t%8+8)%8)*80 : 0;
  const seatOffset=scene===undefined ? 0 : (scenerySeats[figure] || 0)*cropW;
  out[7]=(320-cropW)*center+scroll+seatOffset; out[8]=(160-cropH)*.52; out[9]=cropW; out[10]=cropH;
}
export function drawInstrument(ctx,score,t,width,height,geometry,pitch=1) {
  const aspect=ctx.canvas.isConnected ? innerWidth/innerHeight : width/height;
  const running=score.discImage.height===2*discSize;
  const pose=discPose(t,score.style);
  discGeometry(width,height,aspect,score.figure,geometry,t,running,pose,sceneryShot(score.style));
  const [left,top,w,h,x0,y0]=geometry;
  ctx.imageSmoothingEnabled=false;
  // Mirror adjacent copies of each shot at their shared edge.
  const start=geometry[7], cropW=geometry[9];
  const first=Math.floor(start/320), last=Math.ceil((start+cropW)/320)-1;
  for (let tile=first;tile<=last;tile++) {
    const left=(tile*320-start)*width/cropW, span=320*width/cropW;
    ctx.save();
    ctx.translate(left+(tile%2 ? span : 0),0);
    if (tile%2) ctx.scale(-1,1);
    ctx.drawImage(score.scenery,geometry[6]*320,geometry[8],320,geometry[10],0,0,span,height);
    ctx.restore();
  }
  if (running) ctx.drawImage(score.discImage,stridePose(t)*discSize,discSize,discSize,discSize,left,top,w,h);
  ctx.drawImage(score.discImage,pose*discSize,0,discSize,discSize,left,top,w,h);
  const tint=pitchTint(pitch);
  if (tint) {
    ctx.globalAlpha=Math.abs(tint);
    ctx.fillStyle=tintInks[Number(tint>0)];
    ctx.fillRect(0,0,width,height);
    ctx.globalAlpha=1;
  }
  const count=score.waveMin.length;
  const waveInk=score.part==="bass" ? "#fcacca" : score.part==="kit" ? "#ffc47e" : "#9af1e1";
  const head=Math.floor(x0);
  drawWaveHead(ctx,head,y0);
  // Sound leaves the source. Older PCM columns travel away from the mouth.
  for(let x=head;x<width;x++) {
    const dx=x-head;
    const col=((Math.floor(t*count/score.duration-dx)%count)+count)%count;
    const near=Math.max(0,1-Math.abs(x-x0)/(width*.24));
    const scale=height*(.13+.17*near)*Math.min(1,.12+dx/12);
    const lo=y0+score.waveMin[col]*scale, hi=y0+score.waveMax[col]*scale;
    const active=Math.abs(x-head)<=headRadius;
    ctx.globalAlpha=active ? 1 : .48+.38*near;
    ctx.fillStyle=active ? "red" : waveInk;
    ctx.fillRect(x,Math.floor(lo),1,Math.max(1,Math.ceil(hi)-Math.floor(lo)));
  }
  ctx.globalAlpha=1;
}
