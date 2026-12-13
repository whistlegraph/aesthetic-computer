// Five-millisecond bins retain syllable attacks without making the whole puppet
// jump at the fundamental. Each sleeve carries a short history of its own voice.
const envelopes=new WeakMap();
function envelope(score) {
  const pcm=score.waveSamples;
  let bins=envelopes.get(pcm);
  if(bins)return bins;
  bins=new Float32Array(Math.ceil(score.duration*200));
  const stride=pcm.length/(score.duration*200);
  for(let n=0;n<bins.length;n++){
    let sum=0;
    const a=Math.floor(n*stride),b=Math.min(pcm.length,Math.floor((n+1)*stride));
    for(let i=a;i<b;i++)sum+=pcm[i]*pcm[i];
    bins[n]=Math.sqrt(sum/Math.max(1,b-a));
  }
  envelopes.set(pcm,bins);
  return bins;
}
function energyAt(bins,t) {
  const pos=t*200,i=Math.floor(pos);
  if(i<0 || i>=bins.length)return 0;
  return bins[i]+((bins[i+1]??0)-bins[i])*(pos-i);
}
export function vocalMotion(score,t) {
  const bins=envelope(score);
  const strength=Math.min(1,(energyAt(bins,t)+energyAt(bins,t-.012)+energyAt(bins,t-.024))*1.65);
  const chest=Math.min(1,(energyAt(bins,t-.035)+energyAt(bins,t-.070)+energyAt(bins,t-.105))*1.8);
  const pulse=strength*Math.sin(2*Math.PI*(score.singer?.vibratoHz||5)*t);
  return {strength,chest,pulse,bins};
}

// Warp in actor coordinates around the breastbone. The jaw and collar move
// by different amounts while the bottom of the costume stays planted.
function row(y,m) {
  const bell=(center,radius)=>Math.max(0,1-Math.abs(y-center)/radius);
  const neck=bell(82,24),head=bell(48,65),chest=bell(106,47);
  return {x:head*(1.6*m.strength+.85*m.pulse)+neck*1.5*m.pulse,
    y:y-head*2*m.chest-neck*(2.1*m.strength+1.15*m.pulse)-chest*1.8*m.chest,
    scale:1+.045*chest*m.chest+.027*neck*m.pulse};
}
export function puppetPoint(x,y,g,m) {
  const r=row(y,m);
  return [g[0]+g[2]*(78+(x-78)*r.scale+r.x)/160,g[1]+g[3]*r.y/160];
}

const clothInks=[
  ["#8d646a","#bf817b","#e8ad91","#ffd5ad"],
  ["#647985","#7aadb2","#99d9d9","#b8f3ec"],
];
// Two stitched seams record the preceding phrase and the approaching breath.
// Each bead is one 25 ms bin. Its length and ink encode local RMS.
function sew(ctx,t,g,m,incoming) {
  const colors=clothInks[Number(incoming)];
  for(let i=0;i<38;i++){
    const u=i/37, age=.025*(i+1);
    const value=energyAt(m.bins,t+(incoming ? age : -age));
    if(value<.018)continue;
    const x=incoming ? 76+18*u+3*Math.sin(u*Math.PI*2) : 79-23*u-5*Math.sin(u*Math.PI*2);
    const y=90+60*u;
    const [px,py]=puppetPoint(x,y,g,m);
    const level=Math.min(3,Math.floor(value*14));
    ctx.fillStyle=colors[level];
    ctx.fillRect(Math.round(px),Math.round(py),1+level,1);
  }
}
export function drawVocalPuppet(ctx,score,pose,t,g,m) {
  const atlas=score.discImage;
  for(let y=0;y<160;y+=2) {
    const [left,top]=puppetPoint(0,y,g,m);
    const [right]=puppetPoint(160,y,g,m);
    const [,bottom]=puppetPoint(0,y+2,g,m);
    const destY=Math.round(top),height=Math.round(bottom)-destY;
    if(height>0)ctx.drawImage(atlas,pose*160,y,160,2,Math.round(left),destY,Math.round(right)-Math.round(left),height);
  }
  sew(ctx,t,g,m,false);sew(ctx,t,g,m,true);
}
export function drawThroatHead(ctx,x,y) {
  x=Math.floor(x);y=Math.floor(y);
  ctx.fillStyle="#6f4044";ctx.fillRect(x-2,y,5,2);
  ctx.fillStyle="red";ctx.fillRect(x-1,y-1,3,2);
}
