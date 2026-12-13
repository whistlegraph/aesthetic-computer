// Six bars of straight sixteenths at 180 BPM fit one eight-second tape.
// Each break letter is a drum combination, so hats can land on a snare or kick.
const hits = {".":0, k:1, s:2, h:4, K:5, S:6, g:8, o:16};
const breaks = [
  "K.h.S.h.h.K.S.h.", "K.h.S.h..kK.S.gh", "K.hhS.gkh.K.S.ho",
  "K.h.S.hkk.h.Sgsh", "K...S..h..K.S...", "K.h.Sghk.kK.Sgss",
];
const sections = [
  {kit:"turnstile", bass:"tunnel", lead:"token", bars:[0,0,1,0,4,1],
    roots:[33,33,29,31,33,28], low:[0,-1,0,-1,0,7,null,null], high:[null,null,12,null,null,7,null,null]},
  {kit:"gantry", bass:"viaduct", lead:"gantrylight", bars:[1,2,1,3,2,5],
    roots:[33,36,29,31,33,35], low:[0,-1,7,0,null,12,7,-1], high:[null,7,null,12,10,null,7,null]},
  {kit:"breaker", bass:"brownout", lead:"arc", bars:[2,3,2,5,4,5],
    roots:[33,34,33,28,29,28], low:[0,0,null,12,0,-1,7,1], high:[12,null,13,12,null,7,3,null]},
  {kit:"firstlight", bass:"terminus", lead:"chime", bars:[4,0,1,2,1,4],
    roots:[29,31,36,28,33,33], low:[0,-1,null,7,0,-1,-1,null], high:[7,null,12,-1,null,null,7,null]},
];
function line(roots, rhythm, octave) {
  return roots.flatMap(root=>rhythm.flatMap(offset=>{
    if(offset===null) return [0,0];
    if(offset===-1) return [-1,-1];
    return [root+octave+offset,-1];
  }));
}
export const cityScore={};
for(const [shot,s] of sections.entries()) {
  const scene={shot,scenery:"skyline",bars:6,stepRate:12};
  cityScore[s.kit]={...scene,part:"kit",figure:"vent",timbre:"breakkit",
    notes:s.bars.flatMap(i=>Array.from(breaks[i],hit=>hits[hit]))};
  cityScore[s.bass]={...scene,part:"bass",figure:"subway",timbre:"reese",notes:line(s.roots,s.low,0)};
  cityScore[s.lead]={...scene,part:"top",figure:"station",timbre:"stab",notes:line(s.roots,s.high,24)};
}
// Let the last train ring out before the next trip.
cityScore.terminus.notes.splice(80,16,33,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,0,0,0,0);
cityScore.chime.notes.splice(80,16,69,-1,-1,-1,0,0,0,0,0,0,0,0,0,0,0,0);

export function renderCityBreak(score,pcm,rate) {
  const tau=Math.PI*2, amplitude=32767*(score.level ?? 1);
  let seed=9741,previous=0,kick=Infinity,snare=Infinity,hat=Infinity,accent=1,hatDecay=80;
  for(let step=0,start=0;start<pcm.length;step++) {
    const hit=score.notes[step%score.notes.length];
    if(hit&1) kick=0;
    if(hit&10) {snare=0;accent=hit&2 ? .85 : .28;}
    if(hit&20) {hat=0;hatDecay=hit&16 ? 19 : 87;}
    const end=Math.min(pcm.length,Math.round((step+1)*rate/score.stepRate));
    for(let i=start;i<end;i++) {
      seed=(Math.imul(seed,1664525)+1013904223)>>>0;
      const noise=seed/2147483648-1, high=(noise-previous)*.57;
      previous=noise;
      let v=0;
      if(kick<.48) v+=1.24*Math.exp(-kick*16)*Math.sin(tau*(48*kick+1.8*(1-Math.exp(-kick*50))));
      if(snare<.32) v+=accent*(.58*high+.53*Math.sin(tau*184*snare)*Math.exp(-snare*12))*Math.exp(-snare*19);
      if(hat<.32) v+=.32*high*Math.exp(-hat*hatDecay);
      const edge=Math.min(1,i/(rate*.001),(pcm.length-1-i)/(rate*.004));
      pcm[i]=Math.tanh(v)*edge*amplitude;
      kick+=1/rate;snare+=1/rate;hat+=1/rate;
    }
    start=end;
  }
}
