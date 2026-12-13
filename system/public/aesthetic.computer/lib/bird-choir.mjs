// Four bars in D minor. The birds breathe between answers. A tie carries a
// syllable across the next sixteenth, while a zero gives the voice a rest.
function voice(figure, pitches, rhythm, color) {
  return {bars:4,part:"top",figure,voice:color,
    notes:pitches.flatMap(pitch => rhythm.map(interval => interval === null ? 0 : interval === "_" ? -1 : pitch+interval))};
}
const high=[81,81,79,84], middle=[77,77,76,76], low=[62,65,60,57];
export const birdChoir = {
  wren: voice("wren",high,[0,"_","_",null, null,null,3,"_", 0,"_",null,null, -5,"_","_",null],1),
  warble: voice("wren",high,[null,null,0,"_", 3,"_",0,"_", null,null,-5,"_", 0,"_","_","_"],1),
  finch: voice("finch",middle,[null,null,null,null, 0,"_","_","_", 2,"_",0,"_", null,null,null,null],2),
  linnet: voice("finch",middle,[0,"_","_","_", null,null,null,null, null,null,-2,"_", 0,"_","_",null],2),
  owl: voice("owl",low,[0,"_","_","_", "_","_","_",null, null,null,null,null, 7,"_","_",null],3),
  coo: voice("owl",low,[null,null,0,"_", "_","_","_",null, 7,"_","_",null, 0,"_","_",null],3),
  hats: {figure:"hatbird",bars:4,part:"kit",hatBird:true,notes:[
    1,0,2,0,1,0,2,0,1,0,2,0,1,0,3,0,
    1,0,2,0,1,0,2,1,1,0,2,0,1,0,2,0,
    1,0,2,0,1,0,3,0,1,0,2,0,1,0,2,0,
    1,0,2,0,1,0,2,0,1,0,2,1,1,1,3,0,
  ]},
};

// Countermelodies enter through the gaps in the first three voices. Each
// part owns four bars (8 seconds), including its silences and pickups.
Object.assign(birdChoir, {
  heron: voice("heron",[69,72,67,69],[null,null,null,null,null,null,null,null,0,"_","_",null,5,"_",2,null],2),
  crane: voice("heron",[69,72,67,69],[null,null,7,"_",null,null,5,null,0,"_","_","_",null,null,null,null],2),
  swift: voice("swift",[86,84,83,84],[null,null,null,null,0,2,5,null,null,null,null,null,null,null,null,null],1),
  dart: voice("swift",[86,84,83,84],[null,null,null,null,null,null,null,null,7,null,5,2,0,"_",null,null],1),
  dove: voice("dove",[65,65,64,64],[null,null,0,"_","_","_","_",null,null,null,null,null,-5,"_",null,null],3),
  starling: voice("starling",[74,77,72,76],[null,null,null,null,null,null,0,null,null,null,null,null,3,2,0,null],1),
  rail: {...voice("rail",[38,41,36,33],[0,"_","_",null,null,null,7,"_",0,"_","_",null,null,null,7,null],3),
    part:"bass",timbre:"engine"},
  rushrail: {...voice("rail",[38,41,36,33],[0,"_",null,7,0,null,12,null,0,"_",null,null,7,null,3,2],3),
    part:"bass",timbre:"engine"},
});
// The last bar answers the opening in a different register, with a rest
// under the closing trill. These edits change the audio and the contact poses.
birdChoir.wren.notes.splice(48,16, 0,0,84,-1,83,81,79,-1, 0,0,76,-1,81,-1,-1,0);
birdChoir.linnet.notes.splice(32,16, 0,0,0,76,-1,79,0,76, 74,-1,72,-1,0,0,0,0);
birdChoir.owl.notes.splice(48,16, 57,-1,-1,-1,-1,-1,0,0, 52,-1,55,-1,57,-1,-1,0);

export function renderBirdHats(score, pcm, rate, stepTime) {
  let seed=29, last=0;
  for (let step=0, start=0; start<pcm.length; step++) {
    const hit=score.notes[step % score.notes.length];
    const end=Math.min(pcm.length,Math.round(stepTime(step+1)*rate));
    if (hit) for (let i=start; i<end; i++) {
      const t=(i-start)/rate;
      seed=(Math.imul(seed,1664525)+1013904223)>>>0;
      const noise=seed/2147483648-1;
      const metal=(noise-last)*.36 + .1*Math.sin(2*Math.PI*5621*t);
      last=noise;
      const gate=Math.min(1,t*1000,(end-1-i)/(rate*.004));
      pcm[i]=metal * (hit===1?.27:.46) * Math.exp(-t*(hit===3?27:90)) * gate * 32767;
    }
    start=end;
  }
}
