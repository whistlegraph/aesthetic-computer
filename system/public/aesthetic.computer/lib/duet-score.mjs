// Each row is four bars of eighth notes. Voices share a short motif, then
// trade its pickup and finally sing it together. -1 holds the last syllable.
const songs=[
  ["hello","echo","brush",
    [69,-1,72,74,-1,72,0,0, 0,0,0,0,0,0,0,0, 74,-1,72,69,67,-1,0,0, 0,0,0,0,0,0,0,0],
    [0,0,0,0,0,0,0,0, 62,-1,65,67,-1,65,0,0, 0,0,0,0,0,0,0,0, 67,-1,65,62,60,-1,0,0]],
  ["skipup","reply","sticks",
    [0,0,69,72,74,0,77,-1, 76,-1,74,72,0,0,0,0, 0,69,72,74,77,-1,0,0, 76,74,72,-1,0,0,0,0],
    [62,65,0,0,0,0,0,0, 0,0,0,0,67,65,62,-1, 65,0,0,0,0,0,67,69, 0,0,0,0,67,65,62,0]],
  ["round","follow","rollin",
    [74,-1,77,79,77,74,72,0, 69,-1,72,74,-1,0,0,0, 77,-1,76,74,72,-1,69,0, 72,74,77,-1,74,-1,0,0],
    [0,0,0,0,62,-1,65,67, 65,62,60,0,57,-1,60,62, -1,0,0,0,65,-1,64,62, 60,-1,57,0,62,-1,0,0]],
  ["homeward","hum","tapout",
    [77,-1,76,74,72,-1,0,0, 74,-1,72,69,67,-1,0,0, 69,72,74,-1,72,69,67,0, 74,-1,-1,-1,-1,-1,0,0],
    [65,-1,64,62,60,-1,0,0, 62,-1,60,57,55,-1,0,0, 57,60,62,-1,60,57,55,0, 62,-1,-1,-1,-1,-1,0,0]],
];
const rhythms=["k...s.h.k...s.h.","k.h.s.h..kh.s.h.","k.hhsg..k.h.sgh.","k...s...k.h.s..."];
const kit={".":0,k:1,s:2,h:4,g:8};
export const duetScore={};
for(const [shot,[first,second,drums,girl,boy]] of songs.entries()) {
  const scene={bars:4,stepRate:8,scenery:"bandstand",shot,level:.70};
  for (const [name,figure,row] of [[first,"mina",girl],[second,"remy",boy]]) {
    duetScore[name]={...scene,part:"top",figure,timbre:"singer",voice:figure==="mina"?1:2,
      notes:row.flatMap(n=>[n,n===0 ? 0 : -1])};
  }
  duetScore[drums]={...scene,part:"kit",figure:"drummer",timbre:"breakkit",
    notes:[shot,shot,shot,(shot+1)%4].flatMap(i=>Array.from(rhythms[i],c=>kit[c]))};
}

// Shape a voiced harmonic source around the vowel resonances. Only the
// original synthesized syllables go on the tapes. Compute weights per note.
const vowels=[[875,1450,3100],[460,1050,2700],[650,2180,3020],[415,2350,3200]];
export function singDuet(score,pcm,rate) {
  const bright=score.figure==="mina", tau=2*Math.PI;
  const {formant=bright?1.15:1.05,vibratoHz=bright?5.4:4.8,vibratoDepth=.005,
    breath:air=.032,attack=.012}=score.singer || {};
  const amplitude=32767*score.level;
  let noise=23;
  for(let step=0,start=0;start<pcm.length;) {
    const index=step%score.notes.length, note=score.notes[index];
    let next=step+1;
    while(next-step<score.notes.length && score.notes[next%score.notes.length]===-1) next++;
    const end=Math.min(pcm.length,Math.round(next*rate/score.stepRate));
    if(note>0) {
      const f0=440*2**((note-69)/12);
      const formants=vowels[(Math.floor(index/4)+score.shot+(bright?0:1))%4];
      const harmonics=Math.min(16,Math.floor(rate*.46/f0)), weights=new Float64Array(harmonics);
      let total=0;
      for(let h=1;h<=harmonics;h++) {
        const resonance=(f,w)=>Math.exp(-.5*((h*f0-f*formant)/w)**2);
        const weight=(.53/h+resonance(formants[0],150)+.53*resonance(formants[1],195)+.22*resonance(formants[2],235))/Math.sqrt(h);
        weights[h-1]=weight; total+=weight;
      }
      let phase=0;
      for(let i=start;i<end;i++) {
        const t=(i-start)/rate;
        phase+=tau*f0/rate*(1-.043*Math.exp(-t*31)+vibratoDepth*Math.sin(tau*vibratoHz*t));
        // Recursive harmonic oscillator keeps the inner loop to two trig calls per sample.
        const sin=Math.sin(phase), twiceCos=2*Math.cos(phase);
        let prev=0,current=sin,voice=0;
        for(const weight of weights){voice+=weight*current;const following=twiceCos*current-prev;prev=current;current=following;}
        noise=(Math.imul(1664525,noise)+1013904223)>>>0;
        const breath=(noise/2147483648-1)*air*Math.exp(-t*60);
        const gate=Math.min(1,t/attack,(end-1-i)/(.025*rate));
        pcm[i]=Math.tanh((voice/total*1.45+breath)*gate)*amplitude;
      }
    }
    step=next;start=end;
  }
}
