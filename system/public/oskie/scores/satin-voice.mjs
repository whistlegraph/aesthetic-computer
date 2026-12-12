// Satin: electric-piano ninths over a fingered bass and a soft four-on-the-floor kit.
const chords = [
  [38, 61, 64, 66, 69], [35, 59, 62, 66, 69],
  [31, 59, 62, 66, 69], [33, 59, 61, 64, 67],
];
const sine = Float32Array.from({length: 2049}, (_, i) => Math.sin(i * Math.PI / 1024));
function osc(phase) {
  const index = (phase - Math.floor(phase)) * 2048, i = Math.floor(index);
  return sine[i] + (sine[i + 1] - sine[i]) * (index - i);
}
const hz = midi => 440 * 2 ** ((midi - 69) / 12);
export class SatinVoice {
  constructor(rate, seed) {
    this.rate = rate; this.seed = seed; this.scene = 0; this.visit = 0; this.step = -1;
    this.phase = new Float64Array(4); this.inc = new Float64Array(4);
    this.kick = this.bend = this.kp = this.bass = this.bp = this.bpInc = 0;
    this.keys = this.bell = this.lp = this.lpInc = this.hat = this.rim = this.lastNoise = 0;
    this.randomState = 1057;
    this.decay = [.14,.028,.30,.49,.70,.055,.062].map(sec => Math.exp(-1/(rate*sec)));
  }
  random() { this.seed = (Math.imul(this.seed,1664525)+1013904223)>>>0; return this.seed/4294967296; }
  setScene(i) { this.scene=i; this.visit++; this.touch=.78+.16*this.random(); }
  onset(step) {
    const s=step%16, bar=Math.floor(step/16), chord=chords[Math.floor(bar/2)%4];
    if(s%4===0){this.kick=.92;this.bend=1;this.kp=0;}
    if(s===4||s===12)this.rim=.78;
    if(s%4===2 || (s===15 && this.random()<.34))this.hat=s===15?.21:.50+.14*this.random();
    if([0,3,7,10,14].includes(s)){
      const note=chord[0]+(s===7?7:s===14 && bar%2?12:0);
      this.bpInc=hz(note)/this.rate;this.bass=s===3?.55:.89;
    }
    if(s===0||s===6||s===11){
      for(let i=0;i<4;i++)this.inc[i]=hz(chord[1+i])/this.rate;
      this.keys=(s===0?.84:s===6?.64:.49)*(this.touch??.85);
    }
    if((s===2 && bar%2===1) || (s===14 && (bar+this.scene)%3===1)){
      this.lpInc=hz(chord[1+Math.floor(this.random()*4)]+12)/this.rate;
      this.bell=.45+.20*this.random();
    }
  }
  sample(beat,bpm,out){
    const step=Math.floor(beat*4);
    if(step!==this.step){this.step=step;this.onset(step);}
    const d=this.decay;
    this.kick*=d[0];this.bend*=d[1];this.bass*=d[2];this.keys*=d[3];
    this.bell*=d[4];this.hat*=d[5];this.rim*=d[6];
    this.kp+=(47+85*this.bend)/this.rate;this.bp+=this.bpInc;this.lp+=this.lpInc;
    this.randomState=(Math.imul(this.randomState,1664525)+1013904223)>>>0;
    const noise=this.randomState/2147483648-1, air=noise-this.lastNoise;this.lastNoise=noise;
    out[0]=.53*this.kick*osc(this.kp)+.068*this.hat*air+
      this.rim*(.076*air+.078*osc(beat*60/bpm*186));
    out[1]=.30*this.bass*(osc(this.bp)+.17*osc(2*this.bp))*(1-.52*this.kick);
    let keys=0;
    for(let i=0;i<4;i++){
      this.phase[i]+=this.inc[i]; const p=this.phase[i];
      keys+=osc(p+.033*this.keys*osc(p*2))+.11*osc(2*p);
    }
    out[2]=(.13*keys*this.keys+.13*this.bell*osc(this.lp+.15*this.bell*osc(2*this.lp)))*(1-.22*this.kick);
  }
}
