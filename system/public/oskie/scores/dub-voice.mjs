// Quarter-note kick, a syncopated sub line and minor-ninth stabs through a dotted-eighth echo.
const tau=2*Math.PI;
const roots=[38,38,41,36,38,43,34,36,38];
const voicings=[[0,3,7,14],[0,7,10,15],[0,3,10,17]];
export class DubVoice {
  constructor(rate,seed){
    this.rate=rate;this.seed=seed>>>0;this.noise=8127;this.scene=0;this.visit=0;this.step=-1;
    this.phase=new Float64Array(4);this.pitches=new Float64Array(4);
    this.delay=new Float32Array(Math.ceil(rate*2.30));this.head=0;this.tap=rate*.375;
    this.kick=this.drop=this.hat=this.env=this.sub=this.filter=this.echo=this.bassPhase=this.kickPhase=this.oldNoise=0;
    this.kickDecay=Math.exp(-1/(rate*.105));this.dropDecay=Math.exp(-1/(rate*.031));
    this.hatDecay=Math.exp(-1/(rate*.034));this.envDecay=Math.exp(-1/(rate*.125));
    this.subDecay=Math.exp(-1/(rate*.34));this.freq=45;this.amp=.75;
  }
  random(){this.seed=(Math.imul(this.seed,1664525)+1013904223)>>>0;return this.seed/4294967296;}
  setScene(index){this.scene=index;this.visit++;this.voicing=Math.floor(this.random()*3);this.amp=.58+.30*this.random();}
  onset(step){
    const pos=step%16,bar=Math.floor(step/16);
    if(pos%4===0){this.kick=1;this.drop=1;this.kickPhase=0;}
    if(pos%4===2 || (pos===15 && this.random()<.42))this.hat=.3+.55*this.random();
    const note=roots[this.scene]+([0,0,-2,3][Math.floor(bar/2)%4]);
    if(pos===0||pos===6||pos===10||(pos===14 && this.random()<.45)){
      this.freq=440*2**((note+(pos===10?7:0)-69)/12);this.sub=.85;
    }
    if(pos===(this.scene%2?6:2)||pos===14||(pos===9 && this.random()<.28)){
      const chord=voicings[(this.voicing+Math.floor(bar/4))%3];
      for(let i=0;i<4;i++)this.pitches[i]=440*2**((note+24+chord[i]-69)/12);
      this.env=this.amp*(pos===14?.65:1);
    }
  }
  sample(beat,bpm,out){
    const step=Math.floor(beat*4);if(step!==this.step){this.onset(step);this.step=step;}
    this.kickPhase+=(46+92*this.drop)/this.rate;this.kick*=this.kickDecay;this.drop*=this.dropDecay;
    this.bassPhase=(this.bassPhase+this.freq/this.rate)%1;this.sub*=this.subDecay;
    this.noise=(Math.imul(1664525,this.noise)+1013904223)>>>0;const n=this.noise/2147483648-1;
    this.hat*=this.hatDecay;
    out[0]=.64*Math.sin(tau*this.kickPhase)*this.kick+.10*(n-this.oldNoise)*this.hat;
    this.oldNoise=n;
    out[1]=.37*this.sub*(Math.sin(tau*this.bassPhase)+.18*Math.sin(tau*2*this.bassPhase))*(1-.45*this.kick);
    let wave=0;
    for(let i=0;i<4;i++){this.phase[i]=(this.phase[i]+this.pitches[i]/this.rate)%1;wave+=this.phase[i]*2-1;}
    this.env*=this.envDecay;this.filter+=(wave*.19-this.filter)*Math.min(.65,(.025+this.env*.32)*48000/this.rate);
    const dry=this.filter*this.env, length=this.delay.length;
    this.tap+=(Math.min(length-1,this.rate*45/bpm)-this.tap)*(.00023*48000/this.rate);
    const read=(this.head-Math.round(this.tap)+length)%length;
    this.echo+=(this.delay[read]-this.echo)*.34;
    this.delay[this.head]=dry+this.echo*(.42+.022*this.scene);
    this.head=(this.head+1)%length;out[2]=dry+this.echo*.78;
  }
}
