import {NotepatGlitch, Reverb} from '/aesthetic.computer/lib/sound/notepat-fx.mjs';
class TrackFx extends AudioWorkletProcessor {
  constructor(){
    super();this.room=new Reverb(sampleRate,.12,.48,.5);this.glitch=new NotepatGlitch();
    this.roomWet=0;this.glitchWet=0;this.setting={room:false,glitch:false};
    this.port.onmessage=e=>{this.setting=e.data};
  }
  process(inputs,outputs){
    const src=inputs[0][0],out=outputs[0][0],k=1-Math.exp(-1/(sampleRate*.009));
    for(let i=0;i<out.length;i++){
      this.roomWet+=k*(Number(this.setting.room)-this.roomWet);
      this.glitchWet+=k*(Number(this.setting.glitch)-this.glitchWet);
      let v=src?.[i]||0;
      if(this.glitchWet>.0001){
        this.glitch.process(v,v,Math.round(sampleRate/2500),6,.30,this.glitchWet*.92);
        v=this.glitch.left;
      }
      const reverbed=this.room.processSample(v*this.roomWet);
      out[i]=v+reverbed-v*this.roomWet;
    }
    return true;
  }
}
class MixFeatures extends AudioWorkletProcessor {
  constructor(){super();this.lp=0;this.prev=0;this.low=0;this.high=0;this.peak=0;this.count=0;}
  process(inputs,outputs) {
    const input=inputs[0],out=outputs[0],len=out[0].length;
    for(let ch=0;ch<out.length;ch++)if(input[ch])out[ch].set(input[ch]);
    const lowK=1-Math.exp(-2*Math.PI*155/sampleRate);
    for(let i=0;i<len;i++){
      const v=((input[0]?.[i]||0)+(input[1]?.[i]||0))*.5;
      this.lp+=lowK*(v-this.lp);this.low+=this.lp*this.lp;
      const d=v-this.prev;this.high+=d*d;this.prev=v;this.peak=Math.max(this.peak,Math.abs(v));
    }
    this.count+=len;
    if(this.count>=sampleRate/160){
      this.port.postMessage({frame:currentFrame+len,low:Math.min(1,Math.sqrt(this.low/this.count)*5),
        high:Math.min(1,Math.sqrt(this.high/this.count)*20),peak:Math.min(1,this.peak*1.8)});
      this.count=0;this.low=this.high=this.peak=0;
    }
    return true;
  }
}
registerProcessor('oskie-track-fx',TrackFx);
registerProcessor('oskie-mix-features',MixFeatures);

// Three independent sample heads share one beat counter. A cut changes the
// phrase choices, while the counter and the tails of the outgoing notes continue.
class BreakSequencer extends AudioWorkletProcessor {
  static get parameterDescriptors(){return [{name:'bpm',defaultValue:180,minValue:20,maxValue:400,automationRate:'k-rate'}];}
  constructor(){
    super();this.bank=null;this.startFrame=Infinity;this.beat=0;this.step=-1;this.scene=0;
    this.state=1;this.visit=0;this.pattern=0;
    this.subPhase=0;this.subHz=42;this.subLevel=0;
    this.heads=Array.from({length:3},()=>({pos:0,old:0,rate:1,oldRate:1,amp:0,oldAmp:0,fade:1,end:0,oldEnd:0}));
    this.port.onmessage=({data:d})=>{
      if(d.type==='bank')this.bank=d.bank;
      if(d.type==='start'){this.startFrame=d.frame;this.beat=d.beat;this.state=d.seed||1;}
      if(d.type==='scene'){this.scene=d.index;this.visit++;this.pattern=this.rand();}
    };
  }
  rand(){this.state=(Math.imul(this.state,1664525)+1013904223)>>>0;return this.state/4294967296;}
  trigger(i,cell,amp,rate=1){
    const h=this.heads[i];h.old=h.pos;h.oldRate=h.rate;h.oldAmp=h.amp;h.oldEnd=h.end;
    h.pos=cell*sampleRate/12;h.end=(cell+1)*sampleRate/12;h.rate=rate;
    if(i===1){this.subHz=36.7*rate;this.subLevel=amp*.25;}h.amp=amp;h.fade=0;
  }
  next(step){
    const s=step%16,bar=Math.floor(step/16),section=Math.floor(bar/4)%4,scene=this.scene;
    const barStart=16*((bar+scene+Math.floor(this.pattern*4))%12);
    const fills=(s>=12 && (bar+scene)%4===3);
    const kicks=[0,7,10,14],snares=[4,12],ghosts=[3,9,15],hats=[2,6,8,15];
    const pick=a=>a[Math.floor(this.rand()*a.length)];
    let cell=s;
    if(s===0)cell=0;
    else if(s===4||s===12)cell=pick(snares);
    else if(fills || this.rand()<.10+.025*scene)cell=pick(this.rand()<.4?kicks:ghosts);
    else if(s%2===0 && section===2)cell=pick(hats);
    this.trigger(0,barStart+cell,s===0||s===4||s===12?.98:.50+.35*this.rand(),fills?.90+.25*this.rand():1);
    const bassGrid=[0,3+(scene%2),6,10+(scene%2),14];
    if(bassGrid.includes(s) || (fills && this.rand()<.33)){
      const intervals=[0,0,0,3,5,7,-5];const semi=pick(intervals)+(section===3?-5:0)+(scene%3-1)*2;
      this.trigger(1,barStart+pick(bassGrid),.77+.17*this.rand(),2**(semi/12));
    }
    if(s%4===scene%4 || this.rand()<.12+section*.035){
      this.trigger(2,barStart+pick([1,7,9,15]),.5+.45*this.rand(),2**((pick([-7,0,3,7,12])+scene%3)/12));
    } else if(s%4===0)this.trigger(2,barStart+s,.15,.7);
    if(s===0)this.port.postMessage({type:'phrase',scene,visit:this.visit,bar,section,signature:this.state});
  }
  process(_,outputs,params){
    if(!this.bank)return true;
    const count=outputs[0][0].length,inc=params.bpm[0]/(60*sampleRate),fadeStep=1/(.004*sampleRate);
    for(let n=0;n<count;n++){
      if(currentFrame+n<this.startFrame)continue;
      const step=Math.floor(this.beat*4);
      if(step!==this.step){this.next(step);this.step=step;}
      this.beat+=inc;
      for(let i=0;i<3;i++){
        const h=this.heads[i],pcm=this.bank[i],end=pcm.length;
        if(h.pos>=end)h.pos=end-1;
        const j=Math.floor(h.pos),v=pcm[j]+(pcm[(j+1)%end]-pcm[j])*(h.pos-j);
        let out=v*h.amp*Math.max(0,Math.min(1,(h.end-h.pos)/(sampleRate*.007)));
        if(i===1){
          this.subPhase+=this.subHz/sampleRate;if(this.subPhase>=1)this.subPhase--;
          out+=Math.sin(this.subPhase*6.2831853)*this.subLevel;
          this.subLevel*=.99997;
        }
        if(h.fade<1){if(h.old>=end)h.old=end-1;out=pcm[Math.floor(h.old)]*h.oldAmp*Math.max(0,Math.min(1,(h.oldEnd-h.old)/(sampleRate*.007)))*(1-h.fade)+out*h.fade;
          h.old+=h.oldRate;h.fade=Math.min(1,h.fade+fadeStep);}
        outputs[i][0][n]=out;h.pos=Math.min(h.end,h.pos+h.rate);
      }
    }
    return true;
  }
}
registerProcessor('oskie-break-sequencer',BreakSequencer);
