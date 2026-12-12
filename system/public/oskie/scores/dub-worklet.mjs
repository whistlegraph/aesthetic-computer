import {DubVoice} from './dub-voice.mjs';
import {SatinVoice} from './satin-voice.mjs';
class DubSequencer extends AudioWorkletProcessor {
  static get parameterDescriptors(){return [{name:'bpm',defaultValue:120,minValue:20,maxValue:400,automationRate:'k-rate'}];}
  constructor(options){
    super();const Voice=options?.processorOptions?.set==="satin"?SatinVoice:DubVoice;
    this.voice=new Voice(sampleRate,1);this.voice.setScene(0);
    this.startFrame=Infinity;this.beat=0;this.lastBar=-1;this.values=new Float64Array(3);
    this.port.onmessage=({data:d})=>{
      if(d.type==='start'){this.startFrame=d.frame;this.beat=d.beat;this.voice.seed=d.seed;}
      if(d.type==='scene')this.voice.setScene(d.index);
    };
  }
  process(_,outputs,params){
    const bpm=params.bpm[0],inc=bpm/(60*sampleRate);
    for(let i=0;i<outputs[0][0].length;i++){
      if(currentFrame+i<this.startFrame)continue;
      this.voice.sample(this.beat,bpm,this.values);
      for(let ch=0;ch<3;ch++)outputs[ch][0][i]=this.values[ch];
      this.beat+=inc;
    }
    const bar=Math.floor(this.beat/4);
    if(bar!==this.lastBar){this.lastBar=bar;this.port.postMessage({type:'phrase',scene:this.voice.scene,bar,visit:this.voice.visit,signature:this.voice.seed});}
    return true;
  }
}
registerProcessor('oskie-dub-sequencer',DubSequencer);
