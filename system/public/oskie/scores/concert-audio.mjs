const roomMasks=[4,5,2,6,1,4,3,2,5], glitchMasks=[1,4,3,2,5,1,4,3,2];
export async function concertAudio(ctx,set='oskie-cuts') {
  const satin=set==='satin', dub=set==='undertow', synth=dub||satin;
  const names=satin?['kit','bass','keys']:dub?['kick','sub','chord']:['break','reese','metal'];
  await ctx.audioWorklet.addModule('/oskie/scores/concert-worklet.mjs');
  let buffers;
  if(synth)await ctx.audioWorklet.addModule('/oskie/scores/dub-worklet.mjs');
  else buffers=await Promise.all(names.map(async name=>{
    const res=await fetch('/oskie/scores/'+name+'.wav');
    if(!res.ok)throw Error('Missing '+name+' stem');
    return ctx.decodeAudioData(await res.arrayBuffer());
  }));
  const tap=new AudioWorkletNode(ctx,'oskie-mix-features',{outputChannelCount:[2]});
  const master=ctx.createGain();master.gain.value=.72;master.connect(tap);tap.connect(ctx.destination);
  const seq=new AudioWorkletNode(ctx,synth?'oskie-dub-sequencer':'oskie-break-sequencer',{processorOptions:{set},numberOfInputs:0,numberOfOutputs:3,outputChannelCount:[1,1,1]});
  if(buffers){
    const bank=buffers.map(b=>b.getChannelData(0).slice());
    seq.port.postMessage({type:'bank',bank},bank.map(data=>data.buffer));
  }
  const timeline=[];
  const tracks=names.map((name,i)=>{

    const fx=new AudioWorkletNode(ctx,'oskie-track-fx',{outputChannelCount:[1]});
    const pan=ctx.createPanner();
    Object.assign(pan,{channelCount:1,channelCountMode:'explicit',panningModel:'HRTF',distanceModel:'inverse',refDistance:1,maxDistance:60,rolloffFactor:1.4});
    seq.connect(fx,i,0);fx.connect(pan);pan.connect(master);
    return {name,fx,pan,room:false,glitch:false};
  });
  const history=[];
  const rack={tracks,selected:0,spatial:true,latest:null,cut:0,
    audibleTime(){
      const stamp=ctx.getOutputTimestamp();
      if(!stamp.performanceTime)return ctx.currentTime;
      return Math.max(ctx.currentTime-.25, Math.min(ctx.currentTime,
        stamp.contextTime+(performance.now()-stamp.performanceTime)/1000));
    },
    forDisplay(){
      // The frame crosses two window boundaries and then the compositor. Choose the
      // mixed audio expected at the speakers on the next refresh, from the same clock as the cuts.
      const target=performance.timeOrigin+performance.now()+12;
      let packet=history.at(-1);
      for(let i=history.length-1;i>=0;i--){packet=history[i];if(packet.outputAt<=target)break;}
      return packet && {...packet,bpm:this.bpm||180,musicBeat:this.beatMode?this.scoreAt(packet.sampleTime):this.scoreAt(packet.sampleTime)*3,sentAt:performance.timeOrigin+performance.now()};
    },
    record(ms){
      const destination=ctx.createMediaStreamDestination();tap.connect(destination);
      const recorder=new MediaRecorder(destination.stream,{mimeType:'audio/webm;codecs=opus'});
      const parts=[];recorder.ondataavailable=e=>parts.push(e.data);
      return new Promise((resolve,reject)=>{
        recorder.onerror=e=>reject(e.error);
        recorder.onstop=async()=>{
          tap.disconnect(destination);destination.stream.getTracks().forEach(t=>t.stop());
          resolve({start,bytes:[...new Uint8Array(await new Blob(parts).arrayBuffer())]});
        };
        const start=performance.timeOrigin+performance.now();recorder.start();setTimeout(()=>recorder.stop(),ms);
      });
    },
    start(at,offset,bpm){
      this.beatMode=!!bpm;this.bpm=bpm||180;
      timeline.push({at,pos:offset,rate:this.beatMode?this.bpm/60:1});
      seq.parameters.get('bpm').setValueAtTime(this.bpm,at);
      seq.port.postMessage({type:'start',frame:Math.round(at*ctx.sampleRate),beat:this.beatMode?offset:offset*3,
        seed:crypto.getRandomValues(new Uint32Array(1))[0]});
    },
    scoreAt(t){
      let seg=timeline[0];
      for(const next of timeline){if(next.at>t)break;seg=next;}
      return seg.pos+(t-seg.at)*seg.rate;
    },
    setBpm(value){
      if(!this.beatMode||value===this.bpm||!Number.isFinite(value))return;
      const at=ctx.currentTime;const pos=this.scoreAt(at);
      this.bpm=Math.max(20,Math.min(400,value));timeline.push({at,pos,rate:this.bpm/60});
      while(timeline.length>2 && timeline[1].at<at-.5)timeline.shift();
      seq.parameters.get('bpm').setValueAtTime(this.bpm,at);
    },
    preset(index){this.cut=index;seq.port.postMessage({type:"scene",index});tracks.forEach((t,i)=>{
      t.room=satin ? i===2 : !!(roomMasks[index]&(1<<i));t.glitch=satin ? false : dub ? i===2 && index%4===3 : !!(glitchMasks[index]&(1<<i));this.apply(t,i);
    });},
    apply(t,i){
      t.fx.port.postMessage({room:t.room,glitch:t.glitch});
      const angles=[-.35,.25,.95],angle=angles[i]*Math.cos(this.cut*.92+i);
      const x=this.spatial?Math.sin(angle):0,z=this.spatial?-Math.cos(angle):-1;
      t.pan.positionX.setTargetAtTime(x,ctx.currentTime,.025);
      t.pan.positionY.setTargetAtTime(this.spatial?(i-1)*.12:0,ctx.currentTime,.025);
      t.pan.positionZ.setTargetAtTime(z,ctx.currentTime,.025);
      t.pan.panningModel=this.spatial?'HRTF':'equalpower';
    },
    key(code){
      if(/^Digit[1-3]$/.test(code))this.selected=Number(code.at(-1))-1;
      else if(code==='KeyH'){this.spatial=!this.spatial;tracks.forEach((t,i)=>this.apply(t,i));}
      else if(code==='KeyR'||code==='KeyG'){const t=tracks[this.selected],key=code==='KeyR'?'room':'glitch';t[key]=!t[key];this.apply(t,this.selected);}
    },
    status(){const t=tracks[this.selected];return t.name+' '+(t.room?'R':'-')+(t.glitch?'G':'-')+(this.spatial?' H':' -');},
    stop(){seq.disconnect();seq.port.close();for(const t of tracks){t.fx.port.close();t.fx.disconnect();t.pan.disconnect();}tap.port.close();tap.disconnect();master.disconnect();},
  };
  seq.port.onmessage=({data})=>{if(data.type==='phrase')rack.phrase=data;};
  tap.port.onmessage=({data})=>{
    const stamp=ctx.getOutputTimestamp();
    const mapped=performance.timeOrigin+stamp.performanceTime+(data.frame/ctx.sampleRate-stamp.contextTime)*1000;
    rack.latest={...data,received:performance.timeOrigin+performance.now(),sampleTime:data.frame/ctx.sampleRate,
      outputAt:mapped,graphTime:ctx.currentTime};
    history.push(rack.latest);if(history.length>48)history.shift();
  };
  return rack;
}
