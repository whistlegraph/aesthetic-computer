// Two seconds of the pane's post-effects output, in audio-clock order.
export const trailHz=80, trailSize=160, trailStorage=512;
export function connectWaveTrail(source) {
  const context=source.context;
  const analyser=context.createAnalyser();
  analyser.fftSize=4096;
  source.connect(analyser);
  const samples=new Float32Array(analyser.fftSize);
  const pixels=new Uint8Array(trailStorage*4);
  const trail={source,pixels,head:0,length:0,version:0,read,close};
  let previous, first, visible;
  function close() {source.disconnect(analyser); analyser.disconnect();}
  function read(audibleTime) {
    const bin=Math.floor(context.currentTime*trailHz);
    const audible=Math.min(bin,Math.floor(audibleTime*trailHz));
    if (!Number.isFinite(audible)) return trail;
    if (bin===previous && audible===visible) return trail;
    // Save rendered bins promptly. Bluetooth/output latency can exceed the
    // analyser window, so select the audible end of the ring separately.
    const end=Math.round(context.currentTime*context.sampleRate);
    const oldest=end-samples.length;
    if (previous===undefined || bin<previous) {first=bin;previous=bin-1;}
    if (bin!==previous) analyser.getFloatTimeDomainData(samples);
    for(let b=Math.max(previous+1,bin-trailStorage+1);b<=bin;b++) {
      const start=Math.round((b-1)*context.sampleRate/trailHz)-oldest;
      const stop=Math.round(b*context.sampleRate/trailHz)-oldest;
      let lo=0,hi=0;
      for(let i=Math.max(0,start);i<Math.min(samples.length,stop);i++){
        const v=samples[i]; if(v<lo)lo=v; if(v>hi)hi=v;
      }
      const slot=b%trailStorage;
      pixels[slot*4]=Math.min(255,Math.round(255*Math.sqrt(-lo)));
      pixels[slot*4+1]=Math.min(255,Math.round(255*Math.sqrt(hi)));
    }
    trail.head=((audible%trailStorage)+trailStorage)%trailStorage;
    trail.length=Math.max(0,Math.min(trailSize,audible-Math.max(first,bin-trailStorage+1)+1));
    trail.version++;previous=bin;visible=audible;
    return trail;
  }
  return trail;
}
