// Two seconds of the pane's post-effects output, in audio-clock order.
export const trailHz=80, trailSize=160, trailStorage=512;
// Within the first 16 ms draw individual cycles, then expand to a phrase envelope.
export const cyclePoints=96, cycleSeconds=.016;
const readingsPerBin=96;
export const visibleBins=trailSize/2;
const details=new WeakMap();
export function waveDetail(score,time,rate,trail) {
  const pcm=score.waveSamples;
  if (!pcm?.length) return;
  let row=details.get(score);
  if (!row) {row=new Uint8Array(cyclePoints*4);details.set(score,row);}
  const n=pcm.length, position=time*n/score.duration, travel=rate*n/score.duration;
  for(let i=0;i<cyclePoints;i++) {
    const age=i*cycleSeconds/(cyclePoints-1);
    const ahead=pcm[((Math.floor(position+age*travel)%n)+n)%n];
    const played=trail?.sample ? trail.sample(age) : pcm[((Math.floor(position-age*travel)%n)+n)%n];
    row[i*4]=Math.round(127.5*(1+Math.max(-1,Math.min(1,ahead))));
    row[i*4+1]=Math.round(127.5*(1+Math.max(-1,Math.min(1,played))));
  }
  return row;
}
export function connectWaveTrail(source) {
  const context=source.context;
  const analyser=context.createAnalyser();
  analyser.fftSize=4096;
  source.connect(analyser);
  const samples=new Float32Array(analyser.fftSize);
  const fine=new Float32Array(trailStorage*readingsPerBin);
  let fineHead=0;
  function sample(age) {
    if (!trail.length) return 0;
    const index=fineHead+readingsPerBin-Math.round(age*trailHz*readingsPerBin);
    return fine[((index%fine.length)+fine.length)%fine.length];
  }
  const pixels=new Uint8Array(trailStorage*4);
  const trail={source,pixels,head:0,length:0,version:0,read,close,sample};
  let previous, first, visible;
  function close() {source.disconnect(analyser); analyser.disconnect();}
  function read(audibleTime) {
    const bin=Math.floor(context.currentTime*trailHz);
    const audible=Math.min(bin,Math.floor(audibleTime*trailHz));
    if (!Number.isFinite(audible)) return trail;
    fineHead=Math.min(bin*readingsPerBin,Math.floor(audibleTime*trailHz*readingsPerBin))-1;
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
      for(let j=0;j<readingsPerBin;j++){
        const i=start+Math.floor(j*(stop-start)/readingsPerBin);
        fine[slot*readingsPerBin+j]=samples[i] || 0;
      }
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
