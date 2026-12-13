// Two views of the same mono recording: the complete phrase and a magnified
// scrolling scope. Both look up the playhead supplied by the tablet transport.
const recordings = new WeakMap();
function recording(signal) {
  if (!recordings.has(signal)) {
    const pending = fetch(new URL('./sounds/bowl-groove.wav',import.meta.url),{signal})
      .then(async response => {
        if (!response.ok) throw Error('Bowl groove '+response.status);
        const bytes = await response.arrayBuffer();
        // The companion bake writes a 44-byte PCM16 mono WAVE header.
        return {samples:new Int16Array(bytes,44), rate:new DataView(bytes).getUint32(24,true)};
      }).catch(error => {recordings.delete(signal);throw error;});
    recordings.set(signal,pending);
  }
  return recordings.get(signal);
}
export async function grooveAudio(context,signal) {
  const {samples,rate} = await recording(signal);
  const buffer = context.createBuffer(1,samples.length,rate), channel = buffer.getChannelData(0);
  for (let i=0; i<samples.length; i++) channel[i]=samples[i]/32768;
  return buffer;
}
export async function grooveFilm(_name,signal) {
  const {samples,rate} = await recording(signal);
  return waveformClip(samples,rate);
}
export function waveformClip(samples,rate) {
  const width=256, height=135, seconds=samples.length/rate, fps=120;
  const overview=new Float32Array(width);
  for(let i=0;i<samples.length;i++) {
    const x=Math.floor(i*width/samples.length);
    overview[x]=Math.max(overview[x],Math.abs(samples[i])/32768);
  }
  const paper=new Uint8Array(width*height*4);
  for(let y=0;y<height;y++) for(let x=0;x<width;x++) {
    const i=4*(y*width+x), grid=x%16===0;
    paper.set([grid?38:19,grid?29:18,grid?57:36,255],i);
  }
  return {width,height,indexAt:t=>Math.floor(t*fps),decode(frame,pixels) {
    pixels.set(paper);
    const time=frame/fps, center=Math.floor(time*rate)%samples.length;
    const head=Math.floor((time%seconds)*width/seconds);
    for(let x=0;x<width;x++) {
      const start=center+(x-width/2)*16;
      let low=0,high=0;
      for(let n=0;n<16;n++) {
        const v=samples[(start+n+samples.length)%samples.length]/32768;
        low=Math.min(v,low);high=Math.max(v,high);
      }
      const line=(top,bottom,r,g,b)=>{
        for(let y=top;y<=bottom;y++) {
          const i=4*(y*width+x);
          pixels[i]=r;pixels[i+1]=g;pixels[i+2]=b;
        }
      };
      const heard=x<width/2, peak=Math.round(overview[x]*21);
      line(106-peak,106+peak,x<=head?250:72,x<=head?86:125,x<=head?113:161);
      line(51-Math.round(high*53),51-Math.round(low*53),heard?255:69,heard?74:228,heard?105:208);
      if(x===width/2) line(12,87,255,205,161);
    }
  }};
}
