import {sets} from './sets.mjs';
import {concertAudio} from './concert-audio.mjs';
// Reveal the existing AC profiler pixels behind the game surface.
function revealChart(layer){
  const box=window.acReleaseMeter,host=layer.parentElement;
  if(!host)return;
  const key=[box,host.clientWidth,host.clientHeight,layer.offsetTop].join('|');
  if(layer.dataset.chart===key)return;
  layer.dataset.chart=key;
  if(!Array.isArray(box)){layer.style.clipPath='';return;}
  const x=box[0]*host.clientWidth,y=box[1]*host.clientHeight-layer.offsetTop,
    r=x+box[2]*host.clientWidth,b=y+box[3]*host.clientHeight;
  layer.style.clipPath=`polygon(evenodd,0 0,100% 0,100% 100%,0 100%,0 0,${x}px ${y}px,${x}px ${b}px,${r}px ${b}px,${r}px ${y}px,${x}px ${y}px,0 0)`;
}
let live=null;
function close(run){
  if(live!==run)return;
  live=null;cancelAnimationFrame(run.raf);
  window.acOskieRenderSample?.(null);
  removeEventListener('message',run.message);removeEventListener('keydown',run.key,true);
  run.layer.remove();run.label?.remove();
  removeEventListener('ac-merry-tempo',run.tempo);
  run.rack?.stop();void run.audio.close();
}
async function start(marker){
  const host=marker.closest('#content').parentElement;
  const layer=document.createElement('div');
  layer.id='oskie-cut-stage';
  layer.style.cssText='position:absolute;z-index:3;inset:3px 0 0;overflow:hidden;background:#101022';
  host.append(layer);
  const label=marker.closest('#content').querySelector('[data-ac-hud-slot]');
  if(label){
    label.id=label.dataset.acHudSlot;
    label.style.touchAction='none';label.style.position='absolute';label.style.zIndex='5';label.style.pointerEvents='auto';
    const style=document.createElement('style');
    style.textContent='#oskie-cut-label canvas {width:100%;height:100%;image-rendering:pixelated}';
    layer.append(style);host.append(label);
  }
  const orders=new Map();
  const set=marker.dataset.cutsSet || 'oskie-cuts';
  layer.dataset.set=set;
  const run=live={layer,label,orders,set,audio:new AudioContext({latencyHint:"interactive"}),raf:0,source:null};
  let showing=null, standby=null,sceneList,seconds,initialCycle,lastMarker=performance.now();
  function updateOrder(mark){
    const cycle=Number(mark.dataset.cutsCycle);
    orders.set(cycle,mark.dataset.cutsOrder.split(','));
    orders.set(cycle+1,mark.dataset.cutsNext.split(','));
    orders.delete(cycle-2);
  }
  updateOrder(marker);
  run.updateOrder=mark=>{
    updateOrder(mark);
    const bpm=Number(mark.dataset.cutsBpm);
    if(run.rack?.beatMode && bpm && bpm!==run.rack.bpm)run.tempo({detail:{bpm}});
  };
  run.tempo=e=>{if(live===run){run.rack?.setBpm(e.detail.bpm);layer.dataset.bpm=String(e.detail.bpm);}};
  addEventListener('ac-merry-tempo',run.tempo);
  const prepare=name=>{
    const info=sceneList.get(name),f=document.createElement('iframe');
    f.title=info.title;f.allow='autoplay; gamepad';f.src='/oskie/?score='+name+'&pixelScale=2&fps&cue&renderer=webgpu';
    f.style.cssText='position:absolute;inset:0;width:100%;height:100%;border:0;opacity:0;pointer-events:none';
    layer.append(f);
    standby={name,frame:f,ready:false};
  };
  run.key=e=>{
    if(!e.repeat && /^(Digit[1-3]|Key[RGH])$/.test(e.code)){run.rack?.key(e.code);e.preventDefault();}
  };
  addEventListener('keydown',run.key,true);
  run.message=event=>{
    if(event.origin===location.origin && event.source===showing?.frame.contentWindow && event.data?.type==='oskie-fx-key'){
      run.rack?.key(event.data.code);return;
    }
    if(event.origin!==location.origin || event.data?.type!=='oskie-fps')return;
    const sample=event.data.sample;
    if(event.source===standby?.frame.contentWindow && sample?.type==='first-frame'){
      standby.ready=Number.isFinite(sample.audioFrame);standby.sample=sample;
    }else if(event.source===showing?.frame.contentWindow && sample?.type==='frame-stats'){
      window.acOskieRenderSample?.({...sample,fx:run.rack?.status()});
      if(run.rack?.phrase)layer.dataset.phrase=JSON.stringify(run.rack.phrase);
    }
  };
  addEventListener('message',run.message);
  const tick=()=>{
    if(live!==run)return;
    if(document.querySelector('#content [data-cuts-epoch]'))lastMarker=performance.now();
    if(performance.now()-lastMarker>650){close(run);return;}
    if(!run.hudCheckAt || performance.now()-run.hudCheckAt>800){
      run.hudCheckAt=performance.now();
      if(!window.acReleaseMeter)window.acFpsHud?.(true);
    }
    revealChart(layer);
    if(sceneList){
      const graphBeat=Math.floor(Math.max(0,run.rack.scoreAt(run.audio.currentTime))/seconds);
      const sounding=orders.get(initialCycle+Math.floor(graphBeat/sceneList.size))?.[graphBeat%sceneList.size];
      if(sounding && run.fxBeat!==graphBeat){run.rack.preset(sceneList.get(sounding).preset);run.fxBeat=graphBeat;}
      const sec=Math.max(0,run.rack.scoreAt(run.rack.audibleTime()));
      const beat=Math.floor(sec/seconds),slot=beat%sceneList.size;
      const cycle=initialCycle+Math.floor(beat/sceneList.size);
      const order=orders.get(cycle);
      if(!order){run.raf=requestAnimationFrame(tick);return;}
      const name=order[slot];
      if(standby && run.rack.latest && (!standby.ready || seconds-(sec%seconds)<.075)
        && (!standby.refreshed || performance.now()-standby.refreshed>24)){
        standby.refreshed=performance.now();
        standby.frame.contentWindow.postMessage({type:'oskie-audio',audio:run.rack.forDisplay(),refresh:true},location.origin);
      }
      if(!standby)prepare(name);
      if(standby.name===name && standby.ready){
        const old=showing;showing=standby;standby=null;
        showing.frame.style.opacity='1';showing.frame.style.pointerEvents='auto';
        showing.frame.contentWindow.postMessage({type:'oskie-play',audio:run.rack.forDisplay()},location.origin);
        old?.frame.remove();
        layer.dataset.scene=name;
        layer.dataset.cycle=String(cycle);
        layer.dataset.order=order.join(',');
        window.signal?.({type:'oskie-cut',name:layer.dataset.scene});
        window.acOskieRenderSample?.({...showing.sample,fx:run.rack.status()});
        layer.dataset.lateMs=String(Math.round((sec%seconds)*1000/(run.rack.beatMode ? run.rack.bpm/60 : 1)));
        prepare(order[(slot+1)%order.length]);
      }else if(standby.name!==name && showing?.name!==name){
        standby.frame.remove();prepare(name);
      }
    }
    const audio=run.rack.forDisplay();
    if(audio && showing && audio.frame!==showing.audioFrame){
      showing.audioFrame=audio.frame;
      showing.frame.contentWindow.postMessage({type:'oskie-audio',audio},location.origin);
    }
    run.raf=requestAnimationFrame(tick);
  };
  try{
    const [list,rack]=await Promise.all([sets[set].map(name=>({name,title:name})),concertAudio(run.audio,set)]);
    run.rack=rack;
    await run.audio.resume();
    if(live!==run)return;
    const current=document.querySelector('#content [data-cuts-epoch]') || marker;
    const epoch=Number(current.dataset.cutsEpoch);
    initialCycle=Number(current.dataset.cutsCycle);updateOrder(current);
    seconds=Number(marker.dataset.cutsSeconds);
    const bpm=Number(current.dataset.cutsBpm);
    const elapsed=Math.max(0,(Date.now()-epoch)/1000)*(bpm ? bpm/60 : 1);
    const at=run.audio.currentTime+.035;
    rack.start(at,elapsed,bpm);layer.dataset.bpm=String(rack.bpm);
    sceneList=new Map(list.map((entry,preset)=>[entry.name,{...entry,preset}]));tick();
  }catch(error){console.warn('Oskie tour:',error.message);close(run);}
}
export function mount(){
  if(localStorage.getItem('ac:fps-hud')===null)window.acFpsHud?.(true);
  const marker=document.querySelector('#content [data-cuts-epoch]');
  if(marker && live && (marker.dataset.cutsSet || "oskie-cuts")!==live.set)close(live);
  if(marker && !live){
    window.acFpsHud?.(true);
    void start(marker);
  }else if(marker && live){
    live.updateOrder(marker);
    if(live.layer.dataset.scene)
    window.signal?.({type:'oskie-cut',name:live.layer.dataset.scene});
  }
  const solo=document.querySelector('#content iframe');
  if(solo)revealChart(solo);
}
export function recordConcert(ms){if(!live?.rack)throw Error('Merry audio is not running');return live.rack.record(ms);}
addEventListener('pagehide',()=>{if(live)close(live);});
