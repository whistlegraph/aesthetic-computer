// A merry of the Silver Room singers on the reading stand.
import { BOWL_TABLET as at } from './glass.mjs';
import {painter} from './panel.mjs';
import {paintTapeStrings,releasedTimeString} from '../system/public/aesthetic.computer/lib/pitch-string.mjs';
import { model } from './paint.mjs';
import { keyOf } from './textures.mjs';

export const singers = Object.freeze(['ada','bea','june','ruth']);
export const tabletKey = keyOf('fn:bowl-ada:256');
const tilt = 34 * Math.PI / 180;
const face = (x, up, depth) => [x, at.y + up * Math.cos(tilt) + depth * Math.sin(tilt), up * Math.sin(tilt) - depth * Math.cos(tilt)];

const screenWidth = .824, screenHeight = screenWidth * 9 / 16, glassDepth = .019;
const center = face(0, 0, glassDepth);
export const tabletFace = {
  id: 'bowl-ada', label: 'mo8 !ada !bea !june !ruth', x: at.x, y: center[1], z: at.z + center[2],
  pitch: 34, w: screenWidth, h: screenHeight, cols: 256, rows: 144, texturedFace: true, completes: true,
};

function rim(w, h, depth) {
  const points = [], r = .044;
  for (const [cx, cy, start] of [[1,1,0], [-1,1,90], [-1,-1,180], [1,-1,270]]) {
    for (let i = 0; i <= 4; i++) {
      const a = (start + 90 * i / 4) * Math.PI / 180;
      points.push(face(cx * (w/2-r) + r*Math.cos(a), cy * (h/2-r) + r*Math.sin(a), depth));
    }
  }
  return points;
}

export function tabletMeshes(texture = tabletKey) {
  const stand = model(({box, tri, quad}) => {
    box(0,.035,0,.63,.07,.55,0x555465,0x373848,0x73727d);
    box(0,.48,0,.55,.84,.47,0xbab7ae,0x96949a,0xd8d3c9);
    box(0,.915,0,.58,.05,.50,0xcec9c0,0x98959b,0xe9e1cf);
    box(0,1.005,.042,.18,.15,.13,0x535564,0x3a3b48,0x7c8290);
    const front=rim(.90,.54,.018), back=rim(.90,.54,-.018);
    for (let i=0;i<front.length;i++) {
      const j=(i+1)%front.length;
      tri(face(0,0,.018),front[j],front[i],0x171821);
      tri(face(0,0,-.018),back[i],back[j],0x81858e);
      quad(front[i],front[j],back[j],back[i],0xb8bcc4);
    }
  });
  const screen = model(({quad}) => {
    const w=screenWidth/2, h=screenHeight/2, d=glassDepth;
    quad(face(-w,h,d),face(w,h,d),face(w,-h,d),face(-w,-h,d),0xffffff,
      {texture,uv:[[1,0],[0,0],[0,1],[1,1]]});
  });
  return {stand,screen};
}

const loop = 8;
const railHeight = height => Math.min(height,Math.max(3,Math.round(height*.075)));
const pictureRows = tabletFace.rows - railHeight(tabletFace.rows);
const phase = t => ((t % loop) + loop) % loop;
const loadingFilms = new Map();
async function loadFilm(singer) {
  const {loadBakedTape} = await import('./lib/baked-tape.mjs');
  if (!loadingFilms.has(singer)) loadingFilms.set(singer,loadBakedTape(singer).finally(()=>loadingFilms.delete(singer)));
  return loadingFilms.get(singer);
}
async function loadSong(context, signal, singer) {
  const res = await fetch(new URL('./sounds/silver-room-'+singer+'.wav', import.meta.url), {signal});
  if (!res.ok) throw Error('Silver Room audio '+res.status);
  return context.decodeAudioData(await res.arrayBuffer());
}

const worklets = new WeakMap();
function setupPitch(audio) {
  if (!audio.audioWorklet || worklets.has(audio)) return;
  worklets.set(audio,'loading');
  audio.audioWorklet.addModule(new URL('./tablet-voice.mjs',import.meta.url)).then(
    ()=>worklets.set(audio,'ready'),()=>worklets.set(audio,'unavailable'));
}
export function tabletPlayer(getMix, filmLoader=loadFilm, songLoader=loadSong, {sequence=singers, location=at, level=.42}={}) {
  const cache = new Map(), voices = new Set();
  let current, frame=-1, output, mapping, lastTime=0, source, gain, pan;
  let anchor=0, started=0, speed=1, shift=0, finger=null, originY=0, lastX=-1;
  let processor, loadedBuffer, originX=0, gripTime=0, railDrag=false, dy=0, dx=0, release=null, drawing=0;
  const clock = () => (getMix?.()?.clock?.() ?? Date.now()) / 1000;
  const segment = t => ((Math.floor(t/loop)%sequence.length)+sequence.length)%sequence.length;
  function prepare(index, audio) {
    let item = cache.get(index);
    if (!item) {
      item = {index, request:new AbortController()};
      cache.set(index,item);
    }
    const {signal} = item.request;
    if (!item.film && performance.now() >= (item.retryFilm || 0)) {
      item.film = filmLoader(sequence[index],signal).then(clip => {
        if (!signal.aborted) item.clip = clip;
      }).catch(()=>{item.film=null;item.retryFilm=performance.now()+2000;});
    }
    if (audio && !item.audio && performance.now() >= (item.retryAudio || 0)) {
      item.audio = songLoader(audio,signal,sequence[index]).then(buffer=>{
        if (!signal.aborted) item.buffer=buffer;
      }).catch(()=>{item.audio=null;item.retryAudio=performance.now()+2000;});
    }
    return item;
  }
  function disconnect(voice) {
    voice.onended=null;voice.disconnect();voice.envelope.disconnect();voices.delete(voice);
  }
  function stopVoice(fade) {
    if (!source) return;
    const old=source; source=null;
    if (!fade) {old.stop();disconnect(old);return;}
    const now=getMix().audio.currentTime;
    old.envelope.gain.cancelAndHoldAtTime(now);
    old.envelope.gain.linearRampToValueAtTime(0,now+.008);
    old.stop(now+.009);
  }
  function play(offset, rate) {
    const mix=getMix?.(), audio=mix?.audio;
    stopVoice(true);
    anchor=lastTime=phase(offset); speed=rate; started=audio?.currentTime ?? 0;
    if (!current?.buffer || !audio || !gain) return;
    if (processor) {
      const message={type:'seek',offset:anchor,at:started,octaves:Math.log2(rate)};
      if(loadedBuffer!==current.buffer) {
        loadedBuffer=current.buffer;
        message.pcm=loadedBuffer.getChannelData(0).slice();
        message.hz=loadedBuffer.sampleRate;
      }
      processor.port.postMessage(message,message.pcm?[message.pcm.buffer]:[]);
      return;
    }
    const voice=audio.createBufferSource(), envelope=audio.createGain();
    voice.buffer=current.buffer;voice.loop=true;voice.playbackRate.value=rate;
    voice.envelope=envelope;voice.connect(envelope).connect(gain);
    envelope.gain.setValueAtTime(0,started);
    envelope.gain.linearRampToValueAtTime(1,started+.008);
    voice.onended=()=>disconnect(voice);
    voices.add(voice);source=voice;voice.start(started,anchor);
  }
  function position(now) {return phase(anchor+(now-started)*(processor?1:speed));}
  function stopSound() {
    if(processor){processor.onprocessorerror=null;processor.port.postMessage({type:'stop'});processor.disconnect();processor.port.close();}
    processor=loadedBuffer=null;
    source=null;
    for(const voice of voices){voice.stop();disconnect(voice);}
    gain?.disconnect();if(pan && pan!==getMix()?.output)pan.disconnect();
    gain=pan=null;
  }
  function leave() {
    if (!cache.size) return;
    stopSound();
    for(const item of cache.values())item.request.abort();
    cache.clear();current=output=mapping=null;finger=null;frame=-1;shift=0;speed=1;release=null;dx=dy=0;
  }
  function act({event}) {
    if (!current || !current.clip) return;
    if (event.is('touch') && finger===null) {
      gripTime=lastTime;
      railDrag=event.y>=pictureRows;
      finger=event.pointer;originX=event.x;originY=event.y;lastX=-1;dx=dy=0;release=null;drawing++;
    }
    if(finger===null || finger!==event.pointer)return;
    const now=getMix?.()?.audio?.currentTime ?? 0;
    if(event.is('lift')) {
      finger=null;
      const at=source || processor ? position(now) : lastTime;
      shift=current.index*loop+at-clock();
      release={at:performance.now()};drawing++;
      if(processor) {
        processor.port.postMessage({type:'release'});
        anchor=at;started=now;speed=1;
      } else play(at,1);
    } else if((event.is('touch') || event.is('draw')) && event.x>=0 && event.y>=0) {
      const nextX=(event.x-originX)/(tabletFace.cols-1);
      const nextY=railDrag?0:(event.y-originY)/(pictureRows-1);
      if(dx!==nextX || dy!==nextY)drawing++;
      dx=nextX;dy=nextY;
      const bend=railDrag?0:Math.max(-1,Math.min(1,(originY-event.y)/(tabletFace.rows/2)));
      const rate=2**bend;
      if(event.x!==lastX) {
        lastX=event.x;
        const target=railDrag ? Math.min(1,lastX/(tabletFace.cols-1))*(loop-1/144) : gripTime+dx*loop;
        play(target,rate);
      } else if(rate!==speed) {
        anchor=source || processor ? position(now) : lastTime;started=now;speed=rate;
        if(processor)processor.port.postMessage({type:'bend',octaves:bend});
        else if(source)source.playbackRate.setValueAtTime(rate,now);
      }
    }
  }
  function update(active,distance) {
    if(!active || distance>16){leave();return;}
    const mix=getMix?.(), audio=distance<12 && mix?.ready ? mix.audio : null;
    if(audio)setupPitch(audio);
    const time=clock()+shift, index=finger===null ? segment(time) : current.index;
    const item=prepare(index,audio);
    const next=(index+1)%sequence.length;
    if(item.clip)prepare(next,audio);
    for(const [key,entry] of cache)if(key!==index && key!==next && entry!==current){
      entry.request.abort();cache.delete(key);
    }
    if(!audio && gain)stopSound();
    const changed=item.clip && (!audio || item.buffer) && current!==item;
    if(changed) {
      current=item;frame=-1;
      if(!item.rgba){item.rgba=new Uint8Array(item.clip.width*item.clip.height*4);item.words=new Uint32Array(item.rgba.buffer);}
      if(source)stopVoice(true);
      lastTime=phase(time);
    }
    if(!current)return;
    if(audio && current.buffer && (!source && !processor || changed || (!processor && worklets.get(audio)==='ready'))) {
      if(!gain){gain=audio.createGain();gain.gain.value=0;pan=mix.positionedOutput(location,1.25);gain.connect(pan);}
      if(!processor && worklets.get(audio)==='ready'){
        processor=new AudioWorkletNode(audio,'rax-tablet-voice',{numberOfInputs:0,numberOfOutputs:1,outputChannelCount:[1]});
        processor.onprocessorerror=()=>{
          worklets.set(audio,'unavailable');
          if(processor){processor.disconnect();processor.port.close();processor=loadedBuffer=null;}
        };
        processor.connect(gain);
      }
      play(finger===null ? phase(time) : lastTime,finger===null ? 1 : speed);
    }
    if(gain)gain.gain.setTargetAtTime(level*Math.min(1,(12-distance)/3),audio.currentTime,.06);
    if(source || processor){
      const stamp=audio.getOutputTimestamp?.();
      const heard=stamp?.performanceTime ? stamp.contextTime+(performance.now()-stamp.performanceTime)/1000 : audio.currentTime;
      lastTime=position(Math.max(started,heard));
    } else if(finger===null) lastTime=phase(time);
  }
  function paint(pixels,w,h) {
    if (!current)return false;
    const {clip,rgba}=current, f=clip.indexAt(phase(lastTime));
    const weight=finger!==null ? 1 : release ? releasedTimeString(release,performance.now()) : 0;
    if (frame===f && output===pixels && drawing===mapping.drawing && weight===mapping.weight)return false;
    if(output!==pixels) {
      output=pixels;
      mapping={pen:painter(w,h,pixels),dst:new Uint32Array(pixels.buffer,pixels.byteOffset,w*h),
        x:Uint16Array.from({length:w},(_,x)=>Math.floor((x+.5)*clip.width/w))};
    }
    clip.decode(f,rgba); frame=f;
    const src=current.words, {dst,x:columns}=mapping;
    for(let y=0;y<h;y++) {
      const row=Math.min(clip.height-1,Math.floor((y+.5)*clip.height/h))*clip.width;
      for(let x=0;x<w;x++) dst[y*w+x]=src[row+columns[x]];
    }
    const {ink}=mapping.pen;
    const rail=railHeight(h), top=h-rail;
    paintTapeStrings(ink,w,top,.5+(originX/(tabletFace.cols-1)-.5)*weight,
      .5+(Math.min(originY,pictureRows-1)/(pictureRows-1)-.5)*weight,dx*weight,dy*weight);
    const y=top+Math.floor(rail/2), head=Math.round((w-1)*phase(lastTime)/loop);
    ink(255,51,68).box(0,y-1,w,3);
    ink(255).box(head,top,1,rail);
    mapping.drawing=drawing;mapping.weight=weight;
    if(release && !weight)release=null;
  }
  paint.aspect = 16/9;
  paint.hz = d => d<3 ? 144 : d<7 ? 60 : 24;
  return {update,paint,leave,act,get singer(){return current && sequence[current.index];}};
}
