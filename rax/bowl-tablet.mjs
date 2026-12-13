// Ada's eight-second Silver Room performance, on the reading stand by the bowl glass.
import { BOWL_TABLET as at } from './glass.mjs';
import { model } from './paint.mjs';
import { keyOf } from './textures.mjs';

export const tabletKey = keyOf('fn:bowl-ada:256');
const tilt = 34 * Math.PI / 180;
const face = (x, up, depth) => [x, at.y + up * Math.cos(tilt) + depth * Math.sin(tilt), up * Math.sin(tilt) - depth * Math.cos(tilt)];

const screenWidth = .824, screenHeight = screenWidth * 9 / 16, glassDepth = .019;
const center = face(0, 0, glassDepth);
export const tabletFace = {
  id: 'bowl-ada', label: '!ada', x: at.x, y: center[1], z: at.z + center[2],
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

export function tabletMeshes() {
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
      {texture:tabletKey,uv:[[1,0],[0,0],[0,1],[1,1]]});
  });
  return {stand,screen};
}

const loop = 8;
const phase = t => ((t % loop) + loop) % loop;
async function loadFilm() {
  const {loadBakedTape} = await import('./lib/baked-tape.mjs');
  return loadBakedTape('ada');
}
async function loadSong(context, signal) {
  const res = await fetch(new URL('./sounds/silver-room-ada.wav', import.meta.url), {signal});
  if (!res.ok) throw Error('Silver Room audio '+res.status);
  return context.decodeAudioData(await res.arrayBuffer());
}

export function tabletPlayer(getMix, filmLoader=loadFilm, songLoader=loadSong) {
  let visit, retained, nextTry=0, source, level, pan, start=0, audioVisit;
  let frame=-1, output, mapping, lastTime=0;
  const clock = () => (getMix?.()?.clock?.() ?? Date.now()) / 1000;
  let buffer, voiceGain, finger = null, position = 0, shift = 0;
  const voices = new Map();
  function fadeVoice() {
    if (!source) return;
    const now = getMix().audio.currentTime;
    voiceGain.gain.cancelAndHoldAtTime(now);
    voiceGain.gain.linearRampToValueAtTime(0, now + .008);
    source.stop(now + .009);
    source = voiceGain = undefined;
  }
  function playAt(offset, preview = false) {
    fadeVoice();
    if (!buffer || !level) return;
    const context = getMix().audio, now = context.currentTime;
    const voice = context.createBufferSource(), envelope = context.createGain();
    voice.buffer = buffer;
    voice.loop = true;
    voice.connect(envelope).connect(level);
    envelope.gain.setValueAtTime(0, now);
    envelope.gain.linearRampToValueAtTime(1, now + .008);
    voices.set(voice, envelope);
    voice.onended = () => {
      voices.delete(voice); voice.disconnect(); envelope.disconnect();
      if (source === voice) source = voiceGain = undefined;
    };
    voice.start(now, phase(offset));
    if (preview) {
      envelope.gain.setValueAtTime(1, now + .035);
      envelope.gain.linearRampToValueAtTime(0, now + .055);
      voice.stop(now + .056);
    }
    source = voice; voiceGain = envelope; start = now - offset;
  }
  function stopSound() {
    audioVisit?.abort(); audioVisit=undefined;
    for (const [voice, envelope] of voices) { voice.onended = null; voice.stop(); voice.disconnect(); envelope.disconnect(); }
    voices.clear();
    level?.disconnect();
    if (pan && pan !== getMix()?.output) pan.disconnect();
    buffer=source=voiceGain=level=pan=undefined;
  }
  function leave() {
    finger = null; shift = 0;
    if (!visit) return;
    stopSound(); visit=retained=output=mapping=undefined; frame=-1;
  }
  function act({event}) {
    if (event.is('touch') && finger === null) finger = event.pointer;
    if (finger === null || event.pointer !== finger) return;
    if (event.is('lift')) {
      finger = null;
      shift = position - clock();
      playAt(position);
    } else if ((event.is('touch') || event.is('draw')) && event.x >= 0) {
      const target = Math.min(1, event.x / (tabletFace.cols - 1)) * (loop - 1/144);
      if (event.is('draw') && target === position) return;
      position = lastTime = target;
      playAt(target, true);
    }
  }
  function update(active, distance) {
    if (!active || distance>16) { leave(); return; }
    const mix=getMix?.();
    if (!visit && performance.now()>=nextTry) {
      const ticket=visit={};
      filmLoader().then(clip=>{
        if(visit===ticket) {
          const rgba=new Uint8Array(clip.width*clip.height*4);
          retained={clip,rgba,words:new Uint32Array(rgba.buffer)};
        }
      }).catch(()=>{ if(visit===ticket){leave();nextTry=performance.now()+10000;} });
    }
    if (!retained) return;
    if (!mix?.ready || distance>=12) { if(audioVisit)stopSound(); }
    else if (!audioVisit && performance.now()>=nextTry) {
      const request=audioVisit=new AbortController(), context=mix.audio;
      songLoader(context,request.signal).then(decoded=>{
        if(audioVisit!==request)return;
        buffer = decoded;
        level=context.createGain(); level.gain.value=0;
        pan=mix.positionedOutput(at,1.25); level.connect(pan);
        playAt(finger === null ? phase(clock() + shift) : position, finger !== null);
      }).catch(()=>{if(audioVisit===request){stopSound();nextTry=performance.now()+10000;}});
    }
    if (level) level.gain.setTargetAtTime(.42*Math.min(1,(12-distance)/3),mix.audio.currentTime,.06);
    if (finger !== null) lastTime = position;
    else if (source) {
      const a=mix.audio, stamp=a.getOutputTimestamp?.();
      lastTime=stamp?.performanceTime ? stamp.contextTime+(performance.now()-stamp.performanceTime)/1000-start : a.currentTime-start;
    } else lastTime=clock()+shift;
  }
  function paint(pixels,w,h) {
    if (!retained)return false;
    const {clip,rgba}=retained, f=clip.indexAt(phase(lastTime));
    if (frame===f && output===pixels)return false;
    if(output!==pixels) {
      output=pixels;
      mapping={dst:new Uint32Array(pixels.buffer,pixels.byteOffset,w*h),
        x:Uint16Array.from({length:w},(_,x)=>Math.floor((x+.5)*clip.width/w))};
    }
    clip.decode(f,rgba); frame=f;
    const src=retained.words, {dst,x:columns}=mapping;
    for(let y=0;y<h;y++) {
      const row=Math.min(clip.height-1,Math.floor((y+.5)*clip.height/h))*clip.width;
      for(let x=0;x<w;x++) dst[y*w+x]=src[row+columns[x]];
    }
  }
  paint.aspect = 16/9;
  paint.hz = d => d<3 ? 144 : d<7 ? 60 : 24;
  return {update,paint,leave,act};
}
