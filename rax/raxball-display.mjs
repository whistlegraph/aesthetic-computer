// The two pictures live on this screen. A room sends only its clock, roster
// and ball. A local file never becomes a room asset or a chat message.
import {keyOf} from './texture-keys.mjs';
import {SCHEME_LEAD, HZ} from './world.mjs';
import {SERVE} from './bowl-soccer.mjs';

export const domeCameraKey=keyOf('fn:rax-camera');

const skyKey=keyOf('fn:raxsky:256'), filmKey=keyOf('fn:raxscreen:256');
const lead=SCHEME_LEAD/HZ;
const modes=['both','sky','video','glass'];
export function stadiumLine(game, panel) {
  const seconds=Math.floor(Math.max(0, game.elapsed-lead-Math.max(0,game.end)));
  const count=panel.players?.length;
  const left=game.phase==='countdown' ? 'IN '+Math.max(1,Math.ceil(lead-game.elapsed)) :
    Math.floor(seconds/60)+':'+String(seconds%60).padStart(2,'0');
  const label=game.scored ? 'GOAL  P'+(game.winner+1) : panel.lastTouch != null ?
    'KICK  P'+(panel.lastTouch+1) : count == null ? 'RAX BALL' : count+' PLAYER'+(count===1?'':'S');
  const b=game.ball;
  return [left,label,b ? Math.round(Math.hypot(b.vx,b.vy,b.vz)*3.6)+' KM/H' : game.end>=0 ? 'FINAL' : 'LIVE'];
}

// A single broadcast for the four faces. Cut on the match clock so a
// spectator joining mid-play sees the same angle as the players. Track the
// displayed ball, including its bank rebounds and local kick prediction.
export function stadiumShot(game) {
  const t=Math.max(0,game.pop);
  const b=game.ball || SERVE;
  const angle=game.ball ? Math.floor(t/5)%3 : -1;
  const aim={x:b.x,y:b.y,z:b.z};
  let eye, kind, height, up;
  if (angle<0) {
    kind='hatch';
    eye={x:SERVE.x+4.6,y:SERVE.y+2.1,z:SERVE.z-1.8};
    height=3.8;
  } else if (angle===0) {
    kind='ball';
    const a=.24*t-.66;
    eye={x:b.x+1.9*Math.cos(a),y:b.y+1.06,z:b.z+1.9*Math.sin(a)};
    // A ball can pass directly beneath the camera as it reaches the bank.
    // Keep a heading through that crossing instead of flipping the horizon.
    up=[-Math.cos(a),0,-Math.sin(a)];
    height=1.22;
  } else if (angle===1) {
    kind='sideline';
    eye={x:.62*b.x-2.8,y:b.y+2.5,z:.62*b.z-4.4};
    aim.y+=.42;
    up=[2.8,0,4.4];
    height=3.25;
  } else {
    kind='overhead';
    eye={x:.55*b.x+2.3,y:b.y+7.8,z:.55*b.z+2.8};
    up=[0,0,1];
    height=5.4;
  }
  // Stay inside the rising bank. Compensate for the changing distance so
  // a trip along the wall never makes the ball tiny or crops its shell.
  const k=Math.min(1,10.5/Math.hypot(eye.x,eye.z));
  eye.x*=k; eye.z*=k;
  const distance=Math.hypot(eye.x-aim.x,eye.y-aim.y,eye.z-aim.z);
  return {kind,eye,aim,up,look:{scale:2*distance/height,bend:0,dof:0}};
}

// 🎥 Pictures a second on the stadium screens. Each one draws the court
// again, so it follows the game's own frames while they arrive on time and
// steps down with the detail (screen-lod.mjs FrameQuality) when they do not.
// It comes back with the detail too: one slow spell must not hold it down.
export const stadiumRate=(level,flat)=>flat || level>3 ? 10 : [60,60,30,20][level];

// The room clock bends a little to each ping, and a frame that lands a hair
// early must not wait for the next one: that would halve 60 to 30.
const early=.004;
export const pictureDue=(since,hz)=>since>=1/hz-early;

// A seamless mountain horizon. The sun and the star field mark the
// direction of the hatch so a turn under the glass still reads as a turn.
function dusk(ctx) {
  const grad=ctx.createLinearGradient(0,0,0,128);
  for (const [t,c] of [[0,'#090c39'],[.35,'#392594'],[.65,'#9b4bd3'],[.87,'#ff7889'],[1,'#ffca91']])
    grad.addColorStop(t,c);
  ctx.fillStyle=grad;
  ctx.fillRect(0,0,256,128);
  for (let i=1;i<=140;i++) {
    const x=i*137%256,y=(i*i*33+i*13)%91;
    ctx.fillStyle=i%4 ? '#d1d6ff' : '#ffe9ba';
    ctx.fillRect(x,y,i%9 ? 1:2,1);
    if (i%17===0) ctx.fillRect(x,y-1,1,3);
  }
  ctx.fillStyle='#fff39f';
  ctx.beginPath(); ctx.ellipse(128,86,12,20,0,0,2*Math.PI); ctx.fill();
  for (let i=0;i<7;i++) {
    ctx.fillStyle=i<4 ? '#ff9595':'#fa7d9a';
    ctx.fillRect(115,86+i*3,26,1+i*.2);
  }
  for (let j=0;j<3;j++) {
    ctx.fillStyle=['#a158ae','#543786','#222052'][j];
    ctx.beginPath(); ctx.moveTo(0,128);
    for (let x=0;x<=256;x+=2) {
      const a=x*Math.PI/128;
      ctx.lineTo(x,100+9*j+8*Math.cos(3*a+j)+4*Math.sin(12*a+j)+2*Math.sin(21*a-j));
    }
    ctx.lineTo(256,128); ctx.fill();
  }
}

function picture(draw,hz) {
  let ctx;
  const paint=(pixels,w,h)=>{
    if (!ctx || ctx.canvas.width!==w || ctx.canvas.height!==h) {
      const canvas=document.createElement('canvas');
      canvas.width=w; canvas.height=h;
      ctx=canvas.getContext('2d',{willReadFrequently:true});
      ctx.setTransform(w/256,0,0,h/128,0,0);
    }
    if (draw(ctx)===false) return false;
    pixels.set(ctx.getImageData(0,0,w,h).data);
  };
  return Object.assign(paint,{aspect:2,hz:()=>hz});
}

export function createDomeDisplay(textures) {
  let mode='both', game, panel, video, customSky, customFilm, picker;
  let skyDirty=true, lastFrame, running=false, generation=0;
  let feed, frames=0;
  const sky=picture(ctx=>{
    if (!skyDirty) return false;
    dusk(ctx);
    if (customSky) {
      const {naturalWidth:w,naturalHeight:h}=customSky;
      // A 2:1 panorama includes the ground. Use the upper hemisphere and
      // the small strip below its equator where the glass meets the rim.
      const height=Math.abs(w/h-2)<.08 ? h*.537 : h;
      ctx.drawImage(customSky,0,0,w,height,0,0,256,128);
    }
    skyDirty=false;
  },10);
  const film=picture(ctx=>{
    if (!game) return false;
    const live=video?.readyState>=2;
    const line=stadiumLine(game,panel);
    const frame=line.join('/')+'/'+(live ? Math.floor(video.currentTime*30) : '-');
    if (lastFrame===frame) return false;
    lastFrame=frame;
    ctx.fillStyle='#111033';ctx.fillRect(0,0,256,128);
    if (live) {
      const w=video.videoWidth,h=video.videoHeight;
      const k=Math.min(256/w,102/h), dx=w*k, dy=h*k;
      ctx.drawImage(video,(256-dx)/2,(102-dy)/2,dx,dy);
    }
    ctx.fillStyle=game.scored ? '#ffca55':'#35ffd0';
    ctx.fillRect(0,101,256,2);
    ctx.font='bold 15px monospace';
    ctx.textAlign='left';ctx.fillText(line[0],7,121);
    ctx.textAlign='center';ctx.fillStyle='#fff6cf';ctx.fillText(line[1],121,121,100);
    ctx.textAlign='right';ctx.fillStyle='#95e8ff';ctx.fillText(line[2],250,121,72);
  },24);
  textures.register('raxsky',sky);
  textures.register('raxscreen',film);

  function stop() {
    generation++;
    if (video) {
      video.onerror=video.onloadeddata=null;
      video.pause();
      URL.revokeObjectURL(video.src);
      video.removeAttribute('src');
      video.load();
    }
    video=null;
    running=false;
    feed=null;
    lastFrame=null;
  }
  function run(on) {
    if (!video || running===on) return;
    running=on;
    if (!on) video.pause();
    else video.play().catch(()=>{}); // A browser may allow just the poster.
  }
  // Browsers can suspend the render loop before the next show() call.
  const hide=()=>{ if (document.hidden) run(false); };
  globalThis.document?.addEventListener('visibilitychange',hide);
  function load(file,notify) {
    stop();
    customFilm=file;
    mode='both';
    video=document.createElement('video');
    video.muted=true;
    video.loop=true;
    video.playsInline=true;
    video.preload='auto';
    video.onloadeddata=()=>notify('Local video ready');
    video.onerror=()=>{
      stop(); customFilm=null;
      notify('That video could not play. Back to the live camera.');
    };
    video.src=URL.createObjectURL(file);
  }
  function pick(notify) {
    const epoch=generation;
    // Keep the input attached for the lifetime of the native picker.
    if (!picker) {
      picker=document.createElement('input');
      picker.type='file';
      picker.hidden=true;
      picker.accept='image/png,image/jpeg,image/webp,image/avif,image/gif,video/*';
      document.body.appendChild(picker);
    }
    picker.onchange=async()=>{
      const file=picker.files[0];
      picker.value='';
      if (!file || epoch!==generation) return;
      if (file.type.startsWith('video/')) {
        load(file,notify);
      } else {
        const image=new Image(), url=URL.createObjectURL(file);
        try {
          image.src=url; await image.decode();
          if (epoch!==generation) return;
          customSky=image; skyDirty=true; mode='both';
          notify('Local sky ready');
        } catch { notify('Choose a sky image or video'); }
        finally { URL.revokeObjectURL(url); }
      }
    };
    picker.click();
  }
  return {
    destroy() {
      globalThis.document?.removeEventListener('visibilitychange',hide);
      picker?.remove();
      stop();
      customSky=customFilm=game=panel=null;
    },
    command(text,notify) {
      const word=text.trim().toLowerCase().slice(5).trim() || 'both';
      if (word==='load') { pick(notify); return; }
      if (word==='reset' || word==='live') {
        stop(); customFilm=null; mode='both';
        if (word==='reset') { customSky=null; skyDirty=true; }
      } else if (modes.includes(word)) mode=word;
      else { notify('/dome  live · both · sky · video · glass · load · reset'); return; }
      const source=customFilm ? 'video' : 'live camera';
      notify('Dome · '+(mode==='both' ? 'sky + '+source : mode==='video' ? source : mode));
    },
    show(next,score,shoot,hz=20) {
      game=next; panel=score;
      const lit=!!game && !document.hidden && (mode==='both'||mode==='video');
      run(lit && !game.still);
      if (!lit || video?.readyState>=2) feed=null;
      else if (!feed || feed.start!==panel.startedAt || game.elapsed<feed.time ||
          (game.still ? game.phase==='play' && feed.phase!=='play' : pictureDue(game.elapsed-feed.time,hz))) {
        const shot=stadiumShot(game);
        const flipY=shoot(shot);
        feed={start:panel.startedAt,time:game.elapsed,phase:game.phase,angle:shot.kind,flipY};
        frames++;
      }
      if (!game) return;
      const layer=key=>{
        textures.hint(key,0);
        return textures.resolve(key)>=0 ? key : null;
      };
      return {sky:mode==='both'||mode==='sky' ? layer(skyKey) : null,
        film:lit ? layer(filmKey) : null, band:mode!=='sky',
        camera:feed ? domeCameraKey : null, flipY:feed?.flipY};
    },
    status:()=>({mode,playing:feed ? !game.still && !document.hidden : !!video && !video.paused && video.readyState>=2,
      time:feed?.time ?? video?.currentTime, camera:feed?.angle, frames,
      sky:!!customSky,video:!!customFilm,active:!!game}),
  };
}
