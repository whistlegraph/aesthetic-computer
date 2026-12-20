// The two pictures live on this screen. A room sends only its clock, roster
// and ball. A local file never becomes a room asset or a chat message.
import {keyOf} from './texture-keys.mjs';
import {SCHEME_LEAD, HZ} from './world.mjs';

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
  let skyDirty=true, lastFrame, running=false, pending=false, generation=0, failed=false;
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
    const live=video?.readyState>=2 && !failed;
    const line=stadiumLine(game,panel);
    const frame=line.join('/')+'/'+(live ? Math.floor(video.currentTime*30) : '-');
    if (lastFrame===frame) return false;
    lastFrame=frame;
    ctx.fillStyle='#111033';ctx.fillRect(0,0,256,128);
    if (live) {
      const w=video.videoWidth,h=video.videoHeight;
      const k=Math.min(256/w,102/h), dx=w*k, dy=h*k;
      ctx.drawImage(video,(256-dx)/2,(102-dy)/2,dx,dy);
    } else {
      ctx.fillStyle='#4e2d98';ctx.fillRect(0,0,256,102);
      ctx.fillStyle='#81ffde';ctx.font='italic 900 40px sans-serif';ctx.textAlign='center';
      ctx.fillText('RAX BALL',128,67,232);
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
    pending=running=failed=false;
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
  async function load(notify) {
    const epoch=generation;
    pending=true;
    try {
      // Keep the little reel locally seekable even on a host without Range.
      const file=customFilm || await fetch(new URL('./raxball.webm',import.meta.url))
        .then(r=>{ if(!r.ok) throw Error(); return r.blob(); });
      if (epoch!==generation) return;
      video=document.createElement('video');
      video.muted=true;
      video.loop=true;
      video.playsInline=true;
      video.preload='auto';
      video.onloadeddata=()=>{ if (customFilm) notify?.('Local video ready'); };
      video.onerror=()=>{
        if (customFilm) {
          stop(); customFilm=null;
          notify?.('That video could not play. Using the stadium reel.');
        } else failed=true;
      };
      video.src=URL.createObjectURL(file);
    } catch {
      if (epoch===generation) failed=true;
    } finally {
      if (epoch===generation) pending=false;
    }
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
        stop(); customFilm=file; mode='both';
        await load(notify);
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
      if (word==='reset') {
        stop(); customSky=customFilm=null; skyDirty=true; mode='both';
      } else if (modes.includes(word)) mode=word;
      else { notify('/dome  both · sky · video · glass · load · reset'); return; }
      notify('Dome · '+(mode==='both' ? 'sky + video' : mode));
    },
    show(next,score) {
      game=next; panel=score;
      const lit=!!game && !document.hidden && (mode==='both'||mode==='video');
      if (lit && !video && !pending && !failed) void load();
      run(lit && !game.still);
      if (!game) return;
      const layer=key=>{
        textures.hint(key,0);
        return textures.resolve(key)>=0 ? key : null;
      };
      return {sky:mode==='both'||mode==='sky' ? layer(skyKey) : null,
        film:lit ? layer(filmKey) : null, band:mode!=='sky'};
    },
    status:()=>({mode,playing:!!video && !video.paused && video.readyState>=2,
      time:video?.currentTime,sky:!!customSky,video:!!customFilm,active:!!game}),
  };
}
