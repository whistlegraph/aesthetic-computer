// Clock one local .oskie game from the room. The engine and game modules run
// in the AC player's opaque sandbox. Only pixels and sound cues come back.
import { PREVIEW_FPS, WATCH_FPS, REFRESH_MS, HOLD_MS, pictureClock, packPicture, readPicture, soundCues } from '../oskie-stream.mjs';

// Match the engine's gamepad() names and its up-positive Y convention.
// View belongs to the host, including on a game that also reads Menu.
const buttons = ['A','B','X','Y','LeftShoulder','RightShoulder','LeftTrigger','RightTrigger',
  null,'Menu','LeftStick','RightStick','ArrowUp','ArrowDown','ArrowLeft','ArrowRight'];
export function oskiePad({ LS, RS }, pressed) {
  return {connected:true, down:buttons.filter((name,i) => name && pressed[i]),
    leftX:LS[0], leftY:-LS[1], rightX:RS[0], rightY:-RS[1]};
}

// A widescreen cartridge must draw entirely inside the angled stone.
// The same rectangle maps presses back into its 1080-unit coordinates.
export const wideScreen=Object.freeze({x:8,y:60,width:240,height:135});
function insetPicture(view, width, height) {
  const pixels=new Uint8ClampedArray(width*height*4);
  for (let y=0;y<height;y++) for (let x=0;x<width;x++) {
    const row=y-view.y, col=x-view.x, i=(y*width+x)*4;
    const edge=Math.max(-row,-col,col-view.width+1,row-view.height+1);
    pixels[i]=edge===1 ? 91 : 10;
    pixels[i+1]=edge===1 ? 217 : 19;
    pixels[i+2]=edge===1 ? 227 : 35;
    pixels[i+3]=255;
  }
  return frame=>{
    const stride=4*view.width;
    for (let row=0;row<view.height;row++)
      pixels.set(frame.subarray(row*stride,(row+1)*stride),4*((row+view.y)*width+view.x));
    return pixels;
  };
}

export function oskiePiece({url, title, face, safe, viewport, sound, send, writable, status, renderer, controls, sharedDisplay=false}) {
  const keys = new Set(), pendingKeys = new Set(), pendingButtons = new Set();
  const clock = pictureClock(), queued = [];
  let cartridge, remote, sharing=false, lastPicture, lastSent, watching, watchedAt, grid, fps=PREVIEW_FPS;
  function watch(rate, now) {
    if (!send || (!rate && !watching) || (rate && now-watchedAt < (rate===watching ? 2000 : 130))) return;
    if (send({type:'oskie-watch',fps:rate})) { watching=rate; watchedAt=now ?? performance.now(); }
  }
  function release() {
    pendingPress=null;
    keys.clear();
    pendingKeys.clear();
    pendingButtons.clear();
    if (session) session.last=session.next=session.press=null;
    playing=false;
  }
  function stop() {
    session?.radio?.stop();
    if (sharing) send({type:'oskie-end'});
    sharing=false;
    fps=PREVIEW_FPS;
    grid=null;
    clock.reset();
    lastPicture=null;
    queued.length=0;
  }
  function endRemote() {
    if (!remote) return;
    remote.drums?.destroy();
    remote=null;
    release();
    dirty=true;
  }
  let session, picture, pendingPress, dirty = true, playing = false;
  let failures = 0, retryAt = 0;
  const {cols:width, rows:height} = face;
  const full={x:0,y:0,width,height};
  function point({x,y,down}) {
    const v=session?.view || full;
    const active=x>=v.x && x<v.x+v.width && y>=v.y && y<v.y+v.height && (!face.contains || face.contains(x,y));
    return {active,down:!!(active && down),x:(x-v.x)*1080/v.height,y:(y-v.y)*1080/v.height};
  }
  // Trace the same dark lip as the radio, inside the glass. Cache the edge
  // pixels so painting a frame never involves scanning the whole mask.
  let rim;
  function trim(ink, plot) {
    if (!face.span) return;
    if (!rim) {
      rim = [[],[]];
      for (let y=0; y<height; y++) {
        const [left,right] = face.span(y);
        let l = left, r = right;
        for (const [i,d] of [3,5].entries()) {
          const [a,b] = face.span(y-d) || [0,0], [c,e] = face.span(y+d) || [0,0];
          while (l<r && l<Math.max(left,a,c)+d) rim[i].push(l++,y);
          while (l<r && r>Math.min(right,b,e)-d) rim[i].push(--r,y);
        }
      }
    }
    rim.forEach((edge,i) => {
      ink(i ? '#287377' : '#0d202d');
      for (let j=0; j<edge.length; j+=2) plot(edge[j],edge[j+1]);
    });
  }

  function close() {
    stop();
    release();
    failures = retryAt = 0;
    dirty = true;
    if (!session) return;
    clearTimeout(session.timer);
    session.port?.close();
    session.frame?.remove();
    session.drums?.destroy();
    session = picture = null;
  }
  function fail(s, error, fromSandbox=false) {
    if (session !== s) return;
    // A few engine games also use DOM APIs. Retry them in the original
    // opaque frame if the worker cannot produce their first picture.
    if (fromSandbox && s.engineWorker && !picture && s.bundle) {
      clearTimeout(s.timer);
      s.port?.close();
      s.frame?.remove();
      const retry = session = {document:true,bundle:s.bundle,sources:s.sources};
      open(retry).catch(error => fail(retry,error));
      return;
    }
    console.warn('Oskie panel:', error);
    const attempt = failures + 1, active = playing;
    close();
    if (cartridge) {
      cartridge=null;
      status?.('Game stopped. Returning to '+title+'.');
      return;
    }
    playing = active;
    // A lost frame or a long outage must not require leaving the stone.
    failures = attempt;
    retryAt = performance.now() + ([1000, 3000, 6000][attempt-1] ?? (sharedDisplay ? 6000:30000));
  }
  function watchStartup(s) {
    clearTimeout(s.timer);
    s.timer = setTimeout(() => fail(s,'Game start timed out'),15000);
  }
  function play(s, sounds) {
    const mix = sound();
    if (!mix.ready) return;
    for (const [kind, value, amount, pan] of sounds) {
      if (kind === 'tone' && Number.isFinite(value) && Number.isFinite(amount))
        mix.voice(Math.max(20,Math.min(20000,value)), Math.max(.01,Math.min(2,amount)),
          {type:'sine', volume:.06, place:face});
      if (kind === 'drum' && typeof value === 'string') {
        // The first network picture can already contain a note.
        if (!s.createDrums) {
          if (s.startingCues?.length < 8) s.startingCues.push([kind,value,amount,pan]);
          continue;
        }
        if (!s.drums) {
          s.drums = s.createDrums({context:mix.audio, destination:mix.positionedOutput(face), spatial:false});
          s.unlocked = s.drums.unlock().catch(() => false);
        }
        void s.unlocked.then(ok => {
          if (ok && (s===remote || (s===session && playing && !remote))) s.drums.drum(value,amount,pan);
        });
      }
    }
  }

  // Only shipped rides can cut cues from their own fixed reel. Files
  // dropped on the stone and packets from spectators cannot select audio.
  function radio(file) {
    let decoded, generation=0;
    const live=new Set();
    async function cue({name,offset,duration,volume}) {
      const mix=sound();
      if (!mix.ready || name!=='radio.mp3' || ![offset,duration,volume].every(Number.isFinite) ||
          offset<0 || duration<=0 || duration>2 || volume<=0 || volume>.7) return;
      const audio=mix.audio, at=generation;
      decoded ??= audio.decodeAudioData(Uint8Array.from(atob(file.base64),c=>c.charCodeAt(0)).buffer).catch(()=>null);
      const buffer=await decoded;
      if (!buffer || at!==generation || offset>=buffer.duration || live.size>=8) return;
      const src=audio.createBufferSource(), gain=audio.createGain(), out=mix.positionedOutput(face,3);
      src.buffer=buffer;
      gain.gain.value=volume;
      src.connect(gain).connect(out);
      live.add(src);
      src.onended=()=>{
        live.delete(src);
        src.disconnect(); gain.disconnect();
        if(out!==mix.output && out!==mix.silent) out.disconnect();
      };
      src.start(audio.currentTime,offset,duration);
    }
    function stop() { generation++; for(const src of live) src.stop(); live.clear(); }
    return {cue,stop};
  }

  // Cache successful modules, but give rejected imports a fresh URL even
  // after the player walks out of range and returns.
  const modules = new Map();
  function loadModule(path) {
    if (!modules.has(path)) modules.set(path, import(path));
    const cached = modules.get(path);
    if (!cached) modules.set(path, import(path+'?retry='+Date.now()));
    const task = modules.get(path);
    return task.catch(error => {
      if (modules.get(path) === task) modules.set(path,null);
      throw error;
    });
  }

  function loadDrums(s) {
    const start=performance.now();
    s.startingCues=[];
    void loadModule('../oskie/engine/oskiewar-sfx.mjs').then(m => {
      if (session !== s && remote !== s) return;
      s.createDrums=m.createOskiewarSfx;
      if (s.startingCues.length && performance.now()-start < REFRESH_MS) play(s,s.startingCues);
      s.startingCues=null;
    }).catch(error => console.warn('Oskie drums:', error));
  }
  // Only one step can be in flight. A slow cartridge may skip a draw,
  // but it can immediately pick up the newest request when it finishes.
  function step(s, {now,pointer,pad,focused,shared}) {
    const elapsed = !picture ? 1000/60 : s.last == null ? 0 : Math.min(100, Math.max(0,now-s.last));
    const ticks = (s.remainder || 0) + elapsed * .06;
    const steps = Math.round(ticks);
    s.remainder = ticks - steps;
    s.last = playing ? now : null;
    s.sentAt = now;
    s.pending = true;
    s.samples=0;
    s.next = null;
    for (const code of keys) pendingKeys.add(code);
    // Nearest-tick scheduling keeps alternating 16.6/16.7 ms frames even.
    // Paint can interpolate the last two states on faster displays.
    const request={type:'step', elapsed, steps, focused, alpha:s.remainder+.5, keys:[...pendingKeys],
      pointer:s.press || pointer, pad:pad ? {...pad,down:[...pendingButtons]} : null};
    // Only a fixed, room-owned display sees the room's shared input.
    if (shared !== undefined && !cartridge) request.shared=shared;
    s.port.postMessage(request);
    // Only the fixed pool rides replay their host-side input. Never give a
    // dropped file a score channel or read game-supplied data as a result.
    if (controls && !cartridge) s.request=request;
    if (steps) { pendingButtons.clear(); pendingKeys.clear(); s.press=null; }
  }
  async function open(s) {
    // The cartridge, engine and frame start in sequence. Each completed
    // stage gives the next one its own timeout on a slow connection.
    watchStartup(s);
    let bundle = s.bundle || cartridge;
    if (!bundle) {
      const [{validateGame}, response] = await Promise.all([
        loadModule('../oskie/format.mjs'),
        fetch(url,{credentials:'omit',cache:failures ? 'reload' : 'default'}),
      ]);
      if (!response.ok) throw Error('Game unavailable');
      bundle = validateGame(await response.json());
    }
    if (session !== s) return;
    watchStartup(s);
    const v=s.view=viewport && !cartridge ? viewport : full;
    const inset=v===full ? null : insetPicture(v,width,height);
    const {workerDocument,eventDocument} = await loadModule('./oskie-worker.mjs');
    if (!cartridge && bundle.files['radio.mp3']?.type==='audio/mpeg')
      s.radio=radio(bundle.files['radio.mp3']);
    let sandbox = workerDocument, engineSources;
    // A shared bitmap display has no camera, font, drums, player or 3D
    // scene. Use the opaque 2D worker unless that worker failed to start.
    s.bitmap=sharedDisplay && !cartridge && !s.document && typeof Worker==='function' && typeof OffscreenCanvas==='function';
    if (s.bitmap) {
      s.engineWorker=true;
      s.bundle=bundle;
    } else if (bundle.manifest.runtime !== 'ac-game-1') {
      loadDrums(s);
      const engine = await loadModule('../oskie/engine-runtime.mjs');
      engineSources = s.sources || await engine.loadEngineSources(bundle.manifest,{panel:true});
      s.engineWorker = !inset && !s.document && typeof Worker === 'function';
      if (inset) {
        const {createPanelScene} = await loadModule('./oskie-scene.mjs');
        sandbox = nonce => eventDocument(nonce,engine.engineSource(createPanelScene),buttons);
      } else if (s.engineWorker) {
        s.bundle=bundle; s.sources=engineSources;
        const {createPanelScene} = await loadModule('./oskie-scene.mjs');
        sandbox = nonce => workerDocument(nonce,engine.engineSource(createPanelScene));
      } else sandbox = engine.engineSandboxDocument;
    }
    if (session !== s) return;
    watchStartup(s);
    const {port1, port2} = new MessageChannel();
    s.port = port1;
    port1.onmessage = ({data}) => {
      if (session !== s) return;
      if (data?.type === 'error') return fail(s,data.error,true);
      if (data?.type==='sample') {
        if (s.pending && playing && !remote && s.samples++<4) void s.radio?.cue(data);
        return;
      }
      if (data?.type === 'ready') {
        if (s.bitmap && !data.sharedDisplay) return fail(s,'Older display worker',true);
        s.ready = true;
        if (!cartridge) controls?.reset();
        clearTimeout(s.timer);
      }
      if (data?.type !== 'pixels' || !s.pending) return;
      s.pending = false;
      if (!(data.pixels instanceof Uint8ClampedArray) || data.pixels.length !== v.width*v.height*4)
        return fail(s,'Unexpected frame size');
      picture = inset ? inset(data.pixels) : data.pixels;
      if (s.request) controls.step(s.request);
      s.bundle = s.sources = null;
      failures = retryAt = 0;
      dirty = true;
      if (!playing || remote) return;
      const stamp=s.sentAt;
      if (s.next) step(s,s.next);
      const cues = soundCues(data.sounds);
      if (cues.length) play(s,cues);
      if (!send || (writable && !writable())) {
        queued.length=0;
        return;
      }
      if (fps && cues.length) queued.push(...cues.slice(0,8-queued.length));
      if (clock.ready(stamp,fps)) {
        const now = performance.now();
        const packed=packPicture(picture,grid,face.span);
        clock.sent(stamp,fps,packed.length+64+queued.length*60);
        // A still image needs only occasional refreshes for late arrivals.
        if (packed!==lastPicture || queued.length || now-lastSent>=REFRESH_MS || !fps) {
          if (send({type:'oskie-frame',picture:packed,sounds:queued})) {
            sharing=true;
            lastSent=now;
            lastPicture=packed;
          }
        }
        queued.length=0;
      }
    };
    const frame = s.frame = document.createElement('iframe');
    frame.hidden = true;
    frame.sandbox = 'allow-scripts';
    frame.referrerPolicy = 'no-referrer';
    frame.title = bundle.manifest.title;
    frame.srcdoc = sandbox(crypto.getRandomValues(new Uint32Array(4)).join(''));
    frame.addEventListener('load', () => {
      if (session === s) frame.contentWindow.postMessage({type:'start', bundle, engineSources, renderer,
        panel:{width:v.width,height:v.height,safe:inset ? undefined : safe, sharedDisplay:s.bitmap}}, '*', [port2]);
    }, {once:true});
    document.body.append(frame);
  }

  return {
    title, keys:true,
    get custom() { return !!cartridge; },
    get hasPicture() { return !!picture; },
    get inFlight() { return !!session?.pending; },
    get failures() { return failures; },
    get settled() { return !!(session?.ready && session.frame.isConnected && !session.pending && picture); },
    async load(file) {
      const {validateGame,MAX_BYTES}=await loadModule('../oskie/format.mjs');
      if (file.size>MAX_BYTES*2) throw Error('File too large');
      const game=validateGame(JSON.parse(await file.text()));
      if (game.manifest.mode==='overlay' && !game.manifest.inside?.length)
        throw Error('This overlay needs the standalone player');
      if (remote) throw Error('Someone is playing. Try again when they finish.');
      close();
      cartridge=game;
      return game.manifest.title;
    },
    receive(data) {
      if (data.type==='oskie-demand') {
        if (sharing && [0,PREVIEW_FPS,WATCH_FPS].includes(data.fps)) {
          fps=data.fps;
          grid=data.indexed && fps===WATCH_FPS ? grid || new Uint16Array(width*height) : null;
          if (!fps) queued.length=0;
        }
        return;
      }
      if (data.type==='oskie-end') return endRemote();
      if (!readPicture(data.picture)) return;
      const viewer=remote || {};
      if (!remote) {
        stop();
        release();
        remote=viewer;
        loadDrums(viewer);
      }
      // Two evenly spaced packets can land between the same pair of draws.
      // Keep one extra picture for that case. Collapse a burst immediately.
      const at=performance.now(), previous=viewer.picture;
      viewer.early=watching===WATCH_FPS && dirty && previous && at-previous.at>1 ? previous : null;
      viewer.picture={text:data.picture,at};
      viewer.until=at+HOLD_MS;
      dirty=true;
      if (data.sounds?.length) play(viewer,soundCues(data.sounds));
    },
    act({event}) {
      if (remote) return;
      // A click can begin and end between two draws of the room.
      if (event.is('touch') && event.device!=='remote') {
        const contact=point({...event,down:true});
        if (contact.active) pendingPress=contact;
      }
      if (event.is('keyboard:down')) {
        keys.add(event.code);
        pendingKeys.add(event.code);
      }
      if (event.is('keyboard:up')) keys.delete(event.code);
    },
    tick(now, near, focused, pen, pad, passive=false, shared) {
      if (passive) focused=false;
      watch(near || focused ? WATCH_FPS : PREVIEW_FPS,now);
      // Keep short presses between cartridge frames, including while a step is in flight.
      if (!focused || !pad || remote) pendingButtons.clear();
      else for (const name of pad.down) pendingButtons.add(name);
      if (remote && performance.now()<remote.until) return;
      endRemote();
      if (!focused) { keys.clear(); pendingKeys.clear(); }
      const pointer=point(pen);
      if (passive) pendingPress=null;
      const down = !passive && (pointer.down || !!pendingPress);
      if (!playing && (focused || down)) retryAt = 0;
      if (playing && !focused && !down && shared === undefined) stop();
      playing = focused || down || (shared !== undefined && !cartridge);
      if (!near && !playing) failures = retryAt = 0;
      if (!session && ((!passive && near) || playing) && now >= retryAt) {
        const s = session = {};
        dirty = true;
        open(s).catch(error => fail(s,error));
      }
      const s = session;
      if (!s?.ready) return;
      if (!s.frame.isConnected || (s.pending && now-s.sentAt > 6000)) {
        return fail(s,'Game frame stopped responding');
      }
      // Show one opening frame on approach. When left alone the stone keeps
      // its last picture without running another simulation or render loop.
      if (!playing) {
        s.last = s.next = s.press = null;
        if (s.pending || picture) return;
      }
      if (passive) pointer.down=false;
      if (down) s.press=pendingPress || pointer;
      pendingPress=null;
      if (!cartridge && picture && controls?.resting() && !s.press && !pendingButtons.size && !pendingKeys.size && !keys.size) {
        s.last=null;
        return;
      }
      const request={now,pointer,pad:focused && pad,focused,shared};
      if (s.pending) s.next=request;
      else step(s,request);
      return true;
    },
    paint({screen,wipe,ink,write,plot}) {
      if (!dirty) return false;
      dirty = false;
      if (remote) {
        // After two frame intervals the older picture is already obsolete.
        dirty=!!remote.early && performance.now()-remote.early.at < 2000/WATCH_FPS;
        readPicture((dirty ? remote.early : remote.picture).text,screen.pixels);
        remote.early=null;
      } else if (picture) screen.pixels.set(picture);
      else {
        wipe('#102635');
        ink('#ffda61');
        write(!session && failures ? 'Retrying' : title, {center:'xy',size:width<=128 ? 2 : 3});
      }
      trim(ink,plot);
    },
    disconnected() { watching=watchedAt=undefined; endRemote(); stop(); },
    pause() { watch(0); release(); endRemote(); stop(); },
    leave() { watch(0); watching=watchedAt=undefined; endRemote(); close(); cartridge=null; },
  };
}
