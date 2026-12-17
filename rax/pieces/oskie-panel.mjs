// Clock one local .oskie game from the room. The engine and game modules run
// in the AC player's opaque sandbox. Only pixels and sound cues come back.
import { FRAME_MS, HOLD_MS, packPicture, readPicture, soundCues } from '../oskie-stream.mjs';

// Match the engine's gamepad() names and its up-positive Y convention.
// View belongs to the host, including on a game that also reads Menu.
const buttons = ['A','B','X','Y','LeftShoulder','RightShoulder','LeftTrigger','RightTrigger',
  null,'Menu','LeftStick','RightStick','ArrowUp','ArrowDown','ArrowLeft','ArrowRight'];
export function oskiePad({ LS, RS }, pressed) {
  return {connected:true, down:buttons.filter((name,i) => name && pressed[i]),
    leftX:LS[0], leftY:-LS[1], rightX:RS[0], rightY:-RS[1]};
}

export function oskiePiece({url, title, face, safe, sound, send, status, renderer}) {
  const keys = new Set(), pendingButtons = new Set();
  let cartridge, remote, sharing=false, last=-Infinity, queued=[];
  let lastPicture, lastSent;
  function stop() {
    if (sharing) send({type:'oskie-end'});
    sharing=false;
    last=-Infinity;
    lastPicture=null;
    queued.length=0;
  }
  function endRemote() {
    if (!remote) return;
    remote.drums?.destroy();
    remote=null;
    keys.clear();
    dirty=true;
  }
  let session, picture, dirty = true, playing = false;
  let failures = 0, retryAt = 0;
  const {cols:width, rows:height} = face;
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
    keys.clear();
    playing = false;
    failures = retryAt = 0;
    dirty = true;
    if (!session) return;
    clearTimeout(session.timer);
    session.port?.close();
    session.frame?.remove();
    session.drums?.destroy();
    session = picture = null;
  }
  function fail(s, error) {
    if (session !== s) return;
    console.warn('Oskie panel:', error);
    const attempt = failures + 1, active = playing;
    close();
    if (cartridge) {
      cartridge=null;
      status?.('Game stopped. Returning to Bell Garden.');
      return;
    }
    playing = active;
    // A lost frame or a long outage must not require leaving the stone.
    failures = attempt;
    retryAt = performance.now() + ([1000, 3000, 6000][attempt-1] ?? 30000);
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
      if (kind === 'drum' && s.createDrums && typeof value === 'string') {
        if (!s.drums) {
          s.drums = s.createDrums({context:mix.audio, destination:mix.positionedOutput(face), spatial:false});
          void s.drums.unlock();
        }
        s.drums.drum(value,amount,pan);
      }
    }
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
    void loadModule('../oskie/engine/oskiewar-sfx.mjs').then(m => {
      if (session === s || remote === s) s.createDrums = m.createOskiewarSfx;
    }).catch(error => console.warn('Oskie drums:', error));
  }
  async function open(s) {
    // The cartridge, engine and frame start in sequence. Each completed
    // stage gives the next one its own timeout on a slow connection.
    watchStartup(s);
    let bundle = cartridge;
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
    let sandbox, engineSources;
    if (bundle.manifest.runtime === 'ac-game-1') {
      sandbox = (await loadModule('./oskie-worker.mjs')).workerDocument;
    } else {
      loadDrums(s);
      const engine = await loadModule('../oskie/engine-runtime.mjs');
      sandbox = nonce => {
        const html = engine.engineSandboxDocument(nonce);
        if (renderer !== 'webgpu') return html;
        // The installed player gates WebGPU and direct-to-display effects
        // together. A stone needs its offscreen path so text, backdrop and
        // triangles reach the same pixel buffer. Adapt only the known host
        // template, before any cartridge data enters the sandbox.
        const effects = 'const requestedFx=game.files';
        const gate = '!panel && (event.data.renderer';
        if (!html.includes(effects) || !html.includes(gate)) return html;
        return html.replace(effects, 'const requestedFx=!panel && game.files')
          .replace(gate, '(event.data.renderer');
      };
      engineSources = await engine.loadEngineSources(bundle.manifest,{panel:true});
    }
    if (session !== s) return;
    watchStartup(s);
    const {port1, port2} = new MessageChannel();
    s.port = port1;
    port1.onmessage = ({data}) => {
      if (session !== s) return;
      if (data?.type === 'error') return fail(s,data.error);
      if (data?.type === 'ready') {
        s.ready = true;
        clearTimeout(s.timer);
      }
      if (data?.type !== 'pixels' || !s.pending) return;
      s.pending = false;
      if (!(data.pixels instanceof Uint8ClampedArray) || data.pixels.length !== width*height*4)
        return fail(s,'Unexpected frame size');
      picture = data.pixels;
      failures = retryAt = 0;
      dirty = true;
      if (!playing || remote) return;
      const cues = soundCues(data.sounds);
      if (cues.length) {
        play(s,cues);
        queued.push(...cues.slice(0,8-queued.length));
      }
      const now = performance.now();
      if (send && now-last >= FRAME_MS) {
        last=now;
        const packed=packPicture(picture);
        // A still image needs only occasional refreshes for late arrivals.
        if (packed!==lastPicture || queued.length || now-lastSent>600) {
          if (send({type:'oskie-frame',picture:packed,sounds:queued})) {
            sharing=true;
            lastSent=now;
            lastPicture=packed;
          }
        }
        queued=[];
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
        panel:{width,height,safe}}, '*', [port2]);
    }, {once:true});
    document.body.append(frame);
  }

  return {
    title, keys:true,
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
      if (data.type==='oskie-end') return endRemote();
      const viewer=remote || {pixels:new Uint8ClampedArray(width*height*4)};
      if (!readPicture(data.picture,viewer.pixels)) return;
      if (!remote) {
        stop();
        playing=false;
        keys.clear();
        remote=viewer;
        loadDrums(viewer);
      }
      viewer.until=performance.now()+HOLD_MS;
      dirty=true;
      if (data.sounds?.length) play(viewer,soundCues(data.sounds));
    },
    act({event}) {
      if (event.is('keyboard:down')) keys.add(event.code);
      if (event.is('keyboard:up')) keys.delete(event.code);
    },
    tick(now, near, focused, pen, pad) {
      // Keep short presses between cartridge frames, including while a step is in flight.
      if (!focused || !pad || remote) pendingButtons.clear();
      else for (const name of pad.down) pendingButtons.add(name);
      if (remote && performance.now()<remote.until) return;
      endRemote();
      if (!focused) keys.clear();
      const active = pen.x>=0 && pen.y>=0 && pen.x<width && pen.y<height && (!face.contains || face.contains(pen.x,pen.y));
      const down = pen.down && active;
      if (!playing && (focused || down)) retryAt = 0;
      playing = focused || down;
      if (!playing && last!==-Infinity) stop();
      if (!near && !playing) failures = retryAt = 0;
      if (!session && (near || playing) && now >= retryAt) {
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
      if (!playing) s.last = null;
      if (s.pending || (!playing && picture) || (s.last != null && now-s.last < 32)) return;
      // The engine latches the panel's aspect ratio on its first sim tick.
      const elapsed = !picture ? 1000/60 : s.last == null ? 0 : Math.min(100,now-s.last);
      s.last = playing ? now : null;
      s.sentAt = now;
      s.pending = true;
      s.port.postMessage({type:'step', elapsed, keys:[...keys],
        pointer:{active,down,x:pen.x*1080/height,y:pen.y*1080/height},
        pad:focused && pad ? {...pad, down:[...pendingButtons]} : null});
      pendingButtons.clear();
    },
    paint({screen,wipe,ink,write,plot}) {
      if (!dirty) return false;
      dirty = false;
      if (remote || picture) screen.pixels.set(remote?.pixels || picture);
      else {
        wipe('#102635');
        ink('#ffda61');
        write(!session && failures ? 'Retrying' : title, {center:'xy',size:3});
      }
      trim(ink,plot);
    },
    leave() { pendingButtons.clear(); endRemote(); close(); cartridge=null; },
  };
}
