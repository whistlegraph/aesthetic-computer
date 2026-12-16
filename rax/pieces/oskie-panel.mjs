// Clock one local .oskie game from the room. The engine and game modules run
// in the AC player's opaque sandbox. Only pixels and sound cues come back.
export function oskiePiece({url, title, face, safe, sound}) {
  const keys = new Set();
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
    if (!playing || !mix.ready) return;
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

  async function open(s) {
    // The cartridge, engine and frame start in sequence. Each completed
    // stage gives the next one its own timeout on a slow connection.
    watchStartup(s);
    const [{validateGame}, {loadEngineSources, engineSandboxDocument}, response] = await Promise.all([
      loadModule('../oskie/format.mjs'), loadModule('../oskie/engine-runtime.mjs'),
      fetch(url,{credentials:'omit',cache:failures ? 'reload' : 'default'}),
    ]);
    if (!response.ok) throw Error('Game unavailable');
    const bundle = validateGame(await response.json());
    if (session !== s) return;
    if (bundle.manifest.runtime !== 'oskiewar-1' || bundle.manifest.mode !== 'own')
      throw Error('This panel plays own-mode oskiewar-1 games');
    watchStartup(s);
    // Drum samples are optional. A missing audio module must not stop the game.
    void loadModule('../oskie/engine/oskiewar-sfx.mjs').then(m => {
      if (session === s) s.createDrums = m.createOskiewarSfx;
    }).catch(error => console.warn('Oskie drums:', error));
    const engineSources = await loadEngineSources(bundle.manifest,{panel:true});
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
      if (data.sounds?.length) play(s,data.sounds);
    };
    const frame = s.frame = document.createElement('iframe');
    frame.hidden = true;
    frame.sandbox = 'allow-scripts';
    frame.referrerPolicy = 'no-referrer';
    frame.title = bundle.manifest.title;
    frame.srcdoc = engineSandboxDocument(crypto.getRandomValues(new Uint32Array(4)).join(''));
    frame.addEventListener('load', () => {
      if (session === s) frame.contentWindow.postMessage({type:'start', bundle, engineSources,
        panel:{width,height,safe}}, '*', [port2]);
    }, {once:true});
    document.body.append(frame);
  }

  return {
    title, keys:true,
    act({event}) {
      if (event.is('keyboard:down')) keys.add(event.code);
      if (event.is('keyboard:up')) keys.delete(event.code);
    },
    tick(now, near, focused, pen, pad) {
      if (!focused) keys.clear();
      const active = pen.x>=0 && pen.y>=0 && pen.x<width && pen.y<height && (!face.contains || face.contains(pen.x,pen.y));
      const down = pen.down && active;
      if (!playing && (focused || down)) retryAt = 0;
      playing = focused || down;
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
        pad:focused && pad ? {connected:true,down:[],leftX:pad.right,leftY:pad.fwd,rightX:0,rightY:0} : null});
    },
    paint({screen,wipe,ink,write,plot}) {
      if (!dirty) return false;
      dirty = false;
      if (picture) screen.pixels.set(picture);
      else {
        wipe('#102635');
        ink('#ffda61');
        write(!session && failures ? 'Retrying' : title, {center:'xy',size:3});
      }
      trim(ink,plot);
    },
    leave:close,
  };
}
