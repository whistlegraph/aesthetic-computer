// The room shares a station. Each visitor has their own wrist controls,
// volume and tab. Only a private feed of Aesel asks can open the Aesel page.
import { poolSpan, POOL_PANEL } from '../bowl-walk.mjs';
import { painter } from '../panel.mjs';
import { flagstoneTexture } from '../platform-material.mjs';
import { radioVisualizer } from '../radio-visualizer.mjs';
import { askQueue, paint as paintAsks } from './asks.mjs';

// The public Mime boards resolve visibility. Only render pixels from AC.
// Never request post-supplied URLs, execute code or forward credentials.
const ac = 'https://aesthetic.computer';
const oven = 'https://oven.aesthetic.computer';
const origins = new Set([ac, oven, 'https://user.aesthetic.computer',
  'https://user-aesthetic-computer.sfo3.digitaloceanspaces.com']);
const boards = [['image/png','painting'], ['text/x-lisp','kidlisp'], ['text/javascript','piece']];
const interval = 8000, refreshEvery = 15*60000;

async function publicFile(url) {
  const r = await fetch(url, { credentials:'omit', referrerPolicy:'no-referrer', signal:AbortSignal.timeout(8000) });
  if (!r.ok || !origins.has(new URL(r.url).origin)) throw Error('Public artwork unavailable');
  return r;
}

function preview(post, kind) {
  const m = post?.media;
  if (m?.kind !== kind || typeof m.code !== 'string' || !/^[a-zA-Z0-9_-]{1,64}$/.test(m.code)) return;
  if (kind === 'painting') return ac+'/media/paintings/'+m.code+'.png';
  // Share the small animated preview cache with the AC profile grid.
  if (kind === 'kidlisp') return oven+'/grab/webp/128/128/%24'+m.code+'?duration=4000&cacheKey=tile30';
  let address = m.code;
  if (m.url?.startsWith?.(ac+'/@')) {
    address = m.url.slice(ac.length+1);
    if (!/^@[a-zA-Z0-9_.-]{1,64}\/[a-zA-Z0-9_-]{1,100}$/.test(address)) return;
  }
  return oven+'/grab/png/208/156/'+address;
}

export async function mimeSlides(utc, get = publicFile) {
  const lists = await Promise.all(boards.map(async ([board,kind]) => {
    try {
      const {threads} = await (await get(ac+'/api/mime?board='+board+'&page=0')).json();
      const seen = new Set(), first = [], more = [];
      for (const {op} of threads) {
        const url = preview(op,kind);
        if (!url) continue;
        const author = op.media.author;
        (author && seen.has(author) ? more : first).push(url);
        seen.add(author);
      }
      const all = [...new Set([...first,...more])];
      if (!all.length) return [];
      const start = Math.floor(utc/refreshEvery)*4 % all.length;
      return all.slice(start).concat(all.slice(0,start)).slice(0,4);
    } catch { return []; }
  }));
  return [0,1,2,3].flatMap(i => lists.map(list => list[i]).filter(Boolean));
}

async function readSlide(url, w, h) {
  const response = await publicFile(url);
  const blob = await response.blob();
  if (!['image/png','image/webp'].includes(blob.type) || blob.size > 8000000) throw Error('Expected a small image');
  const canvas = document.createElement('canvas');
  canvas.width = w;
  canvas.height = h;
  const ctx = canvas.getContext('2d', { willReadFrequently:true });
  function fit(art) {
    try {
      const aw = art.displayWidth || art.width, ah = art.displayHeight || art.height;
      const scale = Math.min(w/aw, h/ah);
      const width = Math.max(1, Math.round(aw*scale)), height = Math.max(1, Math.round(ah*scale));
      ctx.fillStyle = '#100d17';
      ctx.fillRect(0,0,w,h);
      ctx.imageSmoothingEnabled = scale < 1;
      ctx.imageSmoothingQuality = 'high';
      ctx.drawImage(art, (w-width)>>1, (h-height)>>1, width, height);
      return ctx.getImageData(0,0,w,h).data;
    } finally { art.close(); }
  }
  if (blob.type === 'image/webp' && typeof ImageDecoder === 'function' &&
      !matchMedia('(prefers-reduced-motion: reduce)').matches) {
    let decoder;
    try {
      decoder = new ImageDecoder({ data:await blob.arrayBuffer(), type:blob.type });
      await decoder.tracks.ready;
      const count = decoder.tracks.selectedTrack.frameCount, frames = [];
      const steps = Math.min(16,count);
      for (let i=0; i<steps; i++) {
        const {image} = await decoder.decode({frameIndex:Math.floor(i*count/steps)});
        frames.push(fit(image));
      }
      if (frames.length) return utc => frames[Math.floor((utc%4000)*steps/4000)];
    } catch { /* first frame on browsers with partial animated WebP support */ }
    finally { decoder?.close(); }
  }
  return fit(await createImageBitmap(blob));
}

// Decode serially, current slot first. Keep the last good picture during
// a refresh, even when a preview fails to load.
export function poolSlides(files = mimeSlides, read = readSlide) {
  let frames = [], refreshing = false, retry = 0;
  const index = (utc, count) => Math.floor(utc/interval) % count;
  async function refresh(utc, w, h) {
    refreshing = true;
    retry = utc + 60000;
    try {
      const urls = await files(utc);
      const next = Array(urls.length);
      for (let n=0; n<urls.length; n++) {
        const i = (index(utc,urls.length) + n) % urls.length;
        try {
          next[i] = await read(urls[i],w,h);
          if (!frames.length) frames = next;
        } catch { /* skip broken or removed images */ }
      }
      if (next.some(Boolean)) {
        frames = next;
        retry = utc + refreshEvery;
      }
    } catch { /* retry transient failures */ } finally { refreshing = false; }
  }
  return (utc, w, h) => {
    if (!refreshing && utc >= retry) void refresh(utc,w,h);
    for (let n=0; n<frames.length; n++) {
      const image = frames[(index(utc,frames.length)+n) % frames.length];
      if (image) return typeof image === 'function' ? image(utc) : image;
    }
    return null;
  };
}

// The left edges follow the bevel. The right edges leave a bay for the
// physical speaker cones. Drawing and picking share these scan lines.
const mint = '#89ffe1', coal = '#091726', amber = '#ffbb61';
function rowAt(y) {
  const [l,r] = poolSpan(y);
  if (y >= 55 && y < 145) {
    const i = Math.floor((y-55)/30);
    return {l:l+8, r:151-Math.floor((y-55)*.11), id:'station'+i};
  }
  if (y >= 151 && y < 177) return {l:l+10,r:r-10,id:'volume',viz:144};
  if (y >= 182 && y < 207) return {l:l+10,r:r-10,id:'tabs'};
}
function control(x,y,tab,privateFeed) {
  if (!POOL_PANEL.contains(x,y)) return;
  if (tab === 'asks') return y >= 19 && y < 48 ? 'radio' : undefined;
  const row = rowAt(y);
  if (!row || x < row.l || x >= row.r) return;
  if (row.id === 'tabs') return (privateFeed ? ['radio','clock','asks'] : ['radio','clock'])[Math.floor((x-row.l)/(row.r-row.l)*(privateFeed?3:2))];
  if (tab === 'clock') return;
  if (row.id === 'volume') {
    if (x >= row.viz) return 'visualizer';
    if (x < row.viz-3) return x < (row.l+row.viz)/2 ? 'down' : 'up';
    return;
  }
  if ((y-55)%30 < 27) return row.id;
}
// The glass inherits its stone's vertex colours. Soften the mineral grain,
// then let a pair of reflections drift over faint phosphor rows.
function stoneScreensaver() {
  const grain = new Uint8ClampedArray(256*256*4);
  flagstoneTexture(grain,256,256);
  const base = new Uint8Array(256*256);
  const sample = k => grain[(k & 65535)*4+1];
  for (let i=0; i<base.length; i++) {
    base[i] = (4*sample(i)+sample(i-1)+sample(i+1)+sample(i-256)+sample(i+256))/8;
  }
  return (pixels,t) => {
    const glint = 117+190*Math.sin(t*.26);
    for (let y=0; y<256; y++) {
      const row = (y & 1 ? 3 : 11) + 1.8*Math.sin(y*4+t*4);
      const x0 = glint-.53*(y-96);
      for (let x=0; x<256; x++) {
        const i = y*256+x, d = x-x0;
        const shine = 16/(1+d*d*.002)+27/(1+d*d*.32)+11/(1+(d-10)*(d-10)*.6);
        const value = base[i]+row+shine;
        pixels[4*i] = value;
        pixels[4*i+1] = value+5;
        pixels[4*i+2] = value+10;
        pixels[4*i+3] = 255;
      }
    }
  };
}

export function poolPiece(radio) {
  const queue = askQueue();
  const viz = radioVisualizer(radio);
  const timeNow = radio.now || (() => performance.now());
  let tab = 'radio', privateFeed = false, pressed, volume = radio.initialVolume ?? 100, asksPage;
  let dirty = true, next = 0;
  let sleeping = false, focused = false, awakeUntil = 0, stone;
  const reduce = globalThis.matchMedia?.('(prefers-reduced-motion: reduce)');
  let still = false;
  return {
    get surface() { return sleeping ? 'stone' : viz.active ? 'visualizer' : tab; },
    get volume() { return volume / 100; },
    receive(board, now) {
      queue.receive(board, now);
      if (!!board !== privateFeed) {
        privateFeed = !!board;
        tab = board?.asks?.length ? 'asks' : 'radio';
        pressed = null;
        dirty = true;
      }
    },
    act({event:e}) {
      // Walking past the radio also moves the crosshair over its glass.
      if (!e.is('touch') && !e.is('lift')) return;
      dirty = true;
      const now = timeNow();
      awakeUntil = now + 30000;
      if (viz.interact(now) || sleeping) {
        pressed = null;
        return;
      }
      const id = control(e.x,e.y,tab,privateFeed);
      if (e.is('touch')) { pressed = id; return; }
      const hit = id && pressed === id;
      pressed = null;
      if (!hit) return;
      if (id.startsWith('station')) {
        const station = radio.stations()[Number(id.slice(7))];
        if (station) radio.tune(station.id === radio.current()?.id ? null : station.id);
      } else if (id === 'up' || id === 'down') {
        volume = Math.max(0,Math.min(100,volume+(id === 'up' ? 10 : -10)));
        radio.saveVolume?.(volume);
      } else if (id === 'visualizer') viz.toggle(timeNow());
      else tab = id;
    },
    paint(api) {
      const {wipe,ink,text,screen} = api;
      const now = timeNow();
      const held = radio.focused?.() ?? true;
      if (held !== focused) {
        focused = held;
        if (held) viz.interact(now);
        else awakeUntil = now + 8000;
      }
      const idle = !held && now >= awakeUntil && !api.pen.down;
      if (idle !== sleeping) {
        sleeping = idle;
        pressed = null;
        dirty = true;
        if (idle) viz.sleep();
      }
      if (sleeping) {
        const freeze = !!reduce?.matches;
        if (!dirty && still === freeze && (freeze || now < next || radio.visible?.() === false)) return false;
        still = freeze;
        stone ??= stoneScreensaver();
        stone(screen.pixels,freeze ? 0 : radio.clock()/1000);
        next = now + 125;
        dirty = false;
        return;
      }
      if (!dirty && now < next) return false;
      const selected = radio.current();
      const signal = tab === 'radio' ? radio.signal(viz.active ? 20 : 10) : null;
      if (viz.paint(api, selected?.id, selected && volume ? signal : null, now)) {
        dirty = false;
        next = now + 50;
        return;
      }
      next = now + 100;
      if (tab === 'asks') {
        asksPage ??= painter(156,155);
        if (paintAsks({...asksPage,queue,force:dirty}) === false) return false;
      }
      dirty = false;
      wipe(coal);
      const date = new Date(radio.clock());
      const time = date.toISOString().slice(11,16);
      const label = (str,x,y,size,color) => ink(color).write(str,{x:x-Math.floor(text.width(str,size)/2),y,size});
      const tabs = privateFeed ? ['Radio','Clock','Aesel'] : ['Radio','Clock'];
      for (let y=0;y<256;y++) {
        const [l,r] = poolSpan(y);
        if (!r) continue;
        ink('#1e4957').box(l+3,y,r-l-6,1);
        ink(coal).box(l+5,y,r-l-10,1);
        const row = rowAt(y);
        if (!row || tab === 'asks') continue;
        if (row.id === 'tabs') {
          tabs.forEach((name,i) => {
            const dx = (row.r-row.l)/tabs.length;
            const active = (name === 'Aesel' ? 'asks' : name.toLowerCase()) === tab;
            ink(active ? amber : '#284156').box(row.l+i*dx,y,dx-2,1);
          });
        } else if (tab === 'radio' && row.id === 'volume') {
          ink('#203e50').box(row.l,y,row.viz-row.l-3,1);
          ink(pressed === 'visualizer' ? amber : viz.enabled ? mint : '#284156').box(row.viz,y,row.r-row.viz,1);
        } else if (tab === 'radio' && (y-55)%30 < 27) {
          const i = Math.floor((y-55)/30);
          const on = radio.stations()[i]?.id === selected?.id;
          ink(pressed === row.id ? amber : on ? mint : '#17374b').box(row.l,y,row.r-row.l,1);
          ink(on ? coal : mint).box(row.l+3,y,2,1);
        }
      }
      if (tab === 'asks') {
        for (let y=0;y<155;y++)
          screen.pixels.set(asksPage.screen.pixels.subarray(y*624,(y+1)*624),((y+49)*256+39)*4);
        label('Radio',118,26,2,mint);
        return;
      }
      const nav = rowAt(194);
      tabs.forEach((name,i) => label(name,nav.l+(i+.5)*(nav.r-nav.l)/tabs.length-1,190,1,
        (tab==='asks'?'aesel':tab) === name.toLowerCase() ? coal : '#fff5df'));
      if (tab === 'clock') {
        label(time,93,85,3,mint);
        label('UTC',94,121,2,amber);
        return;
      }
      const {radioWave,radioNow} = signal;
      const title = radioNow?.title || (selected ? radio.status() : 'OFF');
      let line = String(title).slice(0,22);
      while (line && text.width(line)>100) line=line.slice(0,-1);
      label(line,119,17,1,selected ? mint : amber);
      for (let i=0;i<65;i++) {
        const trace = radioWave?.channels[i<33 ? 0 : 1];
        const j = Math.floor(i%33*(trace?.length || 0)/66)*2;
        const peak = Math.max(Math.abs(trace?.[j] || 0),Math.abs(trace?.[j+1] || 0));
        const h = Math.min(10,1+Math.round(peak*.6));
        ink(i<33 ? mint : amber).box(60+i*2,39-h,1,2*h);
      }
      radio.stations().forEach((station,i) => {
        const y=68+i*30, row=rowAt(y);
        const size=text.width(station.label,2) <= row.r-row.l-16 ? 2 : 1;
        label(station.label,(row.l+row.r)/2+2,y-4*size,size,
          selected?.id === station.id || pressed === row.id ? coal : '#f7f5e7');
      });
      label('-',42,155,2,mint);
      label('+',127,155,2,mint);
      for (let i=0;i<10;i++) ink(i*10<volume ? mint : '#45606e').box(55+i*6,160-i/2,4,8+i/2);
      const row = rowAt(164);
      label(viz.enabled ? 'Viz on' : 'Viz off', (row.viz+row.r)/2, 160, 1,
        viz.enabled || pressed === 'visualizer' ? coal : '#fff5df');
    },
  };
}
