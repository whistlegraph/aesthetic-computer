// The room shares a station. Each visitor has their own wrist controls,
// volume and tab. Only a private ticket feed can open the Aesel page.
import { wristPiece, wristRadioRows } from '../wrist.mjs';
import { ticketQueue, paint as paintTickets } from './tickets.mjs';

const apps = [{ id:'radio', label:'Radio' }, { id:'clock', label:'Clock' }];
const privateApps = [...apps, { id:'tickets', label:'Aesel' }];
const back = (x,y) => x >= 75 && x < 133 && y >= 0 && y < 20;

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
      // One decode serves both surfaces. Preserve the full work on the
      // bank and crop symmetrically to fill the glass on the wall TV.
      const draw = scale => {
        const width = Math.max(1, Math.round(aw*scale)), height = Math.max(1, Math.round(ah*scale));
        ctx.fillStyle = '#100d17';
        ctx.fillRect(0,0,w,h);
        ctx.imageSmoothingEnabled = scale < 1;
        ctx.imageSmoothingQuality = 'high';
        ctx.drawImage(art, (w-width)>>1, (h-height)>>1, width, height);
        return ctx.getImageData(0,0,w,h).data;
      };
      const fit = Math.min(w/aw, h/ah), fill = Math.max(w/aw, h/ah);
      const bank = draw(fit);
      return { bank, wall:fit === fill ? bank : draw(fill) };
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
// a refresh so a slow or broken preview never flashes the controls.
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
  return (utc, w, h, surface = 'bank') => {
    if (!refreshing && utc >= retry) void refresh(utc,w,h);
    for (let n=0; n<frames.length; n++) {
      const image = frames[(index(utc,frames.length)+n) % frames.length];
      if (image) {
        const frame = typeof image === 'function' ? image(utc) : image;
        return frame[surface] ?? frame;
      }
    }
    return null;
  };
}

export function poolPiece(radio, slide = typeof document === 'undefined' ? null : poolSlides()) {
  let shown = null, aimed = false;
  const queue = ticketQueue();
  let tab = 'radio', privateFeed = false, returning = false, volume = 100;
  let dirty = true, next = 0;
  const face = wristPiece({ press(id) {
    if (id.startsWith('tune:')) {
      const station = id.slice(5);
      radio.tune(station === radio.current()?.id ? null : station);
    } else if (id === 'volume-up' || id === 'volume-down') {
      volume = Math.max(0, Math.min(100, volume + (id === 'volume-up' ? 10 : -10)));
    } else if (id === 'clock' || id === 'radio' || (privateFeed && id === 'tickets')) {
      tab = id;
    }
  }});
  return {
    get surface() { return shown ?? tab; },
    get volume() { return volume / 100; },
    receive(board, now) {
      queue.receive(board, now);
      if (!!board !== privateFeed) {
        privateFeed = !!board;
        tab = privateFeed ? 'tickets' : 'radio';
        returning = false;
        dirty = true;
      }
    },
    act(api) {
      const e = api.event;
      const here = e.x >= 0 && e.y >= 0;
      if (here !== aimed) dirty = true;
      aimed = here;
      if (tab === 'tickets') {
        if (e.is('touch')) returning = back(e.x,e.y);
        if (e.is('lift')) {
          if (returning && back(e.x,e.y)) tab = 'radio';
          returning = false;
          dirty = true;
        }
      } else {
        face.act(api);
        if (e.is('touch') || e.is('lift')) dirty = true;
      }
    },
    paint(api) {
      // Looking away returns the wall to the exhibition. Aim or dock
      // to use the original radio, clock and personal ticket controls.
      if (!aimed && slide) {
        const { width, height, pixels } = api.screen;
        const image = slide(radio.clock(), width, height, 'wall');
        if (image) {
          if (shown === image) return false;
          pixels.set(image);
          shown = image;
          return;
        }
      }
      if (shown) { shown = null; dirty = true; }
      if (tab === 'tickets') {
        const changed = paintTickets({ ...api, queue, force:dirty });
        dirty = false;
        if (changed === false) return false;
        api.ink('#271f46').box(75, 0, 58, 20);
        api.ink('#ffffff').write('Radio', { center:'x', y:6 });
        return;
      }
      const now = performance.now();
      if (!dirty && now < next) return false;
      next = now + 100;
      dirty = false;
      const selected = radio.current();
      const date = new Date(radio.clock());
      face.set({ items:privateFeed ? privateApps : apps, tab, overlayCursor:true,
        time:{ h:date.getUTCHours(), m:date.getUTCMinutes() },
        rows:tab === 'radio' ? wristRadioRows(radio.stations(), selected) : [],
        radioStatus:'Pool ' + (selected && !volume ? selected.label : radio.status()) + ' ' + volume + '%',
        ...(tab === 'radio' ? radio.signal() : {}),
      });
      face.paint(api);
    },
  };
}
