// The room shares a station. Each visitor has their own wrist controls,
// volume and tab. Only a private ticket feed can open the Aesel page.
import { wristPiece, wristRadioRows } from '../wrist.mjs';
import { ticketQueue, paint as paintTickets } from './tickets.mjs';

const apps = [{ id:'radio', label:'Radio' }, { id:'clock', label:'Clock' }];
const privateApps = [...apps, { id:'tickets', label:'Aesel' }];
const back = (x,y) => x >= 75 && x < 133 && y >= 0 && y < 20;

// The same public collection used for bike decor. Never send credentials,
// follow a URL outside this artist's painting namespace, or read drafts.
const collection = 'https://aesthetic.computer/media-collection?for=%40dreamdealer/painting';
const painting = /^https:\/\/aesthetic\.computer\/media\/@dreamdealer\/(?:auth0\|[a-f\d]+\/)?painting\/[\d.]+\.png$/;

async function publicFile(url) {
  const r = await fetch(url, { credentials:'omit', signal:AbortSignal.timeout(8000) });
  if (!r.ok || !['https://aesthetic.computer','https://user.aesthetic.computer'].includes(new URL(r.url).origin))
    throw Error('Painting unavailable');
  return r;
}

async function readSlide(url, w, h) {
  const response = await publicFile(url);
  const blob = await response.blob();
  if (blob.type !== 'image/png') throw Error('Expected a PNG');
  const art = await createImageBitmap(blob);
  try {
    const canvas = document.createElement('canvas');
    canvas.width = w;
    canvas.height = h;
    const ctx = canvas.getContext('2d');
    const scale = Math.min(w/art.width, h/art.height);
    const width = Math.max(1, Math.round(art.width*scale)), height = Math.max(1, Math.round(art.height*scale));
    ctx.fillStyle = '#100d17';
    ctx.fillRect(0,0,w,h);
    ctx.imageSmoothingEnabled = scale < 1;
    ctx.imageSmoothingQuality = 'high';
    ctx.drawImage(art, (w-width)>>1, (h-height)>>1, width, height);
    return ctx.getImageData(0,0,w,h).data;
  } finally { art.close(); }
}

// Keep only panel-sized frames. Start the current slide first and decode
// serially, so the whole room never has to wait for one late painting.
export function poolSlides(files = async () => (await (await publicFile(collection)).json()).files, read = readSlide) {
  let frames = [], refreshing = false, retry = 0;
  const index = (utc, count) => Math.floor(utc/8000) % count;
  async function refresh(utc, w, h) {
    refreshing = true;
    retry = utc + 60000;
    try {
      const list = await files();
      const urls = [...new Set(list.filter(url => typeof url === 'string' && painting.test(url)))].slice(-12);
      frames = Array(urls.length);
      for (let n=0; n<urls.length; n++) {
        const i = (index(utc,urls.length) + n) % urls.length;
        try { frames[i] = await read(urls[i],w,h); } catch { /* skip broken images */ }
      }
      if (frames.some(Boolean)) retry = utc + 15*60000;
    } catch { frames = []; } finally { refreshing = false; }
  }
  return (utc, w, h) => {
    if (!refreshing && utc >= retry) void refresh(utc,w,h);
    for (let n=0; n<frames.length; n++) {
      const image = frames[(index(utc,frames.length)+n) % frames.length];
      if (image) return image;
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
        const image = slide(radio.clock(), width, height);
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
