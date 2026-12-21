import { model, smallWidth } from './paint.mjs';
import { symbolSquares } from './symbols.mjs';
import { studioNames } from './studio-platforms.mjs';

// The public destinations in toolchain/tv/rax-live/wall/layout.mjs share
// one handle. Only confirmed names from the room's camera reach the sign.
const handle = '@whistlegraph';
const services = [
  ['tiktok', studioNames.tiktok, 0x8dffef],
  ['twitch', studioNames.twitch, 0xd9beff],
  ['youtube', studioNames.youtube, 0xffb9c6],
  ['instagram', studioNames.instagram, 0xff9bd1],
];
const cache = new Map();
export function liveChannels(platforms) {
  if (!Array.isArray(platforms)) return null;
  const mask = services.reduce((bits, [name], i) => platforms.includes(name) ? bits | (1 << i) : bits, 0);
  if (!mask) return null;
  if (!cache.has(mask)) {
    const channels = services.filter((_, i) => mask & (1 << i));
    const label = handle + ' is live on ' + channels.map(([,name]) => name).join(', ') + '.';
    cache.set(mask, { label, stack: sign(channels,'stack'), row: sign(channels,'row'), compact: sign(channels,'compact') });
  }
  return cache.get(mask);
}

// The TV draws the same type and hand-pixelled marks as the broadcast's
// periodic invitation. Coordinates here run down from the top left.
function sign(channels, layout) {
  const stacked = layout === 'stack', icons = layout === 'compact';
  const line = icons ? 16*channels.length-6 : channels.reduce((n,[,name])=>n + 13 + smallWidth(name) + 6,-6);
  const listWidth = Math.max(...channels.map(([, name]) => 13 + smallWidth(name)));
  const header = 27 + smallWidth(handle);
  const w = 8 + (stacked ? smallWidth(handle) : Math.max(header,line));
  const h = stacked ? 28 + 12 * channels.length : 29;
  function draw(rect, text) {
    const white = 0xffffff;
    rect(0,0,w,h,0x140d23);
    const start = stacked ? 0 : Math.floor((w-header)/2);
    const flag = stacked ? w : 23;
    rect(start,0,flag,12,0xbd1747);
    text('LIVE',start + Math.floor((flag-smallWidth('LIVE'))/2),3,white);
    text(handle,stacked ? 4 : start+27,stacked ? 15 : 3,white);
    let x = stacked ? Math.floor((w-listWidth)/2) : Math.floor((w-line)/2), y = stacked ? 26 : 15;
    for (const [key,name,ink] of channels) {
      symbolSquares(key,white,(dx,dy,color)=>rect(x+dx,y+dy,1,1,color));
      if (!icons) text(name,x+13,y+2,ink);
      if (stacked) y += 12;
      else x += icons ? 16 : 19 + smallWidth(name);
    }
  }
  return { w, h, draw };
}

// Reserve last so the QR, controller and play action keep their positions.
let last;
export function guestLiveSign(pack, W, H, live) {
  for (const art of [live.stack,live.row,live.compact]) {
    for (let u = W>=560 && H>=290 ? 2 : 1; u>=1; u--) {
      const w = art.w*u, h = art.h*u;
      const at = pack.place('guest-live',{x:0,y:Math.floor((H-h)/2),w,h});
      if (!at) continue;
      const key = [W,H,at.x,at.y,w,h].join('/');
      if (last?.art !== art || last.key !== key) {
        const left = at.x-W/2, top = H/2-at.y;
        const mesh = model(({rect,small}) => {
          art.draw((x,y,width,height,color) => {
            const z = width === art.w && height === art.h ? .000004 : .000002;
            rect(-left-(x+width)*u,top-(y+height)*u,z,width*u,height*u,color);
          }, (name,x,y,color) => small(name,left+(x+smallWidth(name)/2)*u,top-y*u,0,u,color));
        });
        last = { art, key, mesh };
      }
      return last.mesh;
    }
  }
}
