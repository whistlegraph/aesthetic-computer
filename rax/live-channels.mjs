import { model, smallWidth } from './paint.mjs';
import { symbolSquares } from './symbols.mjs';
import { liveBadges } from './tiktok-ui.mjs';
import { studioNames } from './studio-platforms.mjs';

// The public destinations in toolchain/tv/rax-live/wall/layout.mjs share
// one handle. The signed station also knows about channels added mid-show.
const handle = '@whistlegraph';
const services = [
  ['tiktok', studioNames.tiktok, 0x8dffef],
  ['twitch', studioNames.twitch, 0xd9beff],
  ['youtube', studioNames.youtube, 0xffb9c6],
  ['instagram', studioNames.instagram, 0xff9bd1],
];
const cache = new Map();
export function liveChannels(platforms, counts = null) {
  const mask = services.reduce((bits, [name], i) =>
    (Array.isArray(platforms) && platforms.includes(name)) || (counts && Object.hasOwn(counts,name))
      ? bits | (1 << i) : bits, 0);
  if (!mask) return null;
  // Keep one reading per set of destinations, even over a long show.
  const previous = cache.get(mask);
  if (previous?.counts === counts) return previous;
  const badges = liveBadges(counts ?? {})?.channels ?? [];
  const channels = services.filter((_, i) => mask & (1 << i)).map(([key,name,ink]) => {
    const badge = badges.find(c => c.platform === key);
    return [key, name, ink, badge?.value ?? (counts ? 'LIVE' : ''), badge?.label ?? name];
  });
  const label = handle + ' is live on ' + channels.map(c => c[4]).join(', ') + '.';
  const live = { label, counts, stack:sign(channels,'stack'), row:sign(channels,'row'), compact:sign(channels,'compact') };
  cache.set(mask, live);
  return live;
}

// The TV draws the same type and hand-pixelled marks as the broadcast's
// periodic invitation. Coordinates here run down from the top left.
function sign(channels, layout) {
  const stacked = layout === 'stack', icons = layout === 'compact';
  const items = channels.map(([key,name,ink,count]) => {
    const word = icons ? count : !stacked && count ? name+' '+count : name;
    return {key,word,ink,count,width:word ? 13+smallWidth(word) : 10};
  });
  const line = items.reduce((n,item)=>n + item.width + 5,-5);
  const numberWidth = stacked && items.some(item=>item.count)
    ? 5 + Math.max(smallWidth('9999'),...items.map(item=>smallWidth(item.count))) : 0;
  const listWidth = Math.max(...items.map(item=>item.width)) + numberWidth;
  const header = 27 + smallWidth(handle);
  const w = 8 + (stacked ? Math.max(smallWidth(handle),listWidth) : Math.max(header,line));
  const h = stacked ? 28 + 12 * channels.length : 29;
  function draw(rect, text) {
    const white = 0xffffff;
    const start = stacked ? 0 : Math.floor((w-header)/2);
    const flag = stacked ? w : 23;
    rect(start,0,flag,12,0xbd1747);
    text('LIVE',start + Math.floor((flag-smallWidth('LIVE'))/2),3,white);
    text(handle,stacked ? 4 : start+27,stacked ? 15 : 3,white);
    let x = stacked ? Math.floor((w-listWidth)/2) : Math.floor((w-line)/2), y = stacked ? 26 : 15;
    for (const {key,word,ink,width,count} of items) {
      symbolSquares(key,white,(dx,dy,color)=>rect(x+dx,y+dy,1,1,color));
      if (word) text(word,x+13,y+2,ink);
      if (stacked && count) text(count,x+listWidth-smallWidth(count),y+2,white);
      if (stacked) y += 12;
      else x += width + 5;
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
            const z = .000003;
            rect(-left-(x+width)*u,top-(y+height)*u,z,width*u,height*u,color);
          }, (name,x,y,color) => {
            const cx=left+(x+smallWidth(name)/2)*u;
            small(name,cx+u,top-(y+1)*u,.000002,u,0x12091d);
            small(name,cx,top-y*u,0,u,color);
          });
        });
        last = { art, key, mesh };
      }
      return last.mesh;
    }
  }
}
