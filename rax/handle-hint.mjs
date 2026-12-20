import { model, smallWidth } from './paint.mjs';
import { hintSpans, smallSpanWidth, drawSpans } from './highlight.mjs';
import { HANDLE_BEAT } from './handle-alert.mjs';

const reasons = {
  bops:'to count bops', items:'to pick up items', games:'to play this game',
  chat:'to chat', paint:'to paint', radio:'to tune the radio', piano:'to pick a voice',
};
const ink = 0x150e25, paper = 0xfffbf0, pink = 0xff436c, gold = 0xffdf52, mint = 0x64ffcf;
const handle = [
  '  #####  ',
  ' #     # ',
  '#  ###  #',
  '# #  #  #',
  '# #  #  #',
  '#  ## ## ',
  '#        ',
  ' #      #',
  '  ###### ',
];

// A key-sized @ springs open. The warning brackets come apart on
// the next notes and the last one sends the stars flying out.
function burst(box, frame, reduced) {
  const t = reduced ? 1 : (frame-3)/15;
  const p = reduced ? 4 : Math.round(2 + 3*Math.sin(t * Math.PI * .85));
  if (!reduced) {
    for (const side of [-1,1]) for (const up of [-1,1]) {
      const r = Math.round(22 + 53*t), len = Math.round(16*(1-t));
      if (!len) continue;
      const x = side * (r+9), y = up * (r-4), c = frame < 9 ? mint : gold;
      const l = side < 0 ? x : x-len+2, top = up < 0 ? y : y-len+2;
      box(l-1,y-1,len+2,4,ink); box(x-1,top-1,4,len+2,ink);
      box(l,y,len,2,c); box(x,top,2,len,c);
    }
    for (let i=0; i<12; i++) {
      const a = Math.PI*i/6 + t*.45, d = 15 + t*(i%2 ? 45 : 81);
      const x = Math.round(Math.cos(a)*d), y = Math.round(Math.sin(a)*d*.8);
      const k = (frame + i*2) % 4 + 2, c = [gold,mint,pink,paper][i%4];
      box(x-k-1,y-1,2*k+3,3,ink); box(x-1,y-k-1,3,2*k+3,ink);
      box(x-2,y-2,5,5,ink);
      box(x-k,y,2*k+1,1,c); box(x,y-k,1,2*k+1,c); box(x-1,y-1,3,3,c);
    }
  }
  const r = p*6 + 2;
  for (const [s,c] of [[r+2,ink],[r,mint],[r-2,ink]]) {
    const cut = Math.floor(s/3);
    box(-s+cut,-s,2*s-2*cut,2*s,c);
    box(-s,-s+cut,2*s,2*s-2*cut,c);
    box(-s+4,-s+4,2*s-8,2*s-8,c);
  }
  handle.forEach((row,j) => [...row].forEach((ch,i) => {
    if (ch==='#') box((i-4.5)*p,(j-4.5)*p,p,p,frame < 10 ? paper : mint);
  }));
}

// Leave the hit target still. Only the light, rays and brackets dance.
export function makeHandleHint() {
  let key, mesh;
  const action = 'Get a handle';
  const keys = hintSpans('{H} ' + action, paper);
  const touch = hintSpans(action, paper);
  const invite = [{art:{rows:handle, ink:{'#':0xff94c4}}}, ...touch];
  return function place(hint, input, pack, W, H, unit, pixelScale, now, reduced) {
    const {reason, opening} = hint, active = !!(reason || opening);
    const why = reasons[reason] || '';
    const spans = input === 'keys' ? keys : active ? touch : invite;
    const u = Math.min(unit, Math.max(1, Math.floor(Math.min(W/105,H/50))));
    const size = !active || W < 148*u || H < 96*u ? 1 : W >= 620*u && H >= 300*u ? 3 : 2;
    const sub = size===3 ? 2 : 1;
    const title = smallSpanWidth(spans, size);
    const w = (active ? Math.max(title, smallWidth(why)*sub) + 30 : title + 8) * u;
    const h = Math.max((active ? 24 + 12*size + 8*sub : 15)*u, input==='touch'? Math.ceil(44/pixelScale) : 0);
    const at = active ? pack.claim('trial-handle', {x:(W-w)/2, y:(H-h)/2, w, h}) :
      pack.reserve('trial-handle', 'tc', w, h);
    if (!at) return;
    const x = at.x + w/2 - W/2, y = H/2 - at.y - h/2;
    const beat = !active || reduced ? 0 : Math.max(0,(now - hint.at)/HANDLE_BEAT);
    const frame = opening ? Math.min(18,Math.floor(beat*3)) : Math.floor(beat);
    const next = [x,y,w,h,u,size,input,reason,opening,frame,reduced].join('|');
    if (key !== next) {
      key = next;
      mesh = model(({rect:raw, text, small}) => {
        const rect = (x,y,z,w,h,c) => raw(-x-w,y,z,w,h,c);
        const box = (l,t,w,h,c) => rect(x+l*u,y-(t+h)*u,.000006,w*u,h*u,c);
        const line = (offset, color) => {
          if (spans[0].cap) Object.assign(spans[0], {color, lit:opening});
          drawSpans({rect,text,small}, spans, x, y-offset*u, size*u, {tiny:true,shadow:ink});
        };
        if (!active) return line(-3, 0xff94c4);

        if (opening && (frame >= 3 || reduced)) return burst(box, frame, reduced);

        const hit = !reduced && (frame===0 || frame===3);
        const singing = frame===5 || frame===7 || frame===8 || frame===10;
        const flash = opening ? mint : hit || singing ? gold : pink;
        const edge = w/u/2-5, top = -size*6-3, bottom = size*6+4+8*sub;
        // Clipped corners, warning stripes and a pair of closing sights.
        box(-edge+3,top,2*edge-6,bottom-top,ink);
        box(-edge,top+3,2*edge,bottom-top-6,ink);
        for (const side of [-1,1]) {
          const arm = edge + (hit ? 4 : 1);
          const strip = (d,t,a,b,c) => box(side<0 ? -d : d-a,t,a,b,c);
          for (const dy of [top, bottom-3]) {
            strip(arm,dy,16,3,ink);
            strip(arm-1,dy+1,14,1,flash);
          }
          strip(arm,top+3,3,bottom-top-6,ink);
          strip(arm-1,top+3,1,bottom-top-6,flash);
          for (let j=0; j<3; j++) for (let k=0; k<4; k++)
            strip(edge-2-k,1+j*6+k-7,2,1,j===1 ? gold : flash);
        }
        // A little rotating beacon watches from the top of the sign.
        const b = top - (hit || singing ? 11 : 9);
        box(-10,b+9,20,4,ink);
        box(-8,b+3,16,9,ink); box(-6,b,12,12,ink);
        box(-6,b+4,12,6,opening ? mint : pink); box(-5,b+2,10,8,opening ? mint : pink);
        box(-4+(frame%5),b+2,5,1,paper);
        box(-8,b+10,16,1,flash);
        box(-4,b+5,2,3,ink); box(2,b+5,2,frame%16===13 ? 1 : 3,ink);
        if (singing) box(-1,b+7,2,2,ink);
        for (const side of [-1,1]) {
          const d = hit ? 19 : singing ? 17 : 15;
          box(side*d-3,b+6,6,2,ink); box(side*d-2,b+6,4,1,gold);
          for (let i=0;i<3;i++) box(side*(d-5+i)-1,b+2-i,2,2,flash);
        }
        line(-size*3+(opening ? 2 : 0), hit ? paper : gold);
        if (why) small(why,x,y-(size*6+1+sub)*u,0,u*sub,gold);
      });
    }
    return {at, mesh, label:why ? action + ' ' + why : action};
  };
}
