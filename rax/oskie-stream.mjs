// One independent picture and its sound cues fit in the existing 8 KiB
// room envelope. No game code, URLs, file names or media decoders on the wire.
const LIMIT = 4800;
export const FRAME_MS = 100;
export const HOLD_MS = 2000;

// Flat-colour art often fits at full resolution. Sample a smaller grid for
// complex scenes, with a fixed cost even for a game full of random noise.
export function packPicture(pixels) {
  const bytes = new Uint8Array(LIMIT);
  for (const size of [256,128,64,48]) {
    let n = 1, last = -1;
    bytes[0] = size === 256 ? 0 : size;
    const step = 256/size;
    for (let y=0; y<size && n<LIMIT; y++) {
      const row = Math.floor((y+.5)*step)*256;
      for (let x=0; x<size && n<LIMIT; x++) {
        const i = (row+Math.floor((x+.5)*step))*4;
        const rgb = ((pixels[i]&248)<<8) | ((pixels[i+1]&252)<<3) | (pixels[i+2]>>3);
        if (size !== 48) {
          if (rgb === last && bytes[n-3]<255) { bytes[n-3]++; continue; }
          bytes[n++] = 1;
        }
        bytes[n++] = rgb>>8;
        bytes[n++] = rgb&255;
        last = rgb;
      }
    }
    if (n<LIMIT) return btoa(String.fromCharCode(...bytes.subarray(0,n)));
  }
}

// Validate the entire run count on the relay without expanding the picture.
export function readPicture(text, pixels) {
  if (typeof text !== 'string' || text.length > LIMIT*4/3) return false;
  let data;
  try { data = atob(text); } catch { return false; }
  const size = data.charCodeAt(0) || 256, raw = size === 48;
  if (![256,128,64,48].includes(size) || (data.length-1)%(raw?2:3)) return false;
  const scale = 256/size;
  let pos = 0;
  for (let i=1;i<data.length;) {
    const count = raw ? 1 : data.charCodeAt(i++);
    const rgb = data.charCodeAt(i++)*256 + data.charCodeAt(i++);
    if (!count || pos+count>size*size) return false;
    if (!pixels) { pos+=count; continue; }
    const r=rgb>>11, g=(rgb>>5)&63, b=rgb&31;
    for (let end=pos+count;pos<end;pos++) {
      const x=pos%size, y=Math.floor(pos/size);
      for (let j=Math.floor(y*scale); j<Math.floor((y+1)*scale); j++) {
        for (let k=Math.floor(x*scale);k<Math.floor((x+1)*scale);k++) {
          const d=(j*256+k)*4;
          pixels[d]=r*255/31; pixels[d+1]=g*255/63; pixels[d+2]=b*255/31; pixels[d+3]=255;
        }
      }
    }
  }
  return pos === size*size;
}

const drums = new Set(['kick','snare','clap','hat','bell','block','whoosh','glass','glass-shard','body-impact','gunshot','smg-shot']);
export function soundCues(list) {
  const cues=[];
  if (Array.isArray(list)) for (const item of list.slice(0,8)) {
    if (!Array.isArray(item)) continue;
    const [kind,value,amount=kind==='tone' ? .12 : 1,pan=0]=item;
    if (!Number.isFinite(amount) || !Number.isFinite(pan)) continue;
    if (kind==='tone' && Number.isFinite(value))
      cues.push([kind,Math.max(20,Math.min(20000,value)),Math.max(.01,Math.min(2,amount))]);
    if (kind==='drum' && drums.has(value))
      cues.push([kind,value,Math.max(0,Math.min(1,amount)),Math.max(-1,Math.min(1,pan))]);
  }
  return cues;
}

// The first player holds the stone until leaving or a short network timeout.
// Don't let a congested viewer's video delay its next movement snapshot.
export function oskieRelay(sendText) {
  let owner, last=-Infinity, audience;
  function relay(message) {
    const text=JSON.stringify(message);
    for (const ws of audience.keys()) if (ws!==owner && ws.bufferedAmount<16384) sendText(ws,text);
  }
  function leave(ws) {
    if (ws!==owner) return;
    relay({type:'oskie-end'});
    owner=audience=null;
    last=-Infinity;
  }
  return {
    leave,
    frame(ws, data, clients, now) {
      if (owner && now-last < HOLD_MS && owner!==ws) return;
      if (now-last < FRAME_MS*.75 || !readPicture(data.picture)) return;
      last=now;
      owner=ws;
      audience=clients;
      relay({type:'oskie-frame',picture:data.picture,sounds:soundCues(data.sounds)});
    },
  };
}
