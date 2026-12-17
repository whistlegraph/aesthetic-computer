// One independent picture and its sound cues fit in the existing 8 KiB
// room envelope. No game code, URLs, file names or media decoders on the wire.
const LIMIT = 4800;
export const PREVIEW_FPS = 10, WATCH_FPS = 60, REFRESH_MS = 600;
export const HOLD_MS = 2000;
const BYTES_PER_MS = 256 * 1024 / 1000;

// Let adjacent frames land a little early without accumulating drift or
// paying back a network stall with a burst. Dense pictures also cost time.
export function pictureClock(tolerance=.5) {
  let due = -Infinity, rate;
  return {
    ready(now, fps) {
      return fps !== rate || now >= due - (fps ? tolerance * 1000 / fps : 0);
    },
    sent(now, fps, bytes) {
      const interval = fps ? Math.max(1000 / fps, bytes / BYTES_PER_MS) : REFRESH_MS;
      if (fps !== rate || now - due >= interval) due = now;
      due += interval;
      rate = fps;
    },
    reset() { due = -Infinity; },
  };
}

// Dense 256px pictures can still fit by using four bits per channel and
// reusing colours or the row above. A packet starts with an empty palette.
// The two high bits are a run of 1..3, or zero followed by length minus one.
const INDEXED=1, RGB=2, ABOVE=62, LITERAL=63;
function indexedPicture(pixels,grid,bytes,span) {
  for (let row=0;row<65536;row+=256) {
    // Extend the edges of the stone instead of encoding scenery behind the
    // bevel. Leave four texels on either side for texture filtering.
    const edge=span?.(row>>8);
    const left=row+(edge ? Math.max(0,edge[0]-4) : 0);
    const right=row+(edge?.[1] ? Math.min(256,edge[1]+4) : 256);
    for (let p=left;p<right;p++) {
      const i=p*4;
      grid[p]=((pixels[i]&240)<<4) | (pixels[i+1]&240) | (pixels[i+2]>>4);
    }
    if (left>row) grid.fill(grid[left],row,left);
    if (right<row+256) grid.fill(grid[right-1],right,row+256);
  }
  const palette=new Uint16Array(ABOVE).fill(65535);
  let n=1, next=0;
  bytes[0]=INDEXED;
  for (let p=0;p<65536;) {
    const colour=grid[p], limit=Math.min(256,65536-p);
    let run=1, above=0;
    while (run<limit && grid[p+run]===colour) run++;
    if (p>=256) while (above<limit && grid[p+above]===grid[p+above-256]) above++;
    const copy=above>=run && above>1;
    const count=copy ? above : run;
    const slot=copy ? ABOVE : palette.indexOf(colour);
    bytes[n++]=(slot<0 ? LITERAL : slot) | (count<4 ? count<<6 : 0);
    if (count>=4) bytes[n++]=count-1;
    if (slot<0) {
      palette[next++%ABOVE]=colour;
      bytes[n++]=colour>>8;
      bytes[n++]=colour&255;
    }
    if (n>=LIMIT) return 0;
    p+=count;
  }
  return n;
}

const rgba = new Uint8ClampedArray(4), word = new Uint32Array(rgba.buffer);
function colourWord(r,g,b) {
  rgba[0]=r; rgba[1]=g; rgba[2]=b; rgba[3]=255;
  return word[0];
}
function readIndexed(data,words) {
  const palette=words && new Uint32Array(ABOVE);
  let pos=0, next=0;
  for (let i=1;i<data.length;) {
    const header=data.charCodeAt(i++), slot=header&63;
    const count=(header>>6) || data.charCodeAt(i++)+1;
    if (!count || pos+count>65536) return false;
    if (slot===ABOVE) {
      if (pos<256) return false;
      if (words) words.copyWithin(pos,pos-256,pos-256+count);
    } else {
      let index=slot;
      if (slot===LITERAL) {
        if (i+2>data.length || data.charCodeAt(i)>15) return false;
        const rgb=data.charCodeAt(i++)*256+data.charCodeAt(i++);
        index=next++%ABOVE;
        if (words) palette[index]=colourWord((rgb>>8)*17,((rgb>>4)&15)*17,(rgb&15)*17);
      } else if (index>=next) return false;
      if (words) words.fill(palette[index],pos,pos+count);
    }
    pos+=count;
  }
  return pos===65536;
}

// Keep even single-channel fades on flat art. When the audience supports
// the new formats, try full RGB before the indexed picture. Sample a
// smaller grid for noise. The old reader still gets RGB565 throughout.
export function packPicture(pixels,grid,span) {
  const bytes = new Uint8Array(LIMIT);
  for (const size of [256,128,64,48]) {
    let n = 1, last = -1, run = 0;
    const full = size===256 && !!grid;
    bytes[0] = full ? RGB : size === 256 ? 0 : size;
    const step = 256/size;
    for (let y=0; y<size && n<LIMIT; y++) {
      const row = Math.floor((y+.5)*step)*256;
      for (let x=0; x<size && n<LIMIT; x++) {
        const i = (row+Math.floor((x+.5)*step))*4;
        const rgb = full ? (pixels[i]<<16) | (pixels[i+1]<<8) | pixels[i+2]
          : ((pixels[i]&248)<<8) | ((pixels[i+1]&252)<<3) | (pixels[i+2]>>3);
        if (size !== 48) {
          if (rgb === last && bytes[run]<255) { bytes[run]++; continue; }
          run = n;
          bytes[n++] = 1;
        }
        if (full) bytes[n++] = rgb>>16;
        bytes[n++] = (rgb>>8)&255;
        bytes[n++] = rgb&255;
        last = rgb;
      }
    }
    if (full && n>=LIMIT) n=indexedPicture(pixels,grid,bytes,span);
    if (n && n<LIMIT) {
      const packed = bytes.subarray(0,n);
      return packed.toBase64?.() ?? btoa(String.fromCharCode(...packed));
    }
  }
}

// Validate the entire run count on the relay without expanding the picture.
export function readPicture(text, pixels) {
  if (typeof text !== 'string' || text.length > LIMIT*4/3) return false;
  let data;
  try { data = atob(text); } catch { return false; }
  const header=data.charCodeAt(0), full=header===RGB;
  const size = full ? 256 : header || 256, raw = size === 48;
  const words = pixels && new Uint32Array(pixels.buffer,pixels.byteOffset,256*256);
  if (size===INDEXED) return readIndexed(data,words);
  if (![256,128,64,48].includes(size) || (data.length-1)%(raw?2:full?4:3)) return false;
  const scale = 256/size;
  let pos = 0;
  for (let i=1;i<data.length;) {
    const count = raw ? 1 : data.charCodeAt(i++);
    if (!count || pos+count>size*size) return false;
    if (!words) { pos+=count; i+=full?3:2; continue; }
    if (full) {
      const colour=colourWord(data.charCodeAt(i++),data.charCodeAt(i++),data.charCodeAt(i++));
      words.fill(colour,pos,pos+count);
      pos+=count;
      continue;
    }
    const rgb = data.charCodeAt(i++)*256 + data.charCodeAt(i++);
    const r=rgb>>11, g=(rgb>>5)&63, b=rgb&31;
    const colour=colourWord(r*255/31,g*255/63,b*255/31);
    // Fill whole runs on the first scanline and copy each completed row.
    for (let end=pos+count;pos<end;) {
      const x=pos%size, y=Math.floor(pos/size), span=Math.min(end-pos,size-x);
      const row=Math.floor(y*scale)*256;
      words.fill(colour,row+Math.floor(x*scale),row+Math.floor((x+span)*scale));
      if (x+span===size) for (let j=row+256;j<Math.floor((y+1)*scale)*256;j+=256)
        words.copyWithin(j,row,row+256);
      pos+=span;
    }
  }
  return pos === size*size;
}

const drums = new Set(['kick','snare','clap','hat','bell','ding','gong','block','whoosh','glass','glass-shard','body-impact','gunshot','smg-shot']);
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
  const viewers = new WeakMap(), clock = pictureClock(.85), preview = pictureClock(.1);
  let owner, last=-Infinity, audience, picture, demand, indexed;
  let pending = new WeakMap();
  const rate = ws => viewers.get(ws) ?? PREVIEW_FPS;
  function updateDemand(leaving) {
    if (!owner || !viewers.has(owner)) return;
    let fps = 0, legacy = false;
    for (const ws of audience.keys()) if (ws !== owner && ws !== leaving) {
      fps = Math.max(fps,rate(ws));
      if (!viewers.has(ws)) legacy=true;
    }
    // A page from before oskie-watch only understands the RGB565 stream.
    const full = !legacy && fps===WATCH_FPS;
    if (fps !== demand || full !== indexed) {
      sendText(owner,JSON.stringify({type:'oskie-demand',fps,indexed:full}));
      demand = fps;
      indexed = full;
    }
  }
  function stop(ws) {
    if (ws!==owner) return;
    for (const other of audience.keys()) if (other !== owner) sendText(other,'{"type":"oskie-end"}');
    owner=audience=picture=demand=null;
    pending=new WeakMap();
    clock.reset();
    preview.reset();
    last=-Infinity;
  }
  return {
    stop,
    leave(ws) {
      stop(ws);
      viewers.delete(ws);
      pending.delete(ws);
      if (audience?.has(ws)) updateDemand(ws);
    },
    watch(ws,fps,now) {
      if (![0,PREVIEW_FPS,WATCH_FPS].includes(fps) || viewers.get(ws) === fps) return;
      viewers.set(ws,fps);
      pending.delete(ws);
      if (owner && now-last >= HOLD_MS) stop(owner);
      if (fps && owner && ws !== owner && ws.bufferedAmount < 16384)
        sendText(ws,JSON.stringify({type:'oskie-frame',picture,sounds:[]}));
      updateDemand();
    },
    frame(ws, data, clients, now) {
      if (owner && now-last >= HOLD_MS) stop(owner);
      if (owner && owner!==ws) return;
      if (!clock.ready(now,WATCH_FPS) || !readPicture(data.picture)) return;
      last=now;
      owner=ws;
      audience=clients;
      picture=data.picture;
      updateDemand();
      const sounds=soundCues(data.sounds);
      const text=JSON.stringify({type:'oskie-frame',picture,sounds});
      clock.sent(now,WATCH_FPS,text.length);
      const far=preview.ready(now,PREVIEW_FPS);
      if (far) preview.sent(now,PREVIEW_FPS,text.length);
      for (const other of clients.keys()) {
        if (other === owner) continue;
        if (other.bufferedAmount >= 16384) { pending.delete(other); continue; }
        const fps=rate(other);
        if (fps === WATCH_FPS) sendText(other,text);
        else if (fps) {
          // Collect notes between previews only for viewers present at
          // the time. A late arrival starts with a silent still.
          const notes=pending.get(other);
          if (!far) {
            if (sounds.length) pending.set(other,notes ? notes.concat(sounds).slice(0,8) : sounds);
          } else if (notes) {
            sendText(other,JSON.stringify({type:'oskie-frame',picture,sounds:notes.concat(sounds).slice(0,8)}));
            pending.delete(other);
          } else sendText(other,text);
        }
      }
    },
  };
}
