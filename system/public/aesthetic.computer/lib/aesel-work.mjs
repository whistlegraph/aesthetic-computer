import {drawAgentMark} from "./agent-mark.mjs";
import {glyphs,ascent} from "./chunky-font.mjs";

// Only an explicitly submitted line may create work. A bare name and the
// old app shortcuts keep opening the Aesel site.
export function aeselLine(text) {
  const typed = typeof text==="string" && text.trim();
  if (!typed || /^aesel~tui$/i.test(typed)) return;
  return /^aesel\s+(.+)$/is.exec(typed)?.[1] ?? /^aesel~(.+)$/is.exec(typed)?.[1].replaceAll("~"," ").trim();
}

function subject($) {
  const handle = $.user?.sub && $.handle?.();
  return handle ? JSON.stringify([$.user.sub,handle]) : null;
}
const active = new Set(["working","reviewing","testing","deploying"]);
const finished = new Set(["failed","ready","live","cancelled"]);
const statuses = new Set(["queued",...active,...finished]);
const ok = ask => ask && /^[0-9a-f]{16}$/.test(ask.id) && /^(?:ac|rax)$/.test(ask.project) &&
  /^[a-z]{3,6}$/.test(ask.prox) && statuses.has(ask.status);
const short = ask => ask.id.slice(0,6);
// The queue's one-word reasons, said so a failed ask explains itself.
// "scope" is a worker declining: the code is outside what it may edit.
const reasons = new Map(Object.entries({scope:"out of reach",review:"review said no",regression:"test failed",
  syntax:"bad syntax",stale:"out of date",timeout:"timed out",capacity:"workers busy",login:"worker signed out",
  model:"model unavailable",interrupted:"interrupted",release:"release failed"}));
export const why = ask => reasons.get(ask.reason) || "failed";
function requestId() {
  const bytes = crypto.getRandomValues(new Uint8Array(16));
  return [...bytes].map(b=>b.toString(16).padStart(2,"0")).join("");
}

// The HUD lives for one visit and one account. Look for work begun in
// another tab infrequently, then track a running ask more closely.
export function aeselDesk() {
  let sub, board, poll, latest, next = 0, hide = 0, away = false, last, refresh = false;
  const retries = new Map(), pending = new Set(), watched = new Set();
  function reset() {
    for (const controller of pending) controller.abort();
    pending.clear();
    retries.clear();
    watched.clear();
    refresh = false;
    poll = latest = sub = board = last = undefined;
    next = hide = 0;
  }
  function identify($) {
    const current = subject($);
    if (sub!==current) {
      const hadBoard = !!board;
      reset();
      sub = current;
      if (hadBoard) $.needsPaint?.();
    }
    return current;
  }
  async function update($,line) {
    if (away) return;
    const account = identify($);
    if (!account || typeof $.authorize!=="function") {
      if (line) $.notice?.("Sign in with an AC handle");
      return;
    }
    // Explicit commands can overlap. Supersede only a background lookup.
    // Never cancel a submitted edit because another project was requested.
    if (poll) { poll.abort(); pending.delete(poll); poll = undefined; }
    if (pending.size>=8) return $.notice?.("Waiting for Aesel");
    if (pending.size) refresh = true;
    const controller = latest = new AbortController();
    if (!line) poll = controller;
    pending.add(controller);
    const current = () => !away && pending.has(controller) && account===subject($);
    const signal = AbortSignal.any([controller.signal,AbortSignal.timeout(12000)]);
    let idle = 30000, id;
    try {
      const token = await Promise.race([$.authorize(),new Promise(resolve=>{
        signal.addEventListener("abort",()=>resolve(null),{once:true});
      })]);
      if (!current()) return;
      if (!token) throw Error();
      const headers = {Authorization:"Bearer "+token};
      const init = {headers,signal,redirect:"error",cache:"no-store"};
      if (line) {
        // An intervening status lookup or another request mustn't turn a
        // lost receipt into two jobs. Keys live only for this visit.
        const create = !/^(?:status|cancel|patch)(?:\s|$)/i.test(line);
        id = retries.get(line) || requestId();
        if (create) {
          retries.set(line,id);
          if (retries.size>8) retries.delete(retries.keys().next().value);
        }
        headers["Content-Type"] = "application/json";
        init.method = "POST";
        init.body = JSON.stringify({line,request:id});
      }
      const res = await fetch("/rax/aesel/work",init);
      const result = await res.json();
      if (!current()) return;
      if (!res.ok) {
        if (controller!==latest) return;
        if (res.status===403 || (res.status===404 && !line) || result.disabled) {
          board = undefined;
          idle = Infinity;
        }
        if (res.status===401) board = undefined;
        if (line) $.notice?.(result.error || "Aesel unavailable");
        return;
      }
      if (!Array.isArray(result.board?.asks) || !result.board.asks.every(ok)) throw Error();
      if (line && retries.get(line)===id) retries.delete(line);
      const ask = result.ask;
      if (line && ok(ask) && typeof result.patch==="string")
        $.download("aesel-"+ask.project+"-"+short(ask)+".patch",result.patch,{type:"text/plain"});
      // A stale receipt may acknowledge its own command. Re-read the
      // combined board once the last overlapping request finishes.
      if (controller!==latest) return;
      const key = result.board.asks.map(a=>a.id+a.status+a.updated).join(",");
      if (!line && !board && key===last) return;
      board = result.board;
      if (ok(ask) && line) {
        board.asks = [ask,...board.asks.filter(other=>other.id!==ask.id)].slice(0,5);
        if (ask.status==="ready" && !result.patch) $.notice?.("aesel patch "+short(ask));
        else if (ask.reason) $.notice?.(short(ask)+" "+why(ask),["yellow","red"]);
      }
      // The strip fades in under a minute. An ask seen running here says
      // once why it failed, unless the line above just did.
      for (const a of board.asks) {
        if (!finished.has(a.status)) watched.add(a.id);
        else if (watched.delete(a.id) && a.status==="failed" && !line) $.notice?.(short(a)+" "+why(a),["yellow","red"]);
      }
      if (line && !board.asks.length) $.notice?.(board.online ? "Aesel ready" : "No workers online");
      if (line || key!==last) hide = board.active || board.waiting || !board.asks.length ? 0 : Date.now()+45000;
      last = key;
      if (line) {
        const input = $.system.prompt.input;
        if (aeselLine(input.text)===line) {
          input.clearUserText();
          input.blank();
          input.runnable = false;
        }
      }
    } catch {
      if (current() && line) $.notice?.("No receipt. Try aesel status.");
    } finally {
      const valid = current();
      pending.delete(controller);
      if (controller===poll) poll = undefined;
      if (valid) {
        next = refresh ? 0 : Date.now()+(board?.active || board?.waiting ? 2500 : idle);
        if (!pending.size) refresh = false;
        $.needsPaint?.();
      }
    }
  }
  return {
    enter() { reset(); away = false; },
    leave() { away = true; reset(); },
    submit:update,
    tick($) {
      if (away || !identify($)) return;
      if (hide && Date.now()>=hide) { board = undefined; hide = 0; $.needsPaint(); }
      if (!pending.size && Date.now()>=next) void update($);
    },
    current($) { return !away && sub && sub===subject($) ? board : undefined; },
  };
}

// Use the bundled pixels even while the prompt's remote fonts are loading.
// Cache the strip for this board. A frame only needs to place and paste it.
const strips = new WeakMap();
const advance = text => Array.from(text).reduce((n,ch)=>n+glyphs[ch][4],0);
function strip($,board,max,count) {
  const cached = strips.get(board);
  if (cached?.max===max && cached.count===count) return cached.bitmap;
  let width = 0;
  const rows = board.asks.slice(0,count).map(ask=>{
    const status = ask.status==="queued" && !board.online ? "waiting" : ask.status;
    const said = status==="failed" ? why(ask) : status;
    const color = status==="ready" || status==="live" ? [113,247,188] : status==="failed" ? [255,141,144] :
      active.has(status) ? [255,173,214] : [253,213,137];
    const label = ask.project.toUpperCase()+" "+ask.prox;
    const id = short(ask);
    // The bare status always fits the narrowest strip. A long reason may not.
    for (const parts of [[label,id,said],[ask.prox,id,said],[ask.prox,said],[id,said],[said],[status]]) {
      const size = 16+parts.reduce((sum,t)=>sum+advance(t)+4,-4);
      if (size>max) continue;
      width = Math.max(width,size);
      return {parts,color};
    }
  });
  if (rows.some(r=>!r)) return;
  const bitmap = $.painting(width,rows.length*12+1,p=>{
    p.wipe(26,15,44,244);
    rows.forEach(({parts,color},i)=>{
      const y = 3+i*12;
      if (i) p.ink(...color).box(5,y+2,3,3,"fill");
      let x = 13;
      parts.forEach((part,index)=>{
        p.ink(...(index===parts.length-1 ? color : index ? [255,255,255] : [103,241,205]));
        for (const ch of part) {
          const [w,h,dx,dy,step,bits] = glyphs[ch];
          for (let row=0;row<h;row++) for (let col=0;col<w;col++) {
            if (bits[row] & (128>>col)) p.box(x+dx+col,y+ascent-h-dy+row,1,1,"fill");
          }
          x+=step;
        }
        x+=4;
      });
    });
  });
  if (bitmap?.pixels) strips.set(board,{max,count,bitmap});
  return bitmap;
}

export function paintWork($,board,pack) {
  if (!board?.asks?.length) return;
  const {screen} = $, input = $.system.prompt.input;
  const last = input.prompt?.textToCursorMap?.at(-1);
  const end = last && input.prompt.pos(last,true);
  const top = Math.ceil(Math.max(($.display?.safeTop || 0)+(pack?6:input.text?.length>=32?40:20),
    !pack && end ? end.y+end.h+3 : 0));
  const max = Math.min(screen.width-12,146);
  if (max<64 || top+13>screen.height) return;
  const count = Math.min(board.asks.length,max<116 ? 2 : 3,Math.floor((screen.height-top-1)/12));
  const bitmap = strip($,board,max,count);
  if (!bitmap?.pixels) return;
  const {width:w,height:h} = bitmap;
  const rect = pack ? pack.reserve("aesel-work","tr",w,h,top) : {x:screen.width-w-5,y:top,w,h};
  if (!rect) return;
  $.layer(3);
  $.paste(bitmap,rect.x,rect.y);
  drawAgentMark($,rect.x+3,rect.y+3);
  $.layer(1);
  return rect;
}
