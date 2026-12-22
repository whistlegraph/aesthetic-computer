// One shared game in Origin. The server accepts only No or Paint on a
// particular turn, never a file, a frame number, a bitmap, or a score.
// A late arrival needs at most 37 pairs of integers to rebuild the picture.
// Every finished picture is kept the same way, as a Raxbowl painting.
import { readFile, writeFile, mkdir, rename } from 'node:fs/promises';
import { resolve } from 'node:path';
import { CFG, eyeHeightOf } from './world.mjs';
import { paintPads, onPaintPad, canReachPad, paintLimit, paintFrame, nextPaintTurn, between, exhibition } from './no-paint.mjs';

const valid=n=>Number.isSafeInteger(n) && n>=0 && n<Number.MAX_SAFE_INTEGER;
function validPaper(p) {
  return valid(p?.round) && valid(p.turn) && Array.isArray(p.marks) && p.marks.length<=paintLimit &&
    (p.base===undefined || p.base==='blank' || p.base==='garden') &&
    p.marks.every((a,i)=>Array.isArray(a) && a.length===2 && valid(a[0]) && a[0]<p.turn &&
      (i===0 || a[0]>p.marks[i-1][0]) && valid(a[1]) && a[1]===paintFrame(a[1]+between-1,a[0]));
}
const fresh = round=>({round,turn:0,marks:[],base:'blank'});
// Earlier scores started on illustrated paper. Preserve it once a mark was kept.
const restore = p=>({...p,base:p.base ?? (p.marks.length ? 'garden':'blank')});
const whole = p=>validPaper(p) && p.marks.length===paintLimit;
// The newest paintings a single request may list.
export const galleryPage=100;
export function noPaintRoom(directory,sendText) {
  const file=directory && resolve(directory,'no-paint.json');
  const shelf=directory && resolve(directory,'raxbowl-paintings.json');
  let gallery=[], kept=Promise.resolve();
  let paper=fresh(0), previous=null, last, action, player, origin;
  const contacts=new WeakMap(), sent=new WeakMap();
  let saving=Promise.resolve(), loaded=!file;
  async function load() {
    if (!file) return;
    try {
      const state=JSON.parse(await readFile(file,'utf8'));
      if (state.version!==1 || !validPaper(state.paper)) throw Error('Bad saved score');
      paper=restore(state.paper);
      if (validPaper(state.previous)) previous=restore(state.previous);
    } catch (error) {
      if (error.code!=='ENOENT') {
        console.warn('No Paint wall unavailable:',error.message);
        return;
      }
    }
    // An unreadable shelf never overwrites what is on disk. The wall still plays.
    try {
      const state=JSON.parse(await readFile(shelf,'utf8'));
      if (state.version!==1 || !Array.isArray(state.paintings)) throw Error('Bad shelf');
      gallery=state.paintings.filter(p=>whole(p) && valid(p.finishedAt)).map(restore);
    } catch (error) {
      if (error.code!=='ENOENT') {
        console.warn('Raxbowl paintings unavailable:',error.message);
        gallery=null;
      }
    }
    loaded=true;
    // Pictures finished before the shelf existed join it once, undated.
    for (const p of [previous,paper]) if (whole(p)) keep(p,0);
  }
  function keep(p,finishedAt=Date.now()) {
    if (!gallery || gallery.some(g=>g.round===p.round)) return;
    gallery.push({round:p.round,turn:p.turn,marks:p.marks.map(m=>[...m]),base:p.base,finishedAt});
    gallery.sort((a,b)=>a.round-b.round);
    if (!shelf) return;
    const bytes=JSON.stringify({version:1,paintings:gallery});
    kept=kept.then(async()=>{
      await mkdir(directory,{recursive:true});
      await writeFile(shelf+'.pending',bytes);
      await rename(shelf+'.pending',shelf);
    }).catch(e=>console.warn('Raxbowl painting save:',e.message));
  }
  function save() {
    if (!file) return;
    const bytes=JSON.stringify({version:1,paper,previous});
    saving=saving.then(async()=>{
      await mkdir(directory,{recursive:true});
      await writeFile(file+'.pending',bytes);
      await rename(file+'.pending',file);
    }).catch(e=>console.warn('No Paint wall save:',e.message));
  }
  const available=match=>loaded && !match.focusedBowl && match.stageScheme==='practice' && match.slab?.ship && !match.bowlScheme;
  function choose(match,seat,pad,round,turn) {
    if (!available(match) || paper.round!==round || paper.turn!==turn || !pad) return false;
    const body=match.seats[seat]?.player, age=match.tick-last;
    if (match!==origin || age<between+5 || !canReachPad(body,pad)) return false;
    if (paper.marks.length===paintLimit) {
      // Leave the final picture on view until someone starts another round.
      if (age<exhibition) return false;
      previous=paper;
      paper=fresh(paper.round+1);
    } else {
      if (pad.action==='paint') paper.marks.push([turn,paintFrame(age,turn)]);
      paper.turn=nextPaintTurn(turn,paper.marks.length);
      if (paper.marks.length===paintLimit) keep(paper);
    }
    action=pad.action;
    player=seat;
    last=match.tick;
    save();
    return true;
  }
  function seated(room,ws,seat,guests) {
    const member=room.sessions.get(ws);
    return Number.isInteger(seat) && seat>=0 && member?.ready && member.seat===seat && (member.signedIn || guests);
  }
  function press(room, ws, request, guests=false) {
    const seat=room.clients.get(ws);
    if (!seated(room,ws,seat,guests) || room.handoff || sent.get(ws)!==last) return false;
    return choose(room.match,seat,paintPads.find(pad=>pad.action===request.action),request.round,request.turn);
  }
  function step(room,guests) {
    const match=room.match;
    if (!loaded || room.handoff || match.focusedBowl || !match.slab?.ship) return;
    if (origin!==match || match.tick<last) {
      origin=match;
      last=match.tick-exhibition;
      action=player=undefined;
      for (const ws of room.clients.keys()) { sent.delete(ws); contacts.delete(ws); }
    }
    // A jump can strike the tilted face on the way up or land at its lip.
    // Track the original turn through the entire jump, including high arcs.
    for (const [ws,seat] of room.clients) {
      if (seat<0) continue;
      const p=match.seats[seat]?.player;
      // Buoyancy can lift a swimmer through a pad without a jump.
      if (!p?.alive || p.skyEntry || p.swimming || !seated(room,ws,seat,guests) || !available(match)) {
        contacts.delete(ws);
        continue;
      }
      const before=contacts.get(ws);
      if (!before && p.onGround) continue;
      const feet=p.y-eyeHeightOf(p);
      const jump=before?.life===p.life && before.tick===match.tick-1 ? before : null;
      const strike=jump && !jump.hit && (p.onGround ?
        jump.descending && jump.peak-feet>.2 : p.vy>0 && feet-jump.start>.2);
      if (strike && sent.get(ws)===last) {
        const pad=paintPads.find(pad=>onPaintPad(pad,p.x,p.z,feet,CFG.playerRadius));
        if (pad) {
          jump.hit=true;
          choose(match,seat,pad,jump.round,jump.turn);
        }
      }
      if (p.onGround) contacts.delete(ws);
      else if (jump || paintPads.some(pad=>canReachPad(p,pad))) {
        const c=jump || {life:p.life,start:feet,peak:feet,round:paper.round,turn:paper.turn};
        c.tick=match.tick;
        c.descending=p.vy<0;
        c.peak=Math.max(c.peak,feet);
        if (!jump) contacts.set(ws,c);
      } else if (before) contacts.delete(ws);
    }
    // Only on joining or a decision. Standing at the wall does not add
    // anything to the 60 Hz movement packets.
    let text;
    for (const ws of room.clients.keys()) {
      if (sent.get(ws)===last || ws.bufferedAmount>65536) continue;
      text ??= JSON.stringify({type:'no-paint',...paper,limit:paintLimit,
        age:match.tick-last,action,player});
      sendText(ws,text);
      sent.set(ws,last);
    }
  }
  return {load,step,press,leave:ws=>{sent.delete(ws);contacts.delete(ws);},
    flush:()=>Promise.all([saving,kept]), state:()=>structuredClone(paper),
    // Finished paintings, newest first: {number, round, turn, base, marks, finishedAt}. A painting's number is its round plus one.
    paintings(limit=galleryPage,before=Infinity) {
      const all=gallery || [], list=all.filter(p=>p.round+1<before).slice(-Math.max(1,Math.min(galleryPage,limit))).reverse();
      return {total:all.length,limit:paintLimit,paintings:list.map(p=>({number:p.round+1,...structuredClone(p)}))};
    }};
}
