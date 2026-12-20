// A small server-side replay for manual review. No HTTP reader, public
// tape, account identifiers, text, audio, device data or input packets.
import { randomUUID } from 'node:crypto';
import { existsSync } from 'node:fs';
import { lstat, mkdir, readdir, unlink, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { HZ } from './world.mjs';
import { RULES, signedPlayer } from './fair-play.mjs';
import { rejoinKey } from './rejoin.mjs';

const every = 4, seconds = 12, capacity = Math.ceil(seconds*HZ/every);
const lifetime = 24*3600*1000, maximum = 64;
const point = p => [p.x,p.y,p.z].map(n => Math.round(n*100)/100);
const angle = n => Math.round(n*10)/10;
const events = new Set(['launch','blast','saberMove','saberClash','punch','kick','hit','frag','duelWon','shot','bossdown']);
const filename = /^[0-9a-f]{8}-(?:[0-9a-f]{4}-){3}[0-9a-f]{12}\.json$/;

let select;
if (existsSync(new URL('./private/fair-play/select.mjs', import.meta.url))) {
  try { ({select} = await import('./private/fair-play/select.mjs')); }
  catch { console.warn('[rax] Optional court review selector unavailable'); }
}

export async function trimClips(directory, now = Date.now(), limit = maximum) {
  const names = await readdir(directory).catch(e => { if (e.code === 'ENOENT') return []; throw e; });
  const rows = [];
  for (const name of names) if (filename.test(name)) {
    const path = join(directory,name);
    const stat = await lstat(path).catch(e => { if (e.code !== 'ENOENT') throw e; });
    if (stat?.isFile()) rows.push({id:name.slice(0,-5), path, at:stat.mtimeMs});
  }
  rows.sort((a,b)=>b.at-a.at);
  for (const [i,row] of rows.entries()) if (i >= limit || now-row.at >= lifetime)
    await unlink(row.path).catch(e => { if (e.code !== 'ENOENT') throw e; });
  return rows.slice(0,limit).filter(row => now-row.at < lifetime);
}

export class CourtReview {
  constructor(stateDir, selector = select) {
    this.directory = join(stateDir,'court-review');
    this.select = selector;
    this.queue = Promise.resolve();
    this.trim();
    this.timer = setInterval(()=>this.trim(), 15*60000);
    this.timer.unref();
  }
  trim() {
    this.queue = this.queue.then(()=>trimClips(this.directory)).catch(()=>{
      console.warn('[rax] Court review expiry failed');
    });
  }
  start({id, game, start, roster}) {
    clearTimeout(this.expiry);
    this.clip = {id,game,start,frames:[],reported:new Set(),saved:new Map(),
      accounts:new Map(roster.map(({seat,account,handle})=>[seat,rejoinKey({accountId:account,handle})]))};
  }
  sample(r, m, force = false) {
    const clip = this.clip;
    if (clip?.id !== r.id || (!force && (m.tick-r.start)%every)) return;
    const frames = clip.frames;
    const last = frames.at(-1)?.tick ?? r.start-1;
    if (last >= m.tick) return;
    const frame = {
      tick:m.tick,
      players:r.roster.map(({seat,visit:s})=>{
        const p=s.player;
        return {seat, at:point(p), aim:[angle(p.yaw),angle(p.pitch)], hp:p.health,
          step:s.moves||0, rtt:Math.round(s.link?.rtt||0), jitter:Math.round(s.link?.jitter||0)};
      }),
      events:m.events.filter(e=>e.tick>last && events.has(e.type))
        .map(e=>[e.tick,e.type,e.seat ?? -1,e.attacker ?? -1]),
    };
    if (r.game==='soccer') frame.ball = point(m.bowlBall.ball);
    if (m.rockets.length) frame.rockets = m.rockets.map(p=>[p.owner,...point(p)]);
    frames.push(frame);
    if (frames.length>capacity) frames.shift();
  }
  end(r, result) {
    const clip = this.clip;
    if (clip?.id !== r.id) return;
    clip.result = result;
    this.expiry = setTimeout(()=>{ if (this.clip===clip) this.clip = null; },15000);
    this.expiry.unref();
    // A selector can only request a review. It receives no live game
    // objects and has no say in awarding a win or taking any action.
    if (this.select && clip.frames.length && !clip.saved.has(clip.frames.at(-1).tick)) {
      try {
        if (this.select(clip.game,clip.frames) === true) void this.keep(clip);
      } catch { console.warn('[rax] Court review selection failed'); }
    }
  }
  report(member, id) {
    const clip = this.clip;
    const {room,seat} = member;
    if (!clip || clip.id !== id || room.fairPlay?.status.id !== id || clip.reported.has(seat) ||
        signedPlayer(room,seat) !== member || clip.accounts.get(seat)!==rejoinKey(member)) return false;
    // Include the contact that prompted a report, even between sample ticks.
    const live = room.fairPlay.live;
    if (live?.id === id) this.sample(live,room.match,true);
    if (!clip.frames.length) return false;
    clip.reported.add(seat);
    return this.keep(clip).then(ok=>{
      if (!ok) clip.reported.delete(seat);
      return ok;
    });
  }
  keep(clip) {
    // An early report cannot consume the other player's report or
    // suppress review of a later finish. Share identical windows only.
    const {game,start,frames,result} = clip;
    const tick = frames.at(-1).tick;
    if (clip.saved.has(tick)) return clip.saved.get(tick);
    const id = clip.saved.size ? randomUUID() : clip.id;
    const body = JSON.stringify({id,round:clip.id,game,rules:RULES,hz:HZ,start,frames,result});
    this.queue = this.queue.then(async()=>{
      await mkdir(this.directory,{recursive:true,mode:0o700});
      await trimClips(this.directory,Date.now(),maximum-1);
      await writeFile(join(this.directory,id+'.json'),body,{mode:0o600,flag:'wx'});
      return true;
    }).catch(()=>{
      clip.saved.delete(tick);
      console.warn('[rax] Court review clip unavailable');
      return false;
    });
    clip.saved.set(tick,this.queue);
    return this.queue;
  }
  async close() {
    clearInterval(this.timer);
    clearTimeout(this.expiry);
    this.clip = null;
    await this.queue;
  }
}
