// Server-side paths and wave clock. The co-op rooms borrow the courts,
// never the park horde, other players' weapons or the PvP score limit.
import { CFG, HZ, bodyBox, surfaceHit } from './world.mjs';
import { FOUNDRY } from './partitions.mjs';
import { BLACKOUT, battlefield, ZOMBIE_WAVES } from './battlefields.mjs';

// Once somebody is through a door the rest have this long. Then they are
// brought in and it shuts. The winners may stay a while in the yard.
const FOLLOW = 20, LINGER = 60;
const CELL = .5, RADIUS = .34;
const routes = new WeakMap();
const floors = new Set(['floor','step','deck','bridge','bank']);
const square = n => n*n;
const distance = (a,b) => square(a.x-b.x)+square(a.z-b.z);

// A column can hold both a passage and the walk above it. Keep a node on
// each supported surface with standing room, allowing one 30 cm riser.
// Bake once per layout. Index the solids along x first so opening a room
// doesn't test every wall against every half-metre of the expanded map.
function paths(field) {
  if (routes.has(field)) return routes.get(field);
  const n = Math.round(2*field.half/CELL), nodes = [];
  const grid = Array.from({length:n*n},()=>[]);
  const column = (i,j) => i>=0 && j>=0 && i<n && j<n ? grid[i+j*n] : [];
  const centres = Array.from({length:n},(_,i)=>(i+.5)*CELL-field.half);
  const strips = centres.map(x=>field.boxes.filter(b=>x>b.xMin-RADIUS && x<b.xMax+RADIUS));
  for (let i=0;i<n;i++) for (let j=0;j<n;j++) {
    const x = centres[i], z = centres[j];
    const near = strips[i].filter(b=>z>b.zMin-RADIUS && z<b.zMax+RADIUS);
    for (const b of near) {
      if (!floors.has(b.field) || x<b.xMin || x>b.xMax || z<b.zMin || z>b.zMax) continue;
      const floor = b.yMax;
      // Where two treads share an edge, keep the high tread only. A point
      // under the first riser isn't a second entrance into the stair.
      if (near.some(c=>c.yMin < floor+CFG.eyeHeight+.2 &&
          (c.yMax > floor+.31 || (c.yMax>floor && x>=c.xMin && x<=c.xMax && z>=c.zMin && z<=c.zMax)))) continue;
      const p = {i,j,x,y:floor+CFG.eyeHeight,z,id:nodes.length,edges:[]};
      nodes.push(p);
      column(i,j).push(p);
    }
  }
  for (const a of nodes) {
    const near = (dx,dz) => column(a.i+dx,a.j+dz).find(b=>Math.abs(b.y-a.y)<.31);
    for (const dx of [-1,0,1]) for (const dz of [-1,0,1]) {
      if ((!dx && !dz) || (dx && dz && (!near(dx,0) || !near(0,dz)))) continue;
      const b = near(dx,dz);
      if (b) a.edges.push(b.id);
    }
  }
  function closest(x,y,z) {
    const i=Math.floor((x+field.half)/CELL), j=Math.floor((z+field.half)/CELL);
    let best=Infinity, point;
    function check(node) {
      const d = square(x-node.x)+square(z-node.z)+2*square(y-node.y);
      if (d < best) { best=d; point=node; }
    }
    for (let u=i-2;u<=i+2;u++) for (let v=j-2;v<=j+2;v++)
      for (const node of column(u,v)) check(node);
    if (!point || best>1.5) for (const node of nodes) check(node);
    return point;
  }
  // Four clear jumps between the ring and the upper landings. Only these
  // long edges get an arc, so walkers cannot climb through a ceiling.
  if (field.key===FOUNDRY.key && field.yard!==false) for (const x of [-3.25,3.25]) for (const s of [-1,1]) {
    const a=closest(x,3.6+CFG.eyeHeight,s*9.75), b=closest(x,6.7+CFG.eyeHeight,s*12.25);
    a.edges.push(b.id);
    b.edges.push(a.id);
  }
  // Full rooms occupy all the weapon racks. Add a sparse set of clear
  // spawn points between racks, so nobody has to share a spawn with a foe.
  const spacing=field.key===BLACKOUT.key ? 4 : 6;
  const entries = nodes.filter(p=>p.i%spacing===2 && p.j%spacing===2 && p.edges.length>=6);
  for (const p of field.starts) {
    const node=closest(p.x,p.floor+CFG.eyeHeight,p.z);
    if (!entries.includes(node)) entries.push(node);
  }
  // One silhouette in the opening beam. Skip this entrance when a player
  // has already reached the centre of the pump house.
  const aisle=field.key===BLACKOUT.key ? closest(.25,CFG.eyeHeight,1.75) : null;
  if (aisle && !entries.includes(aisle)) entries.push(aisle);
  const map = {nodes,closest,entries,aisle};
  routes.set(field,map);
  return map;
}

// A single breadth-first search from the whole team serves every zombie.
// Parent links point toward a player by walking distance, not through walls.
class Pursuit {
  constructor(field) {
    this.map = paths(field);
    this.parent = new Int32Array(this.map.nodes.length);
    this.queue = new Int32Array(this.parent.length);
    this.steps = new Int32Array(this.parent.length);
  }
  aim(players) {
    const {map,parent,queue} = this;
    parent.fill(-1);
    let end=0;
    for (const p of players) {
      const {id} = map.closest(p.x,p.y,p.z);
      if (parent[id]!==-1) continue;
      parent[id]=id;
      this.steps[id]=0;
      queue[end++]=id;
    }
    for (let i=0;i<end;i++) {
      const id=queue[i];
      for (const other of map.nodes[id].edges) if (parent[other]===-1) {
        parent[other]=id;
        this.steps[other]=this.steps[id]+1;
        queue[end++]=other;
      }
    }
  }
  walk(z,speed,foes) {
    const start=this.map.nodes[z.node];
    let next=this.map.nodes[z.next ?? this.parent[z.node]];
    if (!next || next===start) return;
    // Use another downhill lane when the shortest one is occupied. At a
    // narrow stair, queue behind the leader instead of walking inside it.
    if (z.next==null) {
      const free = node => !foes.some(q=>q!==z && Math.abs(q.y-node.y)<1.6 &&
        (q.next===node.id || distance(q,node)<.54**2));
      if (!free(next)) {
        next=start.edges.map(id=>this.map.nodes[id]).find(n=>this.steps[n.id]<this.steps[start.id] && free(n));
        if (!next) return;
      }
    }
    z.next=next.id;
    const leap = Math.abs(start.y-next.y) > .35;
    const length = leap ? 2.5 : Math.hypot(next.x-start.x,next.z-start.z);
    const progress = Math.min(1,z.progress + (leap ? 4.4 : speed)/(length*HZ));
    z.yaw = Math.atan2(next.x-start.x,next.z-start.z)*180/Math.PI;
    z.x = start.x+(next.x-start.x)*progress;
    z.z = start.z+(next.z-start.z)*progress;
    z.y = start.y+(next.y-start.y)*progress + (leap ? 8.4*progress*(1-progress) : 0);
    z.leaping=leap && progress<1;
    z.progress=progress;
    z.box=bodyBox(z);
    if (progress===1) { z.node=z.next; z.next=null; z.progress=0; }
  }
}

function exposed(m,z,p) {
  const from={x:z.x,y:z.y-.16,z:z.z};
  const dx=p.x-from.x, dy=p.y-.55-from.y, dz=p.z-from.z;
  const d=Math.hypot(dx,dy,dz);
  return d<.01 || !surfaceHit(from,{x:dx/d,y:dy/d,z:dz/d},d,m.objects,m.tick/HZ,m.half,null,m.slab);
}

const types = {
  walker: {hp:2, speed:2.15, damage:14},
  runner: {hp:1, speed:4.45, damage:10},
  brute: {hp:5, speed:1.8, damage:26},
  spitter: {hp:2, speed:2.45, damage:15},
};
const bite = 1.26, spitRange = 11;
const short = value => Math.round(value*100)/100;

export class ZombieWaves {
  constructor(field) {
    this.court=field;
    this.room=field.key===BLACKOUT.key ? field.key : field.name+'-zombies';
    this.serial = 0;
    this.reset();
  }
  open(m,space) {
    const field=battlefield(this.room,space);
    if (field===this.field) return;
    this.field=field;
    // Nothing hunts while a door of the loop stands open.
    if (!field.open && !field.won) this.paths=new Pursuit(field);
    if (m) {
      m.half=field.half;
      m.setWalls(field.boxes);
      if (field.loop) this.rack(m,true);
    }
  }
  get loop() { return !!this.field?.loop; }
  // The guns go round with the team. Any that lie about go to their new
  // places; one in a hand is only told where its place is now.
  rack(m,recall=false) {
    if (!this.loop) return;
    let i=0;
    for (const it of m.items.values()) if (it.house && it.kind==='shoot') {
      const to=this.field.starts[i++];
      if (!to) break;
      const moved=it.home.x!==to.x || it.home.z!==to.z;
      const placed=it.x===to.x && it.z===to.z;
      it.home={x:to.x,z:to.z};
      it.shelf=to.floor;
      if (it.holder<0 && !placed && (recall || moved)) m.returnSurvivalGun(it);
    }
  }
  reset(m) {
    // The last player has left. A spectator can keep the court loaded,
    // so recover loose guns before closing their rooms for the next team.
    if (m && !this.loop && this.field?.space>1) {
      for (const it of m.items.values())
        if (it.house && it.kind==='shoot' && it.holder<0 && Math.max(Math.abs(it.x),Math.abs(it.z))>this.court.half-.5)
          m.returnSurvivalGun(it);
    }
    if (m) m.bullets.length=m.rockets.length=0;
    this.open(m,1);
    this.phase='ready';
    this.wave=0;
    this.until=0;
    this.waiting=0;
    this.kills=0;
    this.foes=[];
  }
  start(m,players) {
    this.wave++;
    this.open(m,this.loop ? 2*this.wave-1 : this.wave);
    this.phase='fight';
    this.until=0;
    this.paths.aim(players);
    const count=Math.min(16,2+this.wave*2+2*(players.length-1));
    const starts=this.paths.map.entries;
    const offset=(this.wave*23)%starts.length;
    const gate=this.field.gates?.find(g=>g.wave===this.wave);
    const candidates=starts.map((_,i)=>{
      const at=starts[(offset+i)%starts.length];
      const d=Math.min(...players.map(p=>Math.hypot(at.x-p.x,at.y-p.y,at.z-p.z)));
      const first=this.wave===1 && at===this.paths.map.aisle && d>6;
      const room=this.paths.map.aisle && d<3 ? -8 : 0;
      // Prefer one attacker from the newly opened room if nobody is close.
      const fresh=gate && d>5 && at.x*gate.dx+at.z*gate.dz>this.court.half;
      return {at,fresh,priority:first ? 30 : Math.min(10,d)+(d>5 ? 8 : room)-i*.005};
    });
    for (let i=0;i<count;i++) {
      // Spread entries round the map, with a preference for open ground
      // away from every player. A full room still has a warning before a hit.
      let best=-Infinity, entry;
      for (const {at,priority,fresh} of candidates) {
        if (this.paths.parent[at.id]<0) continue;
        const toOther = Math.min(6,...this.foes.map(z=>Math.sqrt(distance(at,z))));
        if (toOther<1.5) continue;
        const score = priority + toOther + (i===0 && fresh ? 6 : 0);
        if (score>best) { best=score; entry=at; }
      }
      if (!entry) break;
      const kind = this.wave>=3 && i%6===0 ? 'brute' : this.wave>=2 && i%5===1 ? 'spitter'
        : this.wave>=2 && i%3===2 ? 'runner' : 'walker';
      const {x,y,z}=entry, max=types[kind].hp;
      const walker = {id:'w'+(++this.serial),infected:true,kind,x,y,z,yaw:0,
        node:entry.id,progress:0,ready:m.tick+HZ,max,shots:max};
      walker.box=bodyBox(walker);
      this.foes.push(walker);
    }
  }
  // Each pull resolves once per creature. A clean head shot is worth two
  // hits. Direct rockets kill even a brute; splash is checked against cover.
  hit(z,shot,head) {
    if (z.shot || !this.foes.includes(z)) return false;
    z.shots -= shot.power ?? (head ? 2 : 1);
    if (z.shots>0) return false;
    this.kills++;
    this.foes.splice(this.foes.indexOf(z),1);
    return true;
  }
  pursue(m,z,players) {
    const tick=m.tick, type=types[z.kind];
    if (z.wind) {
      if (tick < z.wind.end) return;
      const {seat,life,spit,x,y,z:at}=z.wind;
      const p = players.find(p=>p.seat===seat && p.life===life);
      z.wind=null;
      z.ready=tick+Math.round((spit ? 2.2 : .72)*HZ);
      if (!p?.alive || !exposed(m,z,p)) return;
      // Stepping out of the marked area during the wind-up dodges the shot.
      if (spit ? Math.hypot(p.x-x,p.y-y,p.z-at)>1.45 :
          Math.sqrt(distance(p,z))>bite+.25 || Math.abs(p.y-z.y)>1.6) return;
      const d=Math.sqrt(distance(z,p)) || 1;
      const dir={x:(p.x-z.x)/d,y:0,z:(p.z-z.z)/d};
      m.hit(p,-1,type.damage,dir,spit ? 1.1 : 2.2,'zombie');
      return;
    }
    if (!z.leaping) {
      let target, range=Infinity, spit=false;
      for (const p of players) {
        if (!p.alive) continue;
        const d=distance(p,z);
        const far=d>bite*bite || Math.abs(p.y-z.y)>1.6;
        if (far && (z.kind!=='spitter' || tick<z.ready || d>spitRange*spitRange)) continue;
        if (d>=range || !exposed(m,z,p)) continue;
        target=p; range=d; spit=far;
      }
      if (target) {
        const {seat,life,x,y,z:at}=target;
        z.yaw=Math.atan2(x-z.x,at-z.z)*180/Math.PI;
        if (tick>=z.ready && tick-(target.respawnTick ?? -Infinity)>=HZ*2)
          z.wind={seat,life,x,y,z:at,spit,start:tick,end:tick+Math.round(HZ*(spit ? 1 : .38))};
        return;
      }
    }
    this.paths.walk(z,type.speed+.1*(this.wave-1),this.foes);
  }
  // The loop ends back in the yard with the way out open, so its winners
  // leave when they like. Anyone still there after a minute is sent along.
  get ended() { return this.phase==='lost' || (this.phase==='won' && !this.loop); }
  returnAt(tick) {
    return this.ended || (this.phase==='won' && tick>=this.until) ? this.until : 0;
  }
  // Between two rooms of the loop: wait for the team, then shut the door.
  follow(m,players) {
    if (!players.length) return;
    if (this.field.open) {
      const late=players.filter(p=>!this.field.through(p));
      this.waiting=late.length;
      if (late.length===players.length) { this.until=0; return; }
      if (!this.until) this.until=m.tick+FOLLOW*HZ;
      if (late.length && m.tick<this.until) return;
      for (const p of late) Object.assign(p,m.spawnAt(p.seat),{vx:0,vy:0,vz:0,onGround:true});
      this.waiting=0;
      this.open(m,this.field.space+1);
      if (this.field.won) this.phase='won';
      this.until=m.tick+(this.field.won ? LINGER : 3)*HZ;
    } else if (m.tick>=this.until) this.start(m,players);
  }
  step(m) {
    if (!m.count) { if (this.until || this.wave) this.reset(m); return; }
    if (this.ended || this.phase==='won') return;
    const players=m.seats.filter(s=>s?.player.alive).map(s=>s.player);
    if (this.phase==='fight') {
      if (m.tick%12===0) this.paths.aim(players);
      for (const z of this.foes) this.pursue(m,z,players);
      const wiped=!players.some(p=>p.alive);
      if (!wiped && this.foes.length) return;
      this.foes=[];
      this.phase=wiped ? 'lost' : this.wave===ZOMBIE_WAVES && !this.loop ? 'won' : 'break';
      if (this.phase==='break') this.open(m,this.loop ? 2*this.wave : this.wave+1);
      this.until=this.loop && !wiped ? 0 : m.tick+(this.phase==='break' ? 4 : 5)*HZ;
      m.bullets.length=m.rockets.length=0;
      for (const p of players) if (p.alive) p.health=Math.min(100,p.health+30);
      return;
    }
    if (this.loop && this.phase==='break') { this.follow(m,players); return; }
    if (!this.until) this.until=m.tick+4*HZ;
    if (m.tick<this.until || !players.length) return;
    this.start(m,players);
  }
  snapshot() {
    const {phase,wave,until,kills}=this;
    return {phase,wave,total:ZOMBIE_WAVES,space:this.field.space,until,kills,...(this.waiting && {waiting:this.waiting}),foes:this.foes.map(({id,x,y,z,yaw,kind,shots,max,wind})=>({
      id,x:short(x),y:short(y),z:short(z),yaw:Math.round(yaw),kind,hp:shots,max,
      ...(wind && {wind:{seat:wind.seat,start:wind.start,end:wind.end,...(wind.spit && {
        aim:[short(wind.x),short(wind.y-CFG.eyeHeight),short(wind.z)]})}}),
    }))};
  }
}
