// The cartridge, the stone's controls and the scorekeeper share this 60 Hz
// clock. A run is completely determined by the game and its timed shots.
export const rides = Object.freeze([
  {slug:'floss-boss', title:'Floss Boss', rule:'Hold on each bug', unit:'bugs', goal:10, waves:15, tint:0x72fff0},
  {slug:'egg-moon', title:'Egg Moon', rule:'Crack eggs twice', unit:'yolks', goal:13, waves:21, tint:0xffcb38},
  {slug:'sock-hop', title:'Sock Hop', rule:'Match the socks', unit:'pairs', goal:6, waves:9, tint:0xfda2ff},
  {slug:'croak', title:'Croak', rule:'Feed open mouths', unit:'frogs', goal:12, waves:20, tint:0xb3ff45},
  {slug:'ghost-post', title:'Ghost Post', rule:'Skip red skulls', unit:'ghosts', goal:11, waves:17, tint:0x8ae2ff},
  {slug:'cow-tow', title:'Cow Tow', rule:'Cut tractor beams', unit:'cows', goal:10, waves:16, tint:0xff8850},
].map(Object.freeze));
export const rideFor = slug => rides.find(r => r.slug === slug);
export const duration = 30 * 60, cooldown = 9, resultTicks = 90;
const { sin, cos, abs, round, min, max, hypot } = Math;
const clamp = (x, a, b) => max(a, min(x, b));
const tracks = new Map();
for (const ride of rides) {
  const {slug, waves} = ride;
  const socks = slug === 'sock-hop', ghosts = slug === 'ghost-post', frogs = slug === 'croak';
  const life = socks ? 177 : frogs ? 139 : ghosts ? 126 : 144;
  const last = duration - life - 24;
  const turns = [];
  for (let i=0; i<waves; i++) {
    const u = i/(waves-1);
    // Shorter gaps on the home stretch. The frogs keep straight time.
    const enter = frogs ? 10+84*i : 15+round((last-15)*u*(1.18-.18*u));
    turns.push({i, enter, life, count:socks ? 3 : ghosts ? 2 : 1});
  }
  tracks.set(slug, turns);
}

// A curved rail, viewed from the moving carriage. Sights and scenery use
// the same perspective. Positive Y points up in the world.
export const railX = z => 3.7*sin(z*.052) + 1.35*sin(z*.093);
export function eyeAt(t) {
  const z = t*.15, x = railX(z);
  const angle = Math.atan2(railX(z+16)-x,16);
  return {z,x,y:3.8+.5*cos(.077*z), c:cos(angle), s:sin(angle)};
}
export function project(eye,x,y,z) {
  const dx=x-eye.x, dz=z-eye.z;
  const k=137/max(1,dz*eye.c+dx*eye.s);
  return {x:128+k*(dx*eye.c-dz*eye.s), y:118+k*(eye.y-y), k};
}
const lanes = [-1,1,0,-1,1,-1,0,1,0,-1,1];
function target(slug, eye, wave, j, age, g) {
  const {i,life} = wave, u=age/life, phase=i*2.4+age*.043;
  const z = (wave.enter+life)*.15+13;
  const lane=lanes[i%lanes.length];
  const p=project(eye,railX(z),4,z);
  const size=9+u*9, v=sin(phase), w=cos(phase*.7);
  const d={i,j,age,phase,u,x:p.x,y:p.y,r:size};
  switch (slug) {
    case 'floss-boss':
      d.x+=lane*(29+27*u)+23*v;
      d.y+=33*w;
      d.drill=g.mark===i ? g.charge : 0;
      break;
    case 'egg-moon':
      d.yolk=!!(g.cracked & (1<<i));
      d.x+=lane*(24+28*u)+26*cos(phase);
      d.y+=28*v-(d.yolk ? 18 : -10);
      if (d.yolk) { d.r*=.84; d.x+=lane===1 ? -14 : 14; }
      break;
    case 'sock-hop': {
      const odd=[2,0,1,0,2,1,2,1,0][i];
      d.pattern=(i+(j===odd ? 1 : 0))%3;
      d.x=128+(j-1)*(46+25*u)+9*sin(phase+j);
      d.y+=35*cos(phase+j*2.1);
      d.r=size*1.06;
      d.selected=g.mark===i && g.pick===j;
      break;
    }
    case 'croak':
      d.x+=lane*(32+31*u)+11*v;
      d.y+=15+19*w;
      d.beat=(age+3)%60-30;
      d.open=abs(d.beat)<=16;
      d.r=size*1.12;
      break;
    case 'ghost-post':
      d.skull=j===1;
      d.x=128+(j ? -1 : 1)*(i%3===1 ? -1 : 1)*(43+23*v)+p.k*w;
      d.y+=(j ? -1 : 1)*28*w;
      break;
    case 'cow-tow':
      d.x+=lane*(36+25*u)+22*v;
      d.y+=19*w;
      d.r=8+4*u;
      d.beam=36-18*u;
      break;
  }
  d.x=clamp(d.x,32,224);
  d.y=clamp(d.y,62,183);
  return d;
}

// Front to back. Bit i stands for one encounter, including an entire pair.
export function targets(g, t=g.frame) {
  const list=[], eye=eyeAt(t);
  for (const wave of tracks.get(g.slug)) {
    const age=t-wave.enter;
    if (age<0) break;
    if (age>=wave.life || (g.done & (1<<wave.i))) continue;
    for (let j=0;j<wave.count;j++) list.push(target(g.slug,eye,wave,j,age,g));
  }
  return list;
}
export function fresh(slug) {
  return {slug, mode:'ready', frame:0, x:128, y:124, down:false, hits:0, score:0, best:0,
    done:0, traps:0, cracked:0, mark:-1, pick:-1, charge:0, combo:0, fired:-cooldown, contact:-30,
    flash:null, misses:0, result:0};
}
export function start(g) {
  const {slug,best,x,y,down,px,py}=g;
  Object.assign(g,fresh(slug),{mode:'ride',best,x,y,down,px,py});
}
function fault(g,x,y,word,tone) {
  g.combo=0;
  g.flash={frame:g.frame, x,y, word, bad:true};
  tone?.(98,.09);
}
function fire(g,tone) {
  g.fired=g.frame;
  const {x,y,slug}=g;
  const d=targets(g).find(d=>!(d.skull && (g.traps & (1<<d.i))) && (slug==='cow-tow'
    ? abs(x-d.x)<=d.r+4 && abs(y-d.y)<=d.beam
    : hypot(x-d.x,y-d.y)<=d.r+5));
  if (!d) { tone?.(145,.027); return; }
  const {i,j}=d;
  if (d.skull) {
    g.traps|=1<<i;
    g.score=max(0,g.score-150);
    fault(g,x,y,'SKULL',tone);
    return;
  }
  if (slug==='croak' && !d.open) {
    fault(g,x,y,'WAIT',tone);
    return;
  }
  if (slug==='sock-hop') {
    if (g.mark!==i) {
      g.mark=i; g.pick=j; g.charge=d.pattern;
      tone?.(520,.07);
      return;
    }
    if (j===g.pick) return;
    if (d.pattern!==g.charge) {
      g.mark=-1;
      fault(g,x,y,'ODD',tone);
      return;
    }
  }
  if (slug==='floss-boss') {
    g.charge=g.mark===i ? g.charge+1 : 1;
    g.mark=i; g.contact=g.frame;
    if (g.charge<3) { tone?.(260*g.charge,.06); return; }
  }
  if (slug==='egg-moon' && !d.yolk) {
    g.cracked|=1<<i;
    tone?.(760,.04);
    tone?.(210,.09);
    return;
  }
  if (g.mark===i) g.mark=-1;
  g.done|=1<<i;
  g.hits++;
  g.combo=min(5,g.combo+1);
  const precise=hypot(x-d.x,y-d.y)<d.r*.5;
  const bonus=slug==='croak' ? abs(d.beat)<=5 : d.u<.45;
  const value=100+25*(g.combo-1)+Number(precise)*25+Number(bonus)*50;
  g.score+=value;
  g.flash={frame:g.frame,x:d.x,y:d.y,word:'+'+value};
  const note=[330,494,294,392,440,247][rides.indexOf(rideFor(slug))];
  tone?.(note*2**(g.combo/5),.11);
  tone?.(note/2,.07);
}

// Score only shots that could have been fired by the cartridge. The server
// advances through the quiet ticks too, so misses break the same streak.
export function tick(g, shot, tone) {
  g.frame++;
  if (g.slug==='floss-boss' && g.frame-g.contact>13) g.mark=-1;
  for (const wave of tracks.get(g.slug)) {
    if (wave.enter+wave.life>g.frame) break;
    if (wave.enter+wave.life!==g.frame || (g.done & (1<<wave.i))) continue;
    if (g.mark===wave.i) g.mark=-1;
    g.misses++;
    fault(g,128,182,'MISSED',tone);
  }
  if (shot && g.frame-g.fired>=cooldown) fire(g,tone);
  if (g.frame===duration) {
    const won=g.hits>=rideFor(g.slug).goal;
    g.mode=won ? 'win' : 'lose';
    if (won) g.score+=5000;
    g.best=max(g.best,g.score);
    for (const hz of won ? [392,494,587,784] : [146,174]) tone?.(hz,.48);
  }
}

export function controls(g, {keys, pad, pointer:p, width=1080, height=1080}, tone) {
  const has=key=>keys.includes(key) || !!pad?.down.includes(key);
  const axis=(a,b)=>abs(b)>.17 ? b : abs(a)>.17 ? a : 0;
  const dx=axis(pad?.leftX,pad?.rightX)+Number(has('ArrowRight')||has('KeyD'))-Number(has('ArrowLeft')||has('KeyA'));
  const dy=-axis(pad?.leftY,pad?.rightY)+Number(has('ArrowDown')||has('KeyS'))-Number(has('ArrowUp')||has('KeyW'));
  if (dx || dy) {
    g.x+=3.6*clamp(dx,-1,1);
    g.y+=3.6*clamp(dy,-1,1);
  } else if (p.active && (p.down || p.x!==g.px || p.y!==g.py)) {
    const k=256/min(width,height);
    g.x=128+(p.x-width/2)*k;
    g.y=128+(p.y-height/2)*k;
  }
  g.px=p.x; g.py=p.y;
  g.x=clamp(g.x,14,242); g.y=clamp(g.y,34,218);
  const down=!!(p.down || has('Space') || has('Enter') || has('KeyK') || has('KeyF') || has('A') || has('RightTrigger'));
  const press=down && !g.down;
  g.down=down;
  if (g.mode!=='ride') {
    if (g.mode==='win' || g.mode==='lose') {
      if (++g.result>=resultTicks) g.mode='board';
    } else if (press) {
      start(g);
      tone?.(392,.1); tone?.(587,.16);
    }
    return;
  }
  // Integer aim samples travel on the wire. Keep the fractional stick
  // position between shots so a slight deflection can still move the sight.
  if (down && g.frame+1-g.fired>=cooldown) {
    g.x=round(g.x); g.y=round(g.y);
  }
  tick(g,down,tone);
}
