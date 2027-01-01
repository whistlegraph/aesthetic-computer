import { LensWater } from '../lens-water.mjs';
import { model } from '../paint.mjs';
import { keyOf } from '../textures.mjs';
import { W, H, D } from './space.mjs';
import { WALK } from '../bowl-walk.mjs';
import { bowlHeight, bowlRings } from '../skate-bowl.mjs';
import { DYE_LAYER, bowlSurface, FULL_AT, DRAIN_AT, WASH_END, voyage, drainStrength } from '../bowl-ship.mjs';
import { poolCover, paintDyePipe, paintWash, poolInk, BowlDye } from '../bowl-wash.mjs';
import { paintJet } from '../bowl-jet.mjs';
import { bowlTrampolineMat } from '../trampoline-props.mjs';
import { WaterSynth, ringDrain } from '../water-sfx.mjs';

const side = 256;
function surface() {
  const canvas = document.createElement('canvas');
  canvas.width = canvas.height = side;
  return canvas.getContext('2d');
}

// Diffuse test room. Light maps approximate falloff from the ceiling panel,
// occlusion at seams, and a coloured bounce from each wall.
function lightMap(index, lamp, neutral, grid) {
  const ctx = surface(), image = ctx.createImageData(side,side);
  const albedo = neutral ? null : index === 2 ? [1,.205,.16] : index === 3 ? [.12,.76,.45] : null;
  for (let j=0;j<side;j++) for (let i=0;i<side;i++) {
    const u=(i+.5)/side, v=(j+.5)/side;
    const x=index===2?W:index===3?-W:(1-2*u)*W;
    const z=index===1?D:index===4?-D:(1-2*(index===2||index===3?u:v))*D;
    const y=index===0?0:index===5?H:(1-v)*H;
    const range=(x-lamp)**2+(z+.35)**2;
    const bounce = neutral || albedo ? 0 : .28*Math.pow(Math.abs(x/W),2.8);
    const edge=Math.min(u,1-u,v,1-v);
    const occlusion=1-.27*Math.exp(-22*edge)-.095*Math.exp(-156*edge);
    const glow=index===5 ? .42+.42*Math.exp(-range/2) :
      index===0 ? .66+.36*Math.exp(-range/10) : .49+(.53+.16*y/H)*Math.exp(-range/23-((H-y-1)**2)/28);
    let ink=albedo || [1,.989,.947];
    if (index===5 && Math.abs(x-lamp)<1.08 && Math.abs(z+.35)<.81) ink=[2,2,2];
    const line=grid && index===0 && (Math.abs(x-Math.round(x))<.013 || Math.abs(z-Math.round(z))<.014);
    const k=(j*side+i)*4, lum=255*glow*occlusion*(line?.74:1);
    image.data[k]=lum*ink[0]*(1-(x<0?.68:0)*bounce);
    image.data[k+1]=lum*ink[1]*(1-(x>0?.94:0)*bounce);
    image.data[k+2]=lum*ink[2]*(1-(x>0?.98:.68)*bounce);
    image.data[k+3]=255;
  }
  ctx.putImageData(image,0,0);
  return ctx.canvas;
}

function walls(layers) {
  const face = (i,a,b,c,d) => model(({quad}) => {
    const texture = keyOf('raxbox-wall-'+i);
    layers.set(texture,i);
    quad(a,b,c,d,0xffffff,{texture});
  });
  return [
    face(0,[W,0,D],[-W,0,D],[-W,0,-D],[W,0,-D]),
    face(1,[W,H,D],[-W,H,D],[-W,0,D],[W,0,D]),
    ...[W,-W].map((x,i)=>face(i+2,[x,H,D],[x,H,-D],[x,0,-D],[x,0,D])),
    face(4,[W,H,-D],[-W,H,-D],[-W,0,-D],[W,0,-D]),
    face(5,[W,H,D],[-W,H,D],[-W,H,-D],[W,H,-D]),
  ];
}

export class Cornell {
  layers = new Map([[keyOf('fn:metal:64'),6]]);
  faces = walls(this.layers);
  shadow = surface();
  floor = surface();
  constructor(host) {
    this.host = host;
    const steel = surface();
    for (let j=0;j<side;j++) {
      steel.fillStyle='hsl(215 8% '+(68+9*Math.sin(j*41.3))+'%)';
      steel.fillRect(0,j,side,1);
    }
    host.texture(6,steel.canvas);
  }
  draw(p, boxes, {lamp,neutral,grid}, walk) {
    const x=Math.round(lamp*10)/10, key=[x,neutral,grid].join();
    if (key!==this.key) {
      this.key=key;
      this.base=lightMap(0,x,neutral,grid);
      for (let i=1;i<this.faces.length;i++) this.host.texture(i,lightMap(i,x,neutral,grid));
    }
    // Project the bounds toward the floor and soften the shadow mask.
    const ctx=this.shadow;
    ctx.clearRect(0,0,side,side);
    ctx.fillStyle='#20172b';
    for (const b of boxes) {
      const stretch=H/Math.max(H*.52,H-b.y*.64);
      const u=(1-((b.x-lamp)*stretch+lamp)/W)*side/2;
      const v=(1-((b.z+.35)*stretch-.35)/D)*side/2;
      ctx.globalAlpha=.47*Math.exp(-Math.max(0,b.y-b.h/2)*.78);
      ctx.beginPath();
      ctx.ellipse(u,v,b.w*side*.29*stretch/W,b.d*side*.29*stretch/D,0,0,2*Math.PI);
      ctx.fill();
    }
    this.floor.drawImage(this.base,0,0);
    this.floor.filter='blur(6px)';
    this.floor.drawImage(ctx.canvas,0,0);
    this.floor.filter='none';
    this.host.texture(0,this.floor.canvas);
    for (let i=0;i<this.faces.length;i++) if (i!==4 || walk) p.draw(this.faces[i]);
  }
}

// Use the same wash mesh, clock, pipe and shader as the live bowl.
export class Pool {
  dye = new BowlDye();
  glass = new LensWater();
  wet(lens,p,age,cycle,eye) {
    const level=bowlSurface(age,eye.x,eye.z);
    this.glass.dye=this.dye;
    lens.spray=this.glass.frame('pool',age,eye,p,level,{wash:{age,cycle}},null,[]);
    lens.water=Math.max(0,Math.min(1,4*(level-eye.y)));
  }
  basin = model(mesh => {
    const rings=[...bowlRings(WALK.inner),WALK.outer];
    for (let i=0;i<96;i++) {
      const vertex=(r,j)=>[Math.sin(j*Math.PI/48)*r,r>WALK.inner?WALK.y:bowlHeight(r,0,WALK.inner),Math.cos(j*Math.PI/48)*r];
      for (let j=1;j<rings.length;j++) {
        const a=rings[j-1], b=rings[j];
        mesh.quad(vertex(a,i),vertex(a,i+1),vertex(b,i+1),vertex(b,i),
          j===rings.length-1?0xb0a896:j===1?0xe0e2db:(i%2?0xbcc2c6:0xc7cdcd));
      }
    }
  });
  draw(host,p,age,cycle) {
    const course=voyage(Date.UTC(2026,11,13)/1000+age);
    course.wash.cycle=cycle;
    // The box stands on a table, not at sea: its pool lies level.
    delete course.wash.slope;
    const ink=poolInk(cycle)[1];
    p.draw(this.basin);
    p.draw(bowlTrampolineMat(),0,.002,0);
    const cover = poolCover(age,ink);
    if (cover) p.draw(cover);
    p.draw(model(mesh=>{
      paintDyePipe(mesh,ink);
      paintJet(mesh,age,ink);
    }));
    host.texture(DYE_LAYER,this.dye.picture(course.wash));
    const water = model(mesh=>paintWash(mesh,course,p.card));
    if (!p.card && age>=8) for(let i=3;i<water.length;i+=6) water[i]+=6;
    p.draw(water);
  }
  async enable() {
    this.audio ??= new AudioContext();
    await this.audio.resume();
    if (this.gain) return;
    const synth=new WaterSynth(), a=this.audio, bed=a.createBufferSource(), gain=a.createGain();
    synth.bed('drain',size=>{
      bed.buffer=a.createBuffer(1,size,synth.rate);
      return bed.buffer.getChannelData(0);
    });
    this.gain=gain.gain;
    this.gain.value=0;
    bed.loop=true;
    bed.connect(gain).connect(a.destination);
    bed.start();
  }
  sound(age,active) {
    if (!this.gain) return;
    const a=this.audio;
    if (active && this.last<DRAIN_AT && age>=DRAIN_AT && age-this.last<.35) ringDrain(a,a.destination,.14);
    this.last=active?age:null;
    this.gain.setTargetAtTime(active && age>=FULL_AT && age<WASH_END ? .16*drainStrength(age) : 0,a.currentTime,.06);
  }
}
