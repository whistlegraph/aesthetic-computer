import { blueprintInk, inkIndex, lightInks, darkInks } from './outline.mjs';
import { BANK_LAYER } from './bank-reflection.mjs';
// A depth-buffered triangle sink for browsers that decline both GPU contexts.
// The projector supplies clipped geometry, vertex colours and perspective UVs.
import { DECK_MIRROR_LAYER } from './platform-material.mjs';
import { flagstoneGround } from './flagstones.mjs';
import { stoneGlow, unlit } from './bowl-light.mjs';
import { PAINT_SIZE, PAINT_TILE, PAINT_PAD, keyOf } from './bowl-paint.mjs';
import { washWeight, isSprayInk } from './bowl-texture.mjs';
import { OskiewarScene3D } from './engine/scene3d.mjs';

import { unlens } from './planet.mjs';
import { gradeChannel } from './lens-grade.mjs';
import { radioTravel } from './radio-field.mjs';
import { cloudPixel } from './smoke.mjs';

const smoothstep = (a, b, v) => {
  const t = Math.max(0, Math.min(1, (v - a) / (b - a)));
  return t * t * (3 - 2 * t);
};

// Only one of two adjacent triangles owns pixels exactly on their common edge.
const topLeft = (x, y, winding) => y === 0 ? x * winding > 0 : y * winding < 0;

export class CanvasScene {
  constructor(canvas, options) {
    this.canvas = canvas;
    this.context = canvas.getContext('2d', { alpha: false });
    if (!this.context) throw new Error('2D canvas unavailable');
    this.scene = new OskiewarScene3D(options);
    this.scene.fragmentPortal = true;
    this.scene.uvs = new Float32Array(this.scene.maxTriangles * 12);
    this.pictures = [];
  }

  resize(width, height) {
    const w = Math.max(1, Math.round(width)), h = Math.max(1, Math.round(height));
    if (this.image?.width === w && this.image.height === h) return;
    this.canvas.width = w;
    this.canvas.height = h;
    this.image = this.context.createImageData(w, h);
    this.depth = new Float32Array(w * h);
  }

  setPlatformPaint(source) { this.platformPaint=source; }
  setBowlPaint(source) {
    this.bowlPaint=source;
    this.washMix=washWeight(source);
  }

  beginFrame() { this.scene.beginFrame(); }

  texture(layer, picture) {
    const { width, height } = picture;
    let pixels = picture.pixels;
    if (!pixels) {
      this.scratch ??= this.canvas.ownerDocument.createElement('canvas');
      this.scratch.width = width;
      this.scratch.height = height;
      const ctx = this.scratch.getContext('2d', { willReadFrequently: true });
      ctx.drawImage(picture, 0, 0);
      pixels = ctx.getImageData(0, 0, width, height).data;
    }
    this.pictures[layer] = { width, height, pixels };
    return width * height * 4;
  }

  renderPrint(frame,width,height) {
    const target = Object.create(this);
    target.canvas = this.canvas.ownerDocument.createElement('canvas');
    target.context = target.canvas.getContext('2d',{alpha:false});
    target.image = target.portalNear = target.worldNear = null;
    target.resize(width,height);
    target.present(frame);
    return target.canvas;
  }
  replayTarget() {
    const target = new CanvasScene(this.canvas.ownerDocument.createElement('canvas'), { maxTriangles: 32768 });
    target.pictures = this.pictures;
    target.resize(256, 256);
    return {
      scene: target.scene,
      present: (frame, layer) => {
        target.present(frame);
        const { width, height, data } = target.image;
        const picture = this.pictures[layer] ??= { width, height, pixels: new Uint8ClampedArray(data.length) };
        picture.pixels.set(data);
      },
      destroy() { target.pictures = []; target.destroy(); },
    };
  }

  // One small mask per view, reused by every triangle crossing the player.
  portalMask(p, lens) {
    const {width,height} = this.image;
    const mask = this.portalNear?.length === width*height ? this.portalNear : new Float32Array(width*height);
    this.portalNear = mask;
    mask.fill(0);
    const [hx,hy,hr,hn,fx,fy,fr,fn,rx,ry,ox,oy] = p;
    const dx=fx-hx, dy=fy-hy, length2=Math.max(1e-9,dx*dx+dy*dy);
    const radius=Math.max(hr,fr)*1.5;
    // Lens compression pulls toward the optical axis. Include that axis in
    // the bounds when bent; calculate the exact inverse only inside this box.
    const left=Math.min(hx,fx,lens ? 0 : hx)-radius, right=Math.max(hx,fx,lens ? 0 : hx)+radius;
    const low=Math.min(hy,fy,lens ? 0 : hy)-radius, high=Math.max(hy,fy,lens ? 0 : hy)+radius;
    const x0=Math.max(0,Math.floor(((left-ox)/rx+1)*width/2)), x1=Math.min(width,Math.ceil(((right-ox)/rx+1)*width/2));
    const y0=Math.max(0,Math.floor((1-(high-oy)/ry)*height/2)), y1=Math.min(height,Math.ceil((1-(low-oy)/ry)*height/2));
    for(let y=y0;y<y1;y++) for(let x=x0;x<x1;x++){
      let px=(2*(x+.5)/width-1)*rx+ox, py=(1-2*(y+.5)/height)*ry+oy;
      if(lens){ const r=Math.hypot(px,py), k=r ? unlens(r,lens)/r : 1; px*=k; py*=k; }
      const t=Math.min(1,Math.max(0,((px-hx)*dx+(py-hy)*dy)/length2));
      const ix=Math.floor(px*180)&3, iy=Math.floor(py*180)&3;
      const rank=((ix^iy)&1)*8+(iy&1)*4+(((ix^iy)>>1)&1)*2+(iy>>1);
      const reach=(hr+(fr-hr)*t)*(1+.35*4*t*(1-t))*(.91+.19*(rank+.5)/16);
      if((px-hx-dx*t)**2+(py-hy-dy*t)**2<reach*reach) mask[y*width+x]=hn+(fn-hn)*t;
    }
    return mask;
  }

  present({ lights=unlit, clear, blueprint = false, daylight = false, darkOutline = false, bankReady=false, flagstoneLayer=-1, roofLayer=-1, stoneLayer=-1, deckRows=null, flight = 0, lens, worldWaves, overlay, portal, portalLens = 0, worldOnly=false, hudRuns, stillWater }) {
    const portalNear = portal ? this.portalMask(portal,portalLens) : null;
    const flakeTime = lens?.time ?? performance.now()/1000;
    const { data, width, height } = this.image;
    const [night,game] = lights, glow = [0,0,0];
    const flash = .87*smoothstep(1.48,1.98,lights[6]);
    if (game && this.matchMask?.length!==width*height) this.matchMask = new Uint8Array(width*height);
    const marks = game ? this.matchMask : null;
    marks?.fill(0);
    const red = clear[0] * 255, green = clear[1] * 255, blue = clear[2] * 255;
    const wireR = blueprintInk[0]*255 - red, wireG = blueprintInk[1]*255 - green, wireB = blueprintInk[2]*255 - blue;
    for (let p = 0; p < data.length; p += 4) {
      data[p] = red; data[p + 1] = green; data[p + 2] = blue; data[p + 3] = 255;
    }
    const waves = blueprint ? null : worldWaves || lens;
    if (blueprint) daylight = false;
    const spatial = !!(waves?.radioSource || waves?.bang?.[3] || waves?.warble?.length);
    if (spatial || daylight) {
      if (this.worldNear?.length !== width * height) this.worldNear = new Float32Array(width * height);
      else this.worldNear.fill(0);
    }
    this.depth.fill(Infinity);
    const { vertices, uvs, triangleCount } = this.scene;
    const smokeColor = new Float32Array(4);
    for (let tri = 0, run = 0; tri < triangleCount; tri++) {
      if (worldOnly && tri === hudRuns?.[run]) {
        tri = hudRuns[run+1]-1;
        run += 2;
        continue;
      }
      const a = tri * 18, b = a + 6, c = b + 6;
      if (worldOnly && vertices[a+2] < -.5) continue;
      const ax = (1 + vertices[a]) * width / 2, ay = (1 - vertices[a + 1]) * height / 2;
      const bx = (1 + vertices[b]) * width / 2, by = (1 - vertices[b + 1]) * height / 2;
      const cx = (1 + vertices[c]) * width / 2, cy = (1 - vertices[c + 1]) * height / 2;
      const area = (bx - ax) * (cy - ay) - (by - ay) * (cx - ax);
      if (!area) continue;
      const x0 = Math.max(0, Math.ceil(Math.min(ax, bx, cx) - 0.5));
      const x1 = Math.min(width - 1, Math.floor(Math.max(ax, bx, cx) - 0.5));
      const y0 = Math.max(0, Math.ceil(Math.min(ay, by, cy) - 0.5));
      const y1 = Math.min(height - 1, Math.floor(Math.max(ay, by, cy) - 0.5));
      const du = (by - cy) / area, dv = (cy - ay) / area;
      // Barycentric coordinates times the triangle altitudes give edge
      // distances in pixels, as in the GPU blueprint shaders.
      let hu, hv, hw, weight;
      // Screen text is a separate pass on the GPU. Keep its ink here too.
      const wire = blueprint && vertices[a + 2] >= -.5;
      if (wire) {
        const twiceArea = Math.abs(area);
        hu = twiceArea / Math.hypot(by - cy, cx - bx);
        hv = twiceArea / Math.hypot(cy - ay, ax - cx);
        hw = twiceArea / Math.hypot(ay - by, bx - ax);
        weight = smoothstep(2, 6, Math.min(hu, hv, hw));
      }
      const winding = Math.sign(area);
      const edgeU = topLeft(cx - bx, cy - by, winding);
      const edgeV = topLeft(ax - cx, ay - cy, winding);
      const edgeW = topLeft(bx - ax, by - ay, winding);
      const tag = vertices[a+5] > 15.5 ? 16 : 0;
      const uv = tri * 12, textured = vertices[a+5]-tag > 7.5;
      const ball = tag && vertices[a+5]-tag-(textured?8:0)>3.5;
      const blueMark = tag + (ball ? 4 : 0) + (textured ? 8 : 0);
      const layer=Math.round(uvs[uv+3]),onStone=textured && layer===stoneLayer;
      const picture = !blueprint && textured && this.pictures[layer];
      // Recover paint coordinates at the corners, before the pixel loop.
      const stonePaint = picture && layer === flagstoneLayer && (night || game || this.bowlPaint?.tiles.size)
        ? [uv, uv+4, uv+8].map(k => {
            const depth = uvs[k+2];
            const [x,z] = flagstoneGround(uvs[k]/depth, uvs[k+1]/depth);
            return [(x/28+.5)*depth, (z/28+.5)*depth];
          }) : null;
      const opacityMark = vertices[a + 3] > 1.5 ? Math.floor(vertices[a + 3] * 0.5 + 0.25) : 0;
      const smoke = vertices[a + 3] < -8;
      const code = -vertices[a + 3] - 8, flow = Math.floor(code) / 24, strength = (code - Math.floor(code) - .125) / .75;
      const materialAlpha = opacityMark > 1 ? (opacityMark - 1) / 8 : opacityMark ? 0.42 : 1;
      const portalBit = vertices[a+4] > 7.5 ? 8 : 0;
      const screenMark = vertices[a+4]-portalBit > 3.5 ? 4 : 0;
      const cut = portalBit && portalNear && !screenMark && !opacityMark && !smoke;
      for (let y = y0; y <= y1; y++) {
        const dy = y + 0.5 - cy, dx = x0 + 0.5 - cx;
        let u = du * dx + (cx - bx) * dy / area, v = dv * dx + (ax - cx) * dy / area;
        for (let x = x0; x <= x1; x++, u += du, v += dv) {
          const w = 1 - u - v;
          if (u < 0 || v < 0 || w < 0 || (u === 0 && !edgeU) || (v === 0 && !edgeV) || (w === 0 && !edgeW)) continue;
          const index = y * width + x;
          const z = Math.fround(u * vertices[a + 2] + v * vertices[b + 2] + w * vertices[c + 2]);
          if (z > this.depth[index]) continue;
          if (cut && portalNear[index] && u*uvs[uv+2]+v*uvs[uv+6]+w*uvs[uv+10] > portalNear[index]) continue;
          if (wire) {
            this.depth[index] = z;
            const at = index * 4;
            const edge = Math.min(u*hu, v*hv, w*hw);
            const invZ = u*uvs[uv+2] + v*uvs[uv+6] + w*uvs[uv+10];
            const line = (1 - smoothstep(0, 1, edge)) * weight * (.26 + .74 * smoothstep(.002, .09, invZ));
            data[at] = red + wireR*line; data[at+1] = green + wireG*line; data[at+2] = blue + wireB*line;
            continue;
          }
          let r = (u * vertices[a + 3] + v * vertices[b + 3] + w * vertices[c + 3] - 2 * opacityMark) * 255;
          let g = (u * vertices[a + 4] + v * vertices[b + 4] + w * vertices[c + 4] - screenMark - portalBit) * 255;
          let bl = (u * vertices[a + 5] + v * vertices[b + 5] + w * vertices[c + 5] - blueMark) * 255;
          let alpha = materialAlpha;
          if (smoke) {
            cloudPixel(flow, strength, g / 255, bl / 255, x, y, smokeColor);
            alpha = smokeColor[3];
            if (!alpha) continue;
            r = smokeColor[0] * 255; g = smokeColor[1] * 255; bl = smokeColor[2] * 255;
          }
          if (picture) {
            const invZ = u * uvs[uv + 2] + v * uvs[uv + 6] + w * uvs[uv + 10];
            let s = (u * uvs[uv] + v * uvs[uv + 4] + w * uvs[uv + 8]) / invZ;
            let t = (u * uvs[uv + 1] + v * uvs[uv + 5] + w * uvs[uv + 9]) / invZ;
            const bowl=Math.round(uvs[uv+3])===roofLayer && s>2.5;
            if (bowl) s-=4;
            const slab=onStone?Math.min(8,Math.max(0,Math.floor(s*.5))):0;
            let pu=onStone?s-2*slab:s*(15/28)+.5,pv=onStone?t:t*(15/28)+.5;
            if (stonePaint) {
              pu = (u*stonePaint[0][0] + v*stonePaint[1][0] + w*stonePaint[2][0])/invZ;
              pv = (u*stonePaint[0][1] + v*stonePaint[1][1] + w*stonePaint[2][1])/invZ;
            }
            if (onStone && deckRows){const k=108+4*slab;s=(deckRows[k]*pu+deckRows[k+1])*.52;t=(deckRows[k+2]*pv+deckRows[k+3])*.52;}
            if (s < -0.001 || t < -0.001 || s > 1.001 || t > 1.001) { s -= Math.floor(s); t -= Math.floor(t); }
            const col = Math.min(picture.width - 1, Math.max(0, Math.floor(s * picture.width)));
            const row = Math.min(picture.height - 1, Math.max(0, Math.floor(t * picture.height)));
            const texel = (row * picture.width + col) * 4;
            if (picture.pixels[texel + 3] < 128) continue;
            if (daylight && !screenMark && z >= -.5) {
              const tr = picture.pixels[texel]/255, tg = picture.pixels[texel+1]/255, tb = picture.pixels[texel+2]/255;
              const neutral = .70 - .31*(.2126*tr + .7152*tg + .0722*tb);
              r *= neutral + .48*tr;
              g *= neutral + .48*tg;
              bl *= neutral + .48*tb;
            } else {
              r *= picture.pixels[texel] / 255; g *= picture.pixels[texel + 1] / 255; bl *= picture.pixels[texel + 2] / 255;
            }
            if (!daylight && bowl && bankReady) {
              const ref=this.pictures[BANK_LAYER];
              const rx=Math.min(ref.width-1,Math.max(0,Math.floor(pu*ref.width)));
              const ry=Math.min(ref.height-1,Math.max(0,Math.floor(pv*ref.height)));
              const i=4*(ry*ref.width+rx);
              if(ref.pixels[i+3]) {
                r+=(ref.pixels[i]-r)*.6;g+=(ref.pixels[i+1]-g)*.6;bl+=(ref.pixels[i+2]-bl)*.6;
              }
            }
            if(!daylight && onStone && deckRows?.[slab*12+3]) {
              const i=slab*12,ref=this.pictures[DECK_MIRROR_LAYER+slab];
              const depth=deckRows[i+8]*pu+deckRows[i+9]*pv+deckRows[i+10];
              if(ref && depth>.05){
                const px=(deckRows[i]*pu+deckRows[i+1]*pv+deckRows[i+2])/depth;
                const py=(deckRows[i+4]*pu+deckRows[i+5]*pv+deckRows[i+6])/depth;
                if(Math.abs(px)<.99 && Math.abs(py)<.99){
                  const sx=Math.min(ref.width-2,Math.max(1,Math.floor((px*.5+.5)*ref.width)));
                  const sy=Math.min(ref.height-2,Math.max(1,Math.floor((.5-py*.5)*ref.height)));
                  const k=(sy*ref.width+sx)*4, p=ref.pixels;
                  r+=(.5*(p[k-4]+p[k+4])-r)*.16;g+=(.5*(p[k-3]+p[k+5])-g)*.16;bl+=(.5*(p[k-2]+p[k+6])-bl)*.16;
                }
              }
            }
            const pigment=onStone?this.platformPaint:(bowl || stonePaint)?this.bowlPaint:null;
            if (pigment?.tiles.size) {
              const pad=onStone ? 0 : PAINT_PAD;
              const x=Math.min(PAINT_SIZE+pad-1,Math.max(-pad,Math.floor(pu*PAINT_SIZE)));
              const y=Math.min(PAINT_SIZE+pad-1,Math.max(-pad,Math.floor(pv*PAINT_SIZE)));
              const id=keyOf(x,y);
              const tile=pigment.tiles.get(id);
              if (tile) {
                const k=((y & 31)*PAINT_TILE+(x & 31))*4, b=tile.bytes;
                const wash=this.washMix && pigment.fade?.tiles.get(id);
                const aged=wash && wash.after;
                if (aged && (aged===b || (aged[k]===b[k] && aged[k+1]===b[k+1] && aged[k+2]===b[k+2] && aged[k+3]===b[k+3]))) {
                  const old=wash.before, m=this.washMix, a=(b[k+3]+(old[k+3]-b[k+3])*m)/255;
                  r+=(b[k]+(old[k]-b[k])*m-r)*a;
                  g+=(b[k+1]+(old[k+1]-b[k+1])*m-g)*a;
                  bl+=(b[k+2]+(old[k+2]-b[k+2])*m-bl)*a;
                } else {
                  const a=b[k+3]/255;
                  if (!onStone && a && isSprayInk(b[k]<<16 | b[k+1]<<8 | b[k+2])) {
                    const seed = ((x*173+y*997+x*y*29)&255)/255;
                    const band = .5+.5*Math.sin(.113*x+.183*y);
                    const tint = .66+.3*band+.22*seed;
                    const shine = 44*band**3 + (seed>.91 ? 235*Math.max(0,Math.sin(flakeTime*4.1+seed*154))**8 : 0);
                    r+=(b[k]*tint+shine-r)*a;
                    g+=(b[k+1]*tint+shine-g)*a;
                    bl+=(b[k+2]*tint+shine-bl)*a;
                  } else {
                    r+=(b[k]-r)*a; g+=(b[k+1]-g)*a; bl+=(b[k+2]-bl)*a;
                  }
                }
              }
            }
            if (stonePaint && (night || game)) stoneGlow(glow,(pu-.5)*28,(pv-.5)*28,lights);
          }
          if (marks) marks[index] = tag ? (ball ? 2 : 1) : 0;
          if (ball) {
            r=(1-flash)*(1.22*r+8)+245*flash;
            g=(1-flash)*(1.22*g+36)+255*flash;
            bl=(1-flash)*(1.22*bl+29)+240*flash;
          } else if ((night || game) && z>=-.5 && !screenMark) {
            r*=1-.31*night; g*=1-.25*night; bl*=1-.085*night;
            if (stonePaint) { r+=glow[0]; g+=glow[1]; bl+=glow[2]; }
          }
          this.depth[index] = z;
          if (spatial || daylight) this.worldNear[index] = z < -.5 || screenMark ? -1
            : u * uvs[uv + 2] + v * uvs[uv + 6] + w * uvs[uv + 10];
          const p = index * 4;
          data[p] += (r - data[p]) * alpha;
          data[p + 1] += (g - data[p + 1]) * alpha;
          data[p + 2] += (bl - data[p + 2]) * alpha;
        }
      }
    }
    if (marks) for (let i=0; i<marks.length; i++) {
      if (marks[i] || this.depth[i]<-.5) continue;
      const mark = Math.max(i%width ? marks[i-1] : 0, (i+1)%width ? marks[i+1] : 0,
        marks[i-width] || 0,marks[i+width] || 0);
      if (!mark) continue;
      const p=4*i;
      data[p]=mark===2 ? 87 : 255; data[p+1]=mark===2 ? 255 : 51; data[p+2]=mark===2 ? 222 : 133;
    }
    if (daylight) this.drawDaylight(darkOutline);
    if (spatial) this.warpWorld(waves);
    if (lens) this.gradeReplay(lens, clear);
    if (stillWater) this.drawStillWater(stillWater);
    if (waves?.pulse) this.drawPulse(...waves.pulse);
    if (lens?.flight > 0 || flight > 0) this.drawFlight(lens?.flight || flight, lens?.time);
    overlay?.(this.image);
    this.context.putImageData(this.image, 0, 0);
  }

  // A single exposure of seaFlow in sea-return.mjs for software prints.
  // Shade the rays once, then visit only the pixels inside each bubble.
  drawStillWater({sx,sy,time:t}) {
    if (!(sx>0 && sy>0)) return;
    const {width:w,height:h,data}=this.image;
    const dx=2/(w*sx), dy=2/(h*sy);
    const wake=smoothstep(0,.13,t), water=wake*(1-smoothstep(.69,1.93,t));
    for(let row=0,i=0;row<h;row++){
      const y=(h*.5-row-.5)*dy, wave=4*y+2.6*t+Math.sin(3*y-3*t);
      for(let col=0;col<w;col++,i+=4) {
        const x=(col+.5-w*.5)*dx, rr=x*x+y*y, beams=Math.sin(11*x+wave);
        const light=water*(.43+.57/(1+3*rr)+.09*beams+.055*Math.sin(19*Math.sqrt(rr)-15*t+beams));
        const shaft=255*Math.max(0,beams)*Math.max(0,Math.sin(5*x-4*y+t*3));
        data[i]+=light*(.03*shaft+.028*(255-data[i]));
        data[i+1]+=light*(.16*shaft+.42*(255-data[i+1]));
        data[i+2]+=light*(.06*shaft+.6*(255-data[i+2]));
      }
    }
    const fract=v=>v-Math.floor(v);
    for(const offset of [0,3.33,7.67]) {
      const cycle=1.02*t+.16*t*t+offset, age=fract(cycle), scale=7.4-6.4*age;
      const ox=17.3*Math.floor(cycle), oy=5.7*Math.floor(cycle);
      const gain=255*wake*(1-smoothstep(1.18,2.75,t))*smoothstep(0,.16,age)*(1-smoothstep(.78,1,age));
      if(!gain) continue;
      for(let v=Math.floor(oy-scale/sy);v<=oy+scale/sy;v++)
        for(let u=Math.floor(ox-scale/sx);u<=ox+scale/sx;u++){
          const seed=fract(Math.sin(17.7*u+43.3*v)*4321.7), phase=seed*31+age*8;
          const cx=w*.5+(u+.3+.4*fract(11*seed)+.075*Math.sin(phase)-ox)/(dx*scale);
          const cy=h*.5-(v+.3+.4*fract(19*seed)+.075*Math.cos(phase*.8)-oy)/(dy*scale);
          const size=(.026+.145*seed**3)/scale, wobble=.11*Math.sin(phase);
          const rx=size/(dx*(1+wobble)), ry=size/(dy*(1-wobble));
          for(let j=Math.max(0,Math.floor(cy-1.1*ry));j<Math.min(h,cy+1.1*ry);j++)
            for(let i=Math.max(0,Math.floor(cx-1.1*rx));i<Math.min(w,cx+1.1*rx);i++) {
              const x=(i+.5-cx)/rx, y=(cy-j-.5)/ry, d=Math.sqrt(x*x+y*y);
              const rim=1-smoothstep(.025,.25,Math.abs(d-.82));
              const shine=1-smoothstep(.06,.38,Math.sqrt((x+.36)**2+(y-.48)**2));
              const value=gain*(.48*rim+shine+.09*(1-smoothstep(.6,1,d))), k=4*(j*w+i);
              data[k]+=.72*value; data[k+1]+=value; data[k+2]+=value;
            }
        }
    }
  }

  // Software fallback for pulseGlass. Keep the HUD clear on the CPU too.
  drawPulse(kick, crack) {
    const {width, height, data} = this.image;
    const beat = Math.abs(kick), front = .98 - .17 * beat;
    const tint = kick < 0 ? [20,219,255] : [245,8,23];
    const opening = (1-crack)**2, red = .93*smoothstep(0, .87, crack);
    const tooth = v => Math.abs(v - Math.floor(v) - .5) - .25;
    for (let x=0; x<width; x++) {
      const u = (2*x+1)/width-1, ax = Math.abs(u);
      const split = crack ? smoothstep(0,.24,1-crack)*(.084*tooth(u*2.4+.08)
        +.105*tooth(u*5.7)+.046*tooth(u*19)+.014*tooth(u*61.3)) : 0;
      for (let y=0; y<height; y++) {
        const i = y*width+x;
        if (this.depth[i] < -.5) continue;
        const v = 1-(2*y+1)/height, p = i*4;
        if (crack) {
          const gap = Math.abs(v-split)-(1.42-.39*ax)*opening;
          const wash = red*smoothstep(-.035,.008,gap);
          const scar = (1-smoothstep(.004,.021,Math.abs(gap)))*crack;
          data[p] += (240-.88*data[p])*wash + 255*scar;
          data[p+1] += (3-.88*data[p+1])*wash + 224*scar;
          data[p+2] += (10-.88*data[p+2])*wash + 150*scar;
        } else {
          const corner = Math.max(0,1-Math.abs(ax-Math.abs(v))/.38);
          const edge = Math.max(ax,Math.abs(v))+.1*Math.min(u*u,v*v)+.076*corner*corner;
          if (edge < front-.12) continue;
          const w = smoothstep(front-.12,front+.14,edge);
          const rim = 1-smoothstep(0,.047,Math.abs(edge-front));
          for (let k=0; k<3; k++)
            data[p+k] += beat*((tint[k]*(1-.64*w)-data[p+k])*w + tint[k]*.29*rim);
        }
      }
    }
  }

  drawDaylight(dark) {
    const {width, height, data} = this.image;
    const near = this.worldNear, inks = dark ? darkInks : lightInks;
    const pair = (i, a, b, d) => {
      const da = near[i+a], db = near[i+b];
      if (da < 0 || db < 0) return 0; // HUD and screens carry no world depth.
      return smoothstep(.055, .24, (2*d-da-db)/Math.max(d,.0001));
    };
    for (let y = 0; y < height; y++) for (let x = 0; x < width; x++) {
      const i = y * width + x, p = i * 4, d = near[i];
      if (d < 0) continue; // HUD and screen pixels
      const left = x ? -1 : 0, right = x+1 < width ? 1 : 0;
      const up = y ? -width : 0, down = y+1 < height ? width : 0;
      const sides = Math.max(pair(i,left,right,d), pair(i,up,down,d));
      const corners = pair(i,left+up,right+down,d) + pair(i,right+up,left+down,d);
      const l = -Math.min(x,2), r = Math.min(width-1-x,2);
      const u = -Math.min(y,2)*width, b = Math.min(height-1-y,2)*width;
      const outerSides = Math.max(pair(i,l,r,d),pair(i,u,b,d));
      const outerCorners = pair(i,l+u,r+b,d) + pair(i,r+u,l+b,d);
      const coverage = Math.max(.64*sides + .18*corners, .49*outerSides + .15*outerCorners);
      const ink = inks[inkIndex(data[p], data[p+1], data[p+2])];
      const luma = .2126*data[p] + .7152*data[p+1] + .0722*data[p+2];
      const ramp = 5*Math.sqrt(luma/255), step = Math.floor(ramp);
      const value = (step + smoothstep(.38,.62,ramp-step))/5;
      const tone = 255*(dark ? .055 + .42*value : .26 + .70*value);
      for (let ch=0; ch<3; ch++) {
        const face = tone + .80*(data[p+ch]-luma);
        data[p+ch] = face + coverage*(ink[ch]-face);
      }
    }
  }

  // The winning triangle supplies reciprocal optical depth. Sample only another
  // pixel on that surface so a wave behind the watch or a wall cannot pull it along.
  warpWorld(waves) {
    const {width, height, data} = this.image;
    const {radioSource, radioProject = [0,0,0,0], bang, sx, sy, lens = 0} = waves;
    if (this.wavePicture?.length !== data.length) this.wavePicture = new Uint8ClampedArray(data.length);
    const src = this.wavePicture;
    src.set(data);
    const near = this.worldNear, storm = Math.min(1, .8 * (waves.radio?.delay || 0) + (waves.radio?.uneven || 0));
    const bass = waves.warbleBass?.[0] || 0, level = waves.warbleBass?.[1] || 0;
    const time = waves.time ?? performance.now() / 1000;
    // Tabulate the radial pulse once per source, outside the software pixel loop.
    const rings = (waves.warble || []).map(([x,y,reach,push], index) => {
      const pulse = new Float32Array(129);
      for (let n = 0; n < pulse.length; n++) {
        const k = n / 128;
        const wave = .65 * Math.sin(k*19 - time*(8+6*bass) - index*1.9) + .35 * Math.sin(k*7 - time*3.1 + level*5);
        pulse[n] = wave * push * (1-k)**2 * (reach < 0 ? 1 : smoothstep(0,.12,k)) *
          (1+1.6*bass)*6*(waves.unit || 1/320)*width;
      }
      return {x,y,reach:Math.abs(reach),solid:reach<0,pulse,swirlX:Math.cos(time*7.3+index),swirlY:Math.sin(time*5.1+index)};
    });
    for (let y = 0; y < height; y++) for (let x = 0; x < width; x++) {
      const i = y * width + x;
      if (near[i] <= .00001) continue;
      const z = 1 / near[i];
      if ((!radioSource || Math.abs(z - radioSource[2]) > radioSource[3]) && !bang?.[3] && !rings.length) continue;
      const qx = (2 * (x + .5) / width - 1) / sx - radioProject[0];
      const qy = (1 - 2 * (y + .5) / height) / sy - radioProject[1];
      const r = Math.hypot(qx,qy), k = lens && r ? unlens(r, lens) / r : 1;
      const rayX = qx * k, rayY = qy * k;
      let offsetX = 0, offsetY = 0;
      if (radioSource) {
        const dx = rayX * z - radioSource[0], dy = rayY * z - radioSource[1], dz = z - radioSource[2];
        const dist = Math.hypot(dx,dy,dz);
        if (dist < radioSource[3] && dist > .001) {
          const travel = radioTravel(dist, storm, radioProject[2], radioProject[3], waves.radio?.uneven || 0, waves.radio?.innerRadius) / dist;
          const invZ = 1 / Math.max(.1,z + dz * travel);
          const nx = (rayX * z + dx * travel) * invZ, ny = (rayY * z + dy * travel) * invZ;
          const bend = lens ? 1 + (2 / (1 + Math.sqrt(1 + nx*nx + ny*ny)) - 1) * lens : 1;
          offsetX += (nx * bend - qx) * sx * width * .5;
          offsetY -= (ny * bend - qy) * sy * height * .5;
        }
      }
      if (bang?.[3]) {
        const dx = rayX * z - bang[0], dy = rayY * z - bang[1], dz = z - bang[2];
        const front = 1 - smoothstep(0, .30 + bang[3] * .06, Math.abs(Math.hypot(dx, dy, dz) - bang[3]));
        const lx = dx - rayX * dz, ly = dy - rayY * dz;
        const push = front * (1 - bang[3] / 5) * Math.min(1, 12 / z) * 9
          * (waves.unit || 1 / 320) * width / Math.max(.01, Math.hypot(lx, ly));
        offsetX += lx * push;
        offsetY -= ly * push;
      }
      for (const ring of rings) {
        const dx = qx + radioProject[0] - ring.x/sx, dy = qy + radioProject[1] - ring.y/sy;
        const rr = dx*dx + dy*dy;
        if (rr >= ring.reach*ring.reach || rr < 1e-10) continue;
        const r = Math.sqrt(rr), k = r/ring.reach, push = ring.pulse[Math.round(k*128)];
        let ux = dx/r, uy = dy/r;
        if (ring.solid && k < .25) {
          const mix = smoothstep(0,.25,k);
          ux = ux*mix + ring.swirlX*(1-mix);
          uy = uy*mix + ring.swirlY*(1-mix);
          const len = Math.max(.0001,Math.hypot(ux,uy));
          ux /= len; uy /= len;
        }
        offsetX += ux*push;
        offsetY -= uy*push;
      }
      const nextX = Math.round(x + offsetX), nextY = Math.round(y + offsetY);
      if ((nextX === x && nextY === y) || nextX < 0 || nextX >= width || nextY < 0 || nextY >= height) continue;
      const j = nextY * width + nextX;
      if (near[j] <= .00001 || Math.abs(1 / near[j] - z) >= Math.max(.35,z * .12)) continue;
      const to = i * 4, from = j * 4;
      data[to] = src[from]; data[to+1] = src[from+1]; data[to+2] = src[from+2];
    }
  }

  // Software counterpart of the live lens for the wrist, ZIP and Oven.
  // Use the recorded eye depth for focus and haze before grading the image.
  gradeReplay(lens, sky) {
    const { width, height, data } = this.image;
    if (this.replayOutput !== this.image) {
      this.replayOutput = this.image;
      this.source = new Uint8ClampedArray(data.length);
      this.rim = new Float32Array(width * height);
      for (let y = 0; y < height; y++) for (let x = 0; x < width; x++) {
        const r = Math.hypot(.9 * (2 * (x + .5) / width - 1), 2 * (y + .5) / height - 1);
        this.rim[y * width + x] = 1 - .22 * smoothstep(.55, 1.45, r);
      }
    }
    const src = this.source;
    src.set(data);
    const { a, b } = lens.range, focus = lens.focus > 0 ? 1 / lens.focus : 0;
    const dx = Math.round((lens.blur?.[0] || 0) * width / 2);
    const dy = Math.round((lens.blur?.[1] || 0) * height / 2);
    const hazeR = sky[0] * 255, hazeG = sky[1] * 255, hazeB = sky[2] * 255;
    for (let y = 0; y < height; y++) {
      for (let x = 0; x < width; x++) {
        const i = y * width + x, p = i * 4, depth = this.depth[i];
        const near = depth < 1 - 3 / 0x400000 ? Math.max(0, (a - depth) / b) : 0;
        const mist = near > 0 && near < 1/25 ? (1 - 2 ** (-(1 / near - 25) / 160)) * (.85 - .55 * lens.dof) : 0;
        let r = src[p], g = src[p+1], blue = src[p+2];
        const blur = Math.round(Math.min(3, Math.max(0, Math.abs(near - focus) - .1) * 5 * lens.dof));
        if (blur || dx || dy) {
          const x1 = Math.max(0, Math.min(width-1, x + dx - blur)), x2 = Math.max(0, Math.min(width-1, x + dx + blur));
          const y1 = Math.max(0, Math.min(height-1, y + dy - blur)), y2 = Math.max(0, Math.min(height-1, y + dy + blur));
          const p1 = (y1 * width + x1) * 4, p2 = (y2 * width + x2) * 4;
          r = .5*r + .25*(src[p1] + src[p2]);
          g = .5*g + .25*(src[p1+1] + src[p2+1]);
          blue = .5*blue + .25*(src[p1+2] + src[p2+2]);
        }
        r += (hazeR - r) * mist; g += (hazeG - g) * mist; blue += (hazeB - blue) * mist;
        if (lens.glaze !== 0) {
          const luma = .299*r + .587*g + .114*blue, warm = smoothstep(.15, .85, luma / 255);
          const rim = this.rim[i];
          r = gradeChannel(r, luma, -.04 + .09*warm) * rim;
          g = gradeChannel(g, luma, -.01 + .01*warm) * rim;
          blue = gradeChannel(blue, luma, .05 - .10*warm) * rim;
        }
        data[p] = r; data[p+1] = g; data[p+2] = blue;
      }
    }
  }

  // Software lens. Project the two ends of each pin directly into the image.
  drawFlight(strength, seconds = performance.now() / 1000) {
    const { width, height, data } = this.image;
    const mix = Math.min(1, strength / .92);
    const cover = mix * mix * (3 - 2 * mix);
    for (let i = 0; i < this.depth.length; i++) {
      if (this.depth[i] < -.5) continue; // The HUD sits in front of the lens.
      const at = i * 4;
      data[at] += (4 - data[at]) * cover;
      data[at + 1] += (4 - data[at + 1]) * cover;
      data[at + 2] += (13 - data[at + 2]) * cover;
    }
    if (!this.pins) {
      let seed = 3571;
      const random = () => (seed = Math.imul(seed, 1664525) + 1013904223 >>> 0) / 4294967296;
      this.pins = Array.from({ length: 760 }, () => {
        const angle = random() * Math.PI * 2, span = .036 + .64 * random() ** 2;
        return { x: Math.cos(angle) * span, y: Math.sin(angle) * span, phase: random(), warm: random() > .82 };
      });
    }
    const clock = seconds * .64;
    for (const pin of this.pins) {
      const z = 1 - 1.12 * ((clock + pin.phase) % 1);
      const near = height / (2 * Math.max(.001, z));
      const far = height / (2 * Math.max(.001, z + .035 + .047 * strength));
      // Stop at the edge even when the leading end has passed the eye.
      const end = Math.min(near, width / (2 * Math.abs(pin.x)), height / (2 * Math.abs(pin.y)));
      if (end < far) continue;
      const steps = Math.ceil((end - far) * Math.max(Math.abs(pin.x), Math.abs(pin.y)));
      for (let n = 0; n <= steps; n++) {
        const d = far + (end - far) * n / Math.max(1, steps);
        const x = Math.floor(width / 2 + pin.x * d), y = Math.floor(height / 2 + pin.y * d);
        if (x < 0 || x >= width || y < 0 || y >= height) continue;
        const i = y * width + x;
        if (this.depth[i] < -.5) continue;
        const tip = Math.min(1, (d - far + 1) / (near - far + 1));
        const light = cover * (.35 + .65 * tip) * Math.min(1, (1 - z) * 8);
        data[4 * i] += light * (pin.warm ? 250 : 65 + 155 * tip);
        data[4 * i + 1] += light * (pin.warm ? 120 + 90 * tip : 160 + 70 * tip);
        data[4 * i + 2] += light * (pin.warm ? 75 + 130 * tip : 250);
      }
    }
  }

  destroy() { this.pictures.length = 0; this.scratch = null; }
}
