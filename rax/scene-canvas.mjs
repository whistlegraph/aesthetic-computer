import { blueprintInk, inkIndex, lightInks, darkInks } from './outline.mjs';
import { BANK_LAYER } from './bank-reflection.mjs';
// A depth-buffered triangle sink for browsers that decline both GPU contexts.
// The projector supplies clipped geometry, vertex colours and perspective UVs.
import { DECK_MIRROR_LAYER } from './platform-material.mjs';
import { flagstoneGround } from './flagstones.mjs';
import { stoneGlow, unlit } from './bowl-light.mjs';
import { GLOW_INK } from './skate-bowl.mjs';
import { PAINT_SIZE, PAINT_TILE, PAINT_PAD, keyOf } from './bowl-paint.mjs';
import { noStones, singingStone, stonePixel, underLight } from './glow-stones.mjs';
import { groundScale, RIM_SCALE } from './bowl-surface.mjs';
import { BankGrain, canvasInk, paintUniforms, PAINT_VECTORS, isSprayInk } from './bowl-texture.mjs';
import { OskiewarScene3D } from './engine/scene3d.mjs';

import { lensScale, unlens } from './planet.mjs';
import { gradeChannel } from './lens-grade.mjs';
import { faceSample } from './binocular.mjs';
import { sunglassRay, transmit } from './sunglass-lens.mjs';
import { eyePasses } from './eye-fusion.mjs';
import { rocketBend } from './rocket-wave.mjs';
import { radioTravel } from './radio-field.mjs';
import { cloudPixel } from './smoke.mjs';

const smoothstep = (a, b, v) => {
  const t = Math.max(0, Math.min(1, (v - a) / (b - a)));
  return t * t * (3 - 2 * t);
};

// Only one of two adjacent triangles owns pixels exactly on their common edge.
// Repeated additions can put a shared edge a few ulps above or below
// zero. Give only the top-left triangle that narrow band.
const edgeLimit = (x, y, winding) => (y === 0 ? x * winding > 0 : y * winding < 0) ? -1e-12 : 1e-12;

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
    const { data } = this.image;
    this.rgba = new Uint32Array(data.buffer, data.byteOffset, w * h);
    this.depth = new Float32Array(w * h);
    this.waveRays = null;
  }

  setPlatformPaint(source) { this.platformPaint=source; }
  paintFx = new Float32Array(PAINT_VECTORS*4);
  sample = new Float32Array(4);
  bankGrain = new BankGrain();
  setBowlPaint(source, drop, darkness = 0) {
    const settled = this.bowlPaint===source && this.paintGeneration===source?.generation;
    this.bowlPaint=source;
    this.darkness=darkness;
    this.paintGeneration=source?.generation;
    paintUniforms(this.paintFx, source, drop);
    this.movingInk = this.paintFx[0] > 0 || this.paintFx[2] < 1;
    if (!source || (settled && !this.movingInk)) this.bankGrain.advance(source);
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

  present({ lights=unlit, stones=noStones, metal, clear, blueprint = false, daylight = false, darkOutline = false, bankReady=false, flagstoneLayer=-1, roofLayer=-1, stoneLayer=-1, deckRows=null, flight = 0, lens, worldWaves, overlay, portal, portalLens = 0, worldOnly=false, hudRuns }) {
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
    // Clamp once in the native byte order and copy four channels per pixel.
    data[0] = red; data[1] = green; data[2] = blue; data[3] = 255;
    this.rgba.fill(this.rgba[0], 1);
    const waves = blueprint ? null : worldWaves || lens;
    if (blueprint) daylight = false;
    const spatial = !!(waves?.radioSource || waves?.bang?.[3] || waves?.rocketWaves || waves?.warble?.length);
    const cones = !worldOnly && eyePasses(waves);
    const stereo = cones?.length === 2;
    const keepNear = spatial || daylight || !!cones || !!waves?.blackout;
    if (keepNear) {
      if (this.worldNear?.length !== width * height) this.worldNear = new Float32Array(width * height);
      else this.worldNear.fill(0);
    }
    this.depth.fill(Infinity);
    const { vertices, uvs, triangleCount } = this.scene;
    const { depth: depthBuffer, worldNear } = this;
    const smokeColor = new Float32Array(4), stoneUV = new Float64Array(6);
    const pane=new Float32Array(4), tone=new Float32Array(4), bounce=new Float32Array(9);
    const uplight=stones[1] && metal?.seaEye && waves && !blueprint;
    // Reconstruct the three world positions once per face. The character's
    // facets are small enough to interpolate the bounce across each one.
    const east=metal?.east, up=metal?.up, eye=metal?.seaEye;
    const north=uplight && [up[1]*east[2]-up[2]*east[1], up[2]*east[0]-up[0]*east[2], up[0]*east[1]-up[1]*east[0]];
    // The room can submit a full-screen tint before the cabinet textures.
    // Keep HUD depth out of the world until every world surface is drawn,
    // preserving submission order within each pass just like the GPU.
    const passes = worldOnly ? 1 : 2;
    const sky = this.rgba[0];
    const eyes = stereo && this.projectEyes(waves);
    // -1 and 0 draw left and right through the same software rasterizer.
    // Keep the winning colour and inverse depth, then clear for the other.
    for (let pass = stereo ? -1 : 0; pass < passes; pass++) for (let tri = 0, run = 0; tri < triangleCount; tri++) {
      if (tri === 0 && pass === 0 && stereo) {
        if (waves.blackout) this.drawFlashlight(waves);
        eyes.left.set(data);
        eyes.depthL.set(worldNear);
        this.rgba.fill(sky);
        marks?.fill(0);
        depthBuffer.fill(Infinity);
        worldNear.fill(0);
      }
      if (tri === 0 && pass === 1) {
        if (waves?.blackout) this.drawFlashlight(waves);
        if (cones) this.fuseEyes(waves, cones, eyes);
        if (waves?.binocular) this.drawBinocular(waves);
      }
      if (worldOnly && tri === hudRuns?.[run]) {
        tri = hudRuns[run+1]-1;
        run += 2;
        continue;
      }
      const a = tri * 18, b = a + 6, c = b + 6;
      if ((vertices[a+2] < -.5) !== (pass === 1)) continue;
      const paired = stereo && pass !== 1;
      const points = paired ? eyes.points[pass+1] : vertices;
      const i0 = paired ? tri*6 : a, i1 = paired ? i0+2 : b, i2 = paired ? i0+4 : c;
      const ax = (1 + points[i0]) * width / 2, ay = (1 - points[i0+1]) * height / 2;
      const bx = (1 + points[i1]) * width / 2, by = (1 - points[i1+1]) * height / 2;
      const cx = (1 + points[i2]) * width / 2, cy = (1 - points[i2+1]) * height / 2;
      const area = (bx - ax) * (cy - ay) - (by - ay) * (cx - ax);
      if (!area) continue;
      const x0 = Math.max(0, Math.ceil(Math.min(ax, bx, cx) - 0.5));
      const x1 = Math.min(width - 1, Math.floor(Math.max(ax, bx, cx) - 0.5));
      const y0 = Math.max(0, Math.ceil(Math.min(ay, by, cy) - 0.5));
      const y1 = Math.min(height - 1, Math.floor(Math.max(ay, by, cy) - 0.5));
      if (x0 > x1 || y0 > y1) continue;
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
      const edgeU = edgeLimit(cx - bx, cy - by, winding);
      const edgeV = edgeLimit(ax - cx, ay - cy, winding);
      const edgeW = edgeLimit(bx - ax, by - ay, winding);
      // w = 1 - u - v can decrease even when one of u and v increases
      // and the other decreases. Leave nearly horizontal edges to the
      // per-pixel test so rounding cannot change shared-edge coverage.
      const leavingW = du + dv > 1e-12;
      const tag = vertices[a+5] > 15.5 ? 16 : 0;
      const uv = tri * 12, textured = vertices[a+5]-tag > 7.5;
      const ball = tag && vertices[a+5]-tag-(textured?8:0)>3.5;
      const blueMark = tag + (ball ? 4 : 0) + (textured ? 8 : 0);
      const layer=Math.round(uvs[uv+3]),onStone=textured && layer===stoneLayer;
      const picture = !blueprint && textured && this.pictures[layer];
      // Share one set of corner coordinates across the thousands of stone
      // faces that need paint or pool lighting. Keep full precision for UVs.
      const walk = picture && layer === stones[0];
      const band=stones[2] && picture && layer===flagstoneLayer ? Math.round(uvs[uv+1]/uvs[uv+2]/32) : 0;
      const sounding=band && singingStone(tone,stones,2*Math.abs(band)-(band<0?1:2));
      const stonePaint = walk || (picture && layer === flagstoneLayer && (night || game || this.bowlPaint?.tiles.size));
      if (stonePaint) {
        for (let j = 0; j < 6; j += 2) {
          const k = uv + j * 2, depth = uvs[k + 2];
          flagstoneGround(uvs[k] / depth, uvs[k + 1] / depth, stoneUV, j);
          stoneUV[j] = (stoneUV[j] / 28 + .5) * depth;
          stoneUV[j + 1] = (stoneUV[j + 1] / 28 + .5) * depth;
        }
      }
      const opacityMark = vertices[a + 3] > 1.5 ? Math.floor(vertices[a + 3] * 0.5 + 0.25) : 0;
      const smoke = vertices[a + 3] < -8;
      const code = -vertices[a + 3] - 8, flow = Math.floor(code) / 24, strength = (code - Math.floor(code) - .125) / .75;
      const materialAlpha = opacityMark > 1 ? (opacityMark - 1) / 8 : opacityMark ? 0.42 : 1;
      const portalBit = vertices[a+4] > 7.5 ? 8 : 0;
      const screenMark = vertices[a+4]-portalBit > 3.5 ? 4 : 0;
      const cut = portalBit && portalNear && !screenMark && !opacityMark && !smoke;
      // Keep the same vertex values for the whole span, even after writing
      // the depth and color buffers in the inner loop.
      const az = vertices[a + 2], bz = vertices[b + 2], cz = vertices[c + 2];
      const ar = vertices[a + 3], br = vertices[b + 3], cr = vertices[c + 3];
      const ag = vertices[a + 4], bg = vertices[b + 4], cg = vertices[c + 4];
      const ab = vertices[a + 5], bb = vertices[b + 5], cb = vertices[c + 5];
      const near0 = uvs[uv + 2], near1 = uvs[uv + 6], near2 = uvs[uv + 10];
      let lit=false;
      if (uplight && !walk && pass !== 1 && !screenMark && !smoke && !opacityMark) {
        bounce.fill(0);
        for (let j=0;j<3;j++) {
          const iz=uvs[uv+4*j+2];
          if (iz<.0008) continue;
          const px=(vertices[a+6*j]-metal.shift[0])/waves.sx, py=(vertices[a+6*j+1]-metal.shift[1])/waves.sy;
          const r=Math.sqrt(px*px+py*py), k=waves.lens && r ? unlens(r,waves.lens)/r : 1;
          const y=eye[1]+((px*up[0]+py*up[1])*k+up[2])/iz;
          const x=eye[0]+((px*east[0]+py*east[1])*k+east[2])/iz;
          const z=eye[2]+((px*north[0]+py*north[1])*k+north[2])/iz;
          if (underLight(bounce,stones,x,y,z,3*j)) lit=true;
        }
      }
      for (let y = y0; y <= y1; y++) {
        const dy = y + 0.5 - cy, dx = x0 + 0.5 - cx;
        let u = du * dx + (cx - bx) * dy / area, v = dv * dx + (ax - cx) * dy / area;
        // Step to the left edges with the same additions as the inner
        // loop so shared edges keep their exact subpixel coverage.
        let x = x0;
        if (u < edgeU) {
          if (du <= 0) continue;
          do { u += du; v += dv; x++; } while (u < edgeU && x <= x1);
        }
        if (v < edgeV) {
          if (dv <= 0) continue;
          do { u += du; v += dv; x++; } while (v < edgeV && x <= x1);
        }
        if (1 - u - v < edgeW) {
          if (leavingW) continue;
          do { u += du; v += dv; x++; } while (1 - u - v < edgeW && x <= x1);
        }
        for (; x <= x1; x++, u += du, v += dv) {
          if (u < edgeU || v < edgeV) break;
          const w = 1 - u - v;
          if (w < edgeW) { if (leavingW) break; continue; }
          const index = y * width + x;
          const z = Math.fround(u * az + v * bz + w * cz);
          if (z > depthBuffer[index]) continue;
          const invZ = u * near0 + v * near1 + w * near2;
          if (cut && portalNear[index] && invZ > portalNear[index]) continue;
          if (wire) {
            depthBuffer[index] = z;
            const at = index * 4;
            const edge = Math.min(u*hu, v*hv, w*hw);
            const line = (1 - smoothstep(0, 1, edge)) * weight * (.26 + .74 * smoothstep(.002, .09, invZ));
            data[at] = red + wireR*line; data[at+1] = green + wireG*line; data[at+2] = blue + wireB*line;
            continue;
          }
          let r = (u * ar + v * br + w * cr - 2 * opacityMark) * 255;
          let g = (u * ag + v * bg + w * cg - screenMark - portalBit) * 255;
          let bl = (u * ab + v * bb + w * cb - blueMark) * 255;
          let alpha = materialAlpha, phosphor = 0;
          if (smoke) {
            cloudPixel(flow, strength, g / 255, bl / 255, x, y, smokeColor);
            alpha = smokeColor[3];
            if (!alpha) continue;
            r = smokeColor[0] * 255; g = smokeColor[1] * 255; bl = smokeColor[2] * 255;
          }
          if (picture) {
            let s = (u * uvs[uv] + v * uvs[uv + 4] + w * uvs[uv + 8]) / invZ;
            let t = (u * uvs[uv + 1] + v * uvs[uv + 5] + w * uvs[uv + 9]) / invZ;
            const bowl=layer===roofLayer && s>2.5;
            if (bowl) s-=4;
            const slab=onStone?Math.min(8,Math.max(0,Math.floor(s*.5))):0;
            let pu=onStone?s-2*slab:s*(15/28)+.5,pv=onStone?t:t*(15/28)+.5;
            if (stonePaint) {
              pu = (u*stoneUV[0] + v*stoneUV[2] + w*stoneUV[4])/invZ;
              pv = (u*stoneUV[1] + v*stoneUV[3] + w*stoneUV[5])/invZ;
            }
            if (onStone && deckRows){const k=108+4*slab;s=(deckRows[k]*pu+deckRows[k+1])*.52;t=(deckRows[k+2]*pv+deckRows[k+3])*.52;}
            if (walk) { s*=.5; t*=.5; }
            const stadium=opacityMark && s>=-96 && s<=-93 && t>=-96 && t<=-93;
            const led=stadium && s < -94.5;
            if (s < -0.001 || t < -0.001 || s > 1.001 || t > 1.001) { s -= Math.floor(s); t -= Math.floor(t); }
            const col = Math.min(picture.width - 1, Math.max(0, Math.floor(s * picture.width)));
            const row = Math.min(picture.height - 1, Math.max(0, Math.floor(t * picture.height)));
            const texel = (row * picture.width + col) * 4;
            if (picture.pixels[texel + 3] < 128) continue;
            if (stadium) {
              // At software resolution use the mean area of a lit diode.
              r=picture.pixels[texel]; g=picture.pixels[texel+1]; bl=picture.pixels[texel+2];
              alpha=led ? .16+.62*(.49+.24*(.21*r+.72*g+.07*bl)/255) : .36;
              alpha*=1-.91*smoothstep(.14,.33,invZ);
              if (led) { r=Math.min(255,1.19*r); g=Math.min(255,1.19*g); bl=Math.min(255,1.19*bl); }
            } else if (walk) {
              stonePixel(pane,stones,(pu-.5)*28/RIM_SCALE,(pv-.5)*28/RIM_SCALE,picture.pixels,texel);
              r=pane[0]; g=pane[1]; bl=pane[2];
            } else if (daylight && !screenMark && z >= -.5) {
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
              const inv = groundScale(Math.hypot(pu-.5,pv-.5)*28);
              const rx=Math.min(ref.width-1,Math.max(0,Math.floor(((pu-.5)*inv+.5)*ref.width)));
              const ry=Math.min(ref.height-1,Math.max(0,Math.floor(((pv-.5)*inv+.5)*ref.height)));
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
                const k=((y & 31)*PAINT_TILE+(x & 31))*4;
                if (!onStone && (this.movingInk || (this.paintFx[1] && tile.rev > 0))) {
                  const ink = this.sample;
                  canvasInk(ink,this.paintFx,pigment,id,x,y,tile.bytes,k);
                  const a=ink[3]/255;
                  if (this.darkness && (ink[0]<<16 | ink[1]<<8 | ink[2])===GLOW_INK) phosphor=this.darkness*a;
                  r+=(ink[0]-r)*a; g+=(ink[1]-g)*a; bl+=(ink[2]-bl)*a;
                } else {
                  const b=onStone ? tile.bytes : this.bankGrain.read(id,tile);
                  const a=b[k+3]/255;
                  const rgb=b[k]<<16 | b[k+1]<<8 | b[k+2];
                  if (!onStone && rgb===GLOW_INK) phosphor=this.darkness*a;
                  if (!onStone && a && isSprayInk(rgb)) {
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
            if (walk) {
              const scatter=.24+1.24*picture.pixels[texel+3]/255;
              pane[0]=r*scatter; pane[1]=g*scatter; pane[2]=bl*scatter;
            } else if (stonePaint && (night || game)) {
              const mx=(pu-.5)*28, mz=(pv-.5)*28, inv=groundScale(Math.sqrt(mx*mx+mz*mz));
              stoneGlow(glow,mx*inv,mz*inv,lights);
            }
          }
          if (marks) marks[index] = tag ? (ball ? 2 : 1) : 0;
          if (ball) {
            r=(1-flash)*(1.22*r+8)+245*flash;
            g=(1-flash)*(1.22*g+36)+255*flash;
            bl=(1-flash)*(1.22*bl+29)+240*flash;
          } else if ((night || game) && z>=-.5 && !screenMark && !(smoke && smokeColor[0]-smokeColor[2]>=.06)) {
            r*=1-.31*night; g*=1-.25*night; bl*=1-.085*night;
            if (stonePaint && !walk) { r+=glow[0]; g+=glow[1]; bl+=glow[2]; }
          }
          if (walk) {
            r+=(pane[0]-r)*pane[3]; g+=(pane[1]-g)*pane[3]; bl+=(pane[2]-bl)*pane[3];
          } else if (sounding) {
            const power=tone[3]*.81;
            r+=power*(r*.14+tone[0]*(107+.42*r));
            g+=power*(g*.14+tone[1]*(107+.42*g));
            bl+=power*(bl*.14+tone[2]*(107+.42*bl));
          } else if (lit) {
            r+=(u*bounce[0]+v*bounce[3]+w*bounce[6])*(1-.68*r/255);
            g+=(u*bounce[1]+v*bounce[4]+w*bounce[7])*(1-.68*g/255);
            bl+=(u*bounce[2]+v*bounce[5]+w*bounce[8])*(1-.68*bl/255);
          }
          // Keep the luminous core on machines without filtered GPU textures.
          if (phosphor) {
            const hot=phosphor*phosphor;
            r+=(18+193*hot-r)*phosphor;
            g+=(255-g)*Math.min(1,1.6*phosphor);
            bl+=(92+135*hot-bl)*phosphor;
          }
          depthBuffer[index] = z;
          // Keep a screen's exclusion flag and its true depth until fusion.
          if (keepNear) worldNear[index] = z < -.5 ? -1 : screenMark ? paired ? -1-invZ : -1 : invZ;
          const p = index * 4;
          if (alpha === 1) {
            data[p] = r; data[p+1] = g; data[p+2] = bl;
          } else {
            data[p] += (r - data[p]) * alpha;
            data[p + 1] += (g - data[p + 1]) * alpha;
            data[p + 2] += (bl - data[p + 2]) * alpha;
          }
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
    if (waves?.pulse) this.drawPulse(...waves.pulse);
    if (lens?.flight > 0 || flight > 0) this.drawFlight(lens?.flight || flight, lens?.time);
    overlay?.(this.image);
    this.context.putImageData(this.image, 0, 0);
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

  copyWorld() {
    const { data } = this.image;
    if (this.wavePicture?.length !== data.length) this.wavePicture = new Uint8ClampedArray(data.length);
    this.wavePicture.set(data);
    return this.wavePicture;
  }

  // Resolve after the depth test, before HUD ink. Projecting at each
  // vertex instead would leave the centre of a large wall entirely dark.
  drawFlashlight({sx,sy,blackout:[,on,flash]}) {
    const {width,height,data}=this.image, near=this.worldNear;
    for (let y=0;y<height;y++) {
      const ry=(1-(2*y+1)/height)/sy;
      for (let x=0;x<width;x++) {
        const i=y*width+x, inv=near[i];
        if (!(inv>0)) continue;
        const z=1/inv, d=Math.max(.1,z-.32);
        const dx=((((2*x+1)/width-1)/sx)*z+.265)/d-.046;
        const dy=(ry*z+.154)/d-.027;
        const r=dx*dx+dy*dy;
        const lamp=on*(1-smoothstep(.124,.227,r))*(.74+.63*(1-smoothstep(.014,.08,r)))/
          (1+.008*d*d)*(1-smoothstep(14,24,d));
        const hand=1-smoothstep(.7,1,z), fire=flash*Math.max(0,1-d*.085);
        const j=i*4;
        data[j]=data[j]*(.034+.49*hand+lamp+1.85*fire)+2+76*fire;
        data[j+1]=data[j+1]*(.052+.58*hand+.94*lamp+.93*fire)+3+39*fire;
        data[j+2]=data[j+2]*(.08+.71*hand+.8*lamp+.35*fire)+4+11*fire;
      }
    }
  }

  // Canvas receives lensed vertices. Recover the original sight lines
  // before translating each corner, then apply the same lens to each eye.
  // A table of radius squared avoids a Newton solve at each vertex/pixel.
  rayScale({sx,sy,lens}) {
    if (!lens) return () => 1;
    const limit = Math.ceil(1/(sx*sx) + 1/(sy*sy));
    const rays = this.eyeRays ??= {k: new Float64Array(4097)};
    const scale = (rays.k.length - 1)/limit;
    if (rays.limit !== limit || rays.lens !== lens) {
      rays.limit = limit;
      rays.lens = lens;
      rays.k[0] = 1;
      for (let j = 1; j < rays.k.length; j++) {
        const r = Math.sqrt(j/scale);
        rays.k[j] = unlens(r, lens)/r;
      }
    }
    return (x,y) => {
      const t = (x*x+y*y)*scale, j = Math.floor(t);
      if (j+1 >= rays.k.length) {
        const r = Math.sqrt(t/scale);
        return unlens(r,lens)/r;
      }
      return rays.k[j] + (rays.k[j+1]-rays.k[j])*(t-j);
    };
  }

  projectEyes(waves) {
    const {sx,sy,lens,cones} = waves;
    const {vertices,uvs,triangleCount} = this.scene;
    const n = this.depth.length;
    const eyes = this.eyePair ??= {};
    if (eyes.depthL?.length !== n) {
      eyes.depthL = new Float32Array(n);
      eyes.depthR = new Float32Array(n);
      eyes.left = new Uint8ClampedArray(n*4);
    }
    const count = triangleCount*6;
    if (!eyes.points || eyes.points[0].length < count) {
      eyes.points = cones.map(() => new Float32Array(count + 6000));
    }
    const k = this.rayScale(waves);
    for (let i=0, u=2, j=0; j<count; i+=6, u+=4, j+=2) {
      if (vertices[i+2] < -.5) continue;
      const x = vertices[i]/sx, y = vertices[i+1]/sy;
      const m = k(x,y);
      for (let side=0; side<2; side++) {
        const cone = cones[side], dst = eyes.points[side];
        const rx = x*m + cone[0]*(cone[1]-uvs[u])-cone[2], ry = y*m-cone[3];
        const bend = lensScale(rx,ry,lens);
        dst[j] = rx*bend*sx;
        dst[j+1] = ry*bend*sy;
      }
    }
    return eyes;
  }

  fuseEyes(waves, cones, eyes) {
    const {width,height,data} = this.image;
    const {sx,sy,lens,shades} = waves;
    const a=cones[0], b=cones[1] || a;
    const hitL=[0,0,0], hitR=[0,0,0];
    const k = this.rayScale(waves), right = this.copyWorld();
    const near = this.worldNear;
    const left = eyes ? eyes.left : right;
    if (eyes) eyes.depthR.set(near);
    const depth = d => d<0 ? -1-d : d;
    const sample = (x,y) => {
      const m = lensScale(x,y,lens);
      const col = Math.floor((1+x*m*sx)*width/2), row = Math.floor((1-y*m*sy)*height/2);
      return col>=0 && col<width && row>=0 && row<height ? row*width+col : -1;
    };
    for (let row=0; row<height; row++) for (let col=0; col<width; col++) {
      const i = row*width+col;
      const x = ((2*col+1)/width-1)/sx, y = (1-(2*row+1)/height)/sy;
      const m = k(x,y), rx=x*m, ry=y*m;
      const periphery = smoothstep(.12,.92,Math.sqrt(rx*rx+ry*ry));
      const dl = eyes ? depth(eyes.depthL[i]) : 0;
      const dr = eyes ? depth(eyes.depthR[i]) : 0;
      let d = Math.max(dl,dr);
      const parallax = a[0]*(a[1]-d);
      const keep = periphery*Math.min(.56,.018/Math.max(.0001,Math.abs(parallax)))*smoothstep(.14,.95,Math.abs(d-a[1]));
      const shift = parallax*(1-keep), follow=1-.91*periphery;
      const kl = shades ? sunglassRay(hitL,rx,ry,-1,a,shades.fit) : 1;
      const kr = shades ? sunglassRay(hitR,rx,ry,1,b,shades.fit) : 1;
      const lx = rx*kl-a[2]*follow, ly = ry*kl-a[3]*follow;
      const rx0 = rx*kr-b[2]*follow, ry0 = ry*kr-b[3]*follow;
      let l = sample(lx+shift,ly), r = sample(rx0-shift,ry0);
      let weight = smoothstep(-1.25,1.25,rx);
      if (eyes && l>=0 && r>=0) {
        // Same correspondence test as the GPU. Try the far surface if
        // neither projected ray found the foreground silhouette.
        const tolerance=Math.max(.06,.14*d);
        if (Math.abs(dl-dr)>tolerance &&
            Math.max(depth(eyes.depthL[l]),depth(eyes.depthR[r]))<d-tolerance) {
          d=Math.min(dl,dr);
          const retry=a[0]*(a[1]-d)*(1-keep);
          l=sample(lx+retry,ly);
          r=sample(rx0-retry,ry0);
        }
        const ml=Math.abs(depth(eyes.depthL[l])-d), mr=Math.abs(depth(eyes.depthR[r])-d);
        const confidence=smoothstep(.07,.35,Math.abs(ml-mr)/Math.max(.4,d));
        weight+=confidence*((ml>mr ? 1 : 0)-weight);
      }
      if (l<0) { l=i; weight=1; }
      if (r<0) { r=i; weight=0; }
      if (eyes) {
        const z=weight>.5 ? eyes.depthR[r] : eyes.depthL[l];
        near[i]=z<0 ? -1 : z;
      }
      if (shades) {
        transmit(hitL,-1,left,4*l,shades);
        transmit(hitR, 1,right,4*r,shades);
        for (let c=0; c<3; c++) data[4*i+c]=hitL[c]*(1-weight)+hitR[c]*weight;
      } else {
        for (let c=0; c<3; c++) data[4*i+c]=left[4*l+c]*(1-weight)+right[4*r+c]*weight;
      }
    }
  }

  drawBinocular(waves) {
    const {width,height,data} = this.image;
    const {sx,sy,binocular} = waves, color = [0,0,0], scale = this.rayScale(waves);
    for (let y=height>>1; y<height; y++) {
      const qy = (1-2*(y+.5)/height)/sy;
      for (let x=0; x<width; x++) {
        const qx = (2*(x+.5)/width-1)/sx, k = scale(qx,qy), p = 4*(y*width+x);
        const alpha = qy < 0 ? faceSample(binocular, qx*k, qy*k, color) : 0;
        if (alpha) for (let c=0; c<3; c++) data[p+c] += alpha*(color[c]*255-data[p+c]);
      }
    }
  }

  // The winning triangle supplies reciprocal optical depth. Sample only another
  // pixel on that surface so a wave behind the watch or a wall cannot pull it along.
  warpWorld(waves) {
    const {width, height, data} = this.image;
    const {radioSource, radioProject = [0,0,0,0], bang, rocketWaves, sx, sy, lens = 0} = waves;
    const wave = rocketWaves && [0,0,0], unit = (waves.unit || 1/320)*width;
    const [ox, oy] = radioProject;
    const bangReach = bang?.[3] ? bang[3] + (.30 + bang[3] * .06) : 0;
    let left = 0, right = width, top = 0, bottom = height;
    // A radial lens keeps rays on their side of the optical axis. A single
    // source wholly on one side cannot displace pixels on the other side.
    if (!wave && !waves.warble?.length && !!radioSource !== !!bangReach && sx > 0 && sy > 0 && lens < 1) {
      const [x, y, z, radius] = radioSource || bang;
      const r = radioSource ? radius : bangReach;
      if (z + r <= 0) return;
      const cx = (1 + ox * sx) * width / 2, cy = (1 - oy * sy) * height / 2;
      if (x >= r) left = Math.max(0, Math.floor(cx));
      if (x <= -r) right = Math.min(width, Math.ceil(cx));
      if (y <= -r) top = Math.max(0, Math.floor(cy));
      if (y >= r) bottom = Math.min(height, Math.ceil(cy));
    }
    const src = this.copyWorld();
    const near = this.worldNear, storm = Math.min(1, .8 * (waves.radio?.delay || 0) + (waves.radio?.uneven || 0));
    const bass = waves.warbleBass?.[0] || 0, level = waves.warbleBass?.[1] || 0;
    const time = waves.time ?? performance.now() / 1000;
    // A screen pixel's ray only changes with the projection. Depth, the
    // speaker and the wavefront can move without solving the lens again.
    // Fill on demand and keep doubles so sampling rounds to the same pixel.
    let factors;
    if (lens && (radioSource || bangReach || wave)) {
      const rays = this.waveRays ??= { factors: new Float64Array(width * height) };
      if (rays.sx !== sx || rays.sy !== sy || rays.ox !== ox || rays.oy !== oy || rays.lens !== lens) {
        rays.factors.fill(0);
        Object.assign(rays, {sx, sy, ox, oy, lens});
      }
      factors = rays.factors;
    }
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
    for (let y = top; y < bottom; y++) for (let x = left; x < right; x++) {
      const i = y * width + x;
      if (near[i] <= .00001) continue;
      const z = 1 / near[i];
      const radioHere = radioSource && Math.abs(z - radioSource[2]) < radioSource[3];
      const bangHere = bangReach && Math.abs(z - bang[2]) < bangReach;
      if (!radioHere && !bangHere && !wave && !rings.length) continue;
      const qx = (2 * (x + .5) / width - 1) / sx - ox;
      const qy = (1 - 2 * (y + .5) / height) / sy - oy;
      let k = 1;
      if (factors && (radioHere || bangHere || wave)) {
        k = factors[i];
        if (!k) {
          const r = Math.hypot(qx,qy);
          factors[i] = k = r ? unlens(r, lens) / r : 1;
        }
      }
      const rayX = qx * k, rayY = qy * k;
      let offsetX = 0, offsetY = 0;
      if (wave) {
        rocketBend(rocketWaves,rayX,rayY,z,wave);
        offsetX = wave[0]*unit;
        offsetY = wave[1]*unit;
      }
      if (radioHere) {
        const dx = rayX * z - radioSource[0], dy = rayY * z - radioSource[1], dz = z - radioSource[2];
        const d2 = dx*dx + dy*dy + dz*dz;
        if (d2 < radioSource[3]*radioSource[3] && d2 > .001**2) {
          const dist = Math.hypot(dx,dy,dz);
          const travel = radioTravel(dist, storm, radioProject[2], radioProject[3], waves.radio?.uneven || 0, waves.radio?.innerRadius) / dist;
          const invZ = 1 / Math.max(.1,z + dz * travel);
          const nx = (rayX * z + dx * travel) * invZ, ny = (rayY * z + dy * travel) * invZ;
          const bend = lensScale(nx, ny, lens);
          offsetX += (nx * bend - qx) * sx * width * .5;
          offsetY -= (ny * bend - qy) * sy * height * .5;
        }
      }
      if (bangHere) {
        const dx = rayX * z - bang[0], dy = rayY * z - bang[1], dz = z - bang[2];
        const front = 1 - smoothstep(0, .30 + bang[3] * .06, Math.abs(Math.hypot(dx, dy, dz) - bang[3]));
        const lx = dx - rayX * dz, ly = dy - rayY * dz;
        const push = front * (1 - bang[3] / 5) * Math.min(1, 12 / z) * 9
          * (waves.unit || 1 / 320) * width / Math.max(.01, Math.hypot(lx, ly));
        offsetX += lx * push;
        offsetY -= ly * push;
      }
      for (const ring of rings) {
        const dx = qx + ox - ring.x/sx, dy = qy + oy - ring.y/sy;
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
      const crest = wave ? wave[2] : 0;
      if ((!crest && nextX === x && nextY === y) || nextX < 0 || nextX >= width || nextY < 0 || nextY >= height) continue;
      const j = nextY * width + nextX;
      if (near[j] <= .00001 || Math.abs(1 / near[j] - z) >= Math.max(.35,z * .12)) continue;
      const to = i * 4, from = j * 4;
      data[to] = src[from]+14*crest;
      data[to+1] = src[from+1]+48*crest;
      data[to+2] = src[from+2]+61*crest;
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
