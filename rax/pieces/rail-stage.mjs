// Tiny Z-buffer for a cartridge. No DOM, graphics device or texture asset
// is needed. Bake fixed geometry once and transform each vertex once per view.
import {FOCAL} from './rail-rules.mjs';
const {min,max,ceil,sin,cos,hypot,PI}=Math;
const little=new Uint8Array(new Uint32Array([1]).buffer)[0];
export const rgba=c=>little ? 0xff000000 | (c&255)<<16 | c&0xff00 | c>>16 : c<<8|255;
export function blend(a,b,t) {
  const s=1-t;
  return (((a>>16)*s+(b>>16)*t)<<16) | ((((a>>8)&255)*s+((b>>8)&255)*t)<<8) | ((a&255)*s+(b&255)*t);
}
const dark=(c,t)=>blend(c,0x170f35,t);

export class Mesh {
  xyz=[]; faces=[];
  clear() { this.xyz.length=0; this.faces.length=0; }
  finish() {
    this.xyz=new Float32Array(this.xyz);
    this.faces=new Int32Array(this.faces);
    return this;
  }
  point(x,y,z) { return this.xyz.push(x,y,z)-3; }
  face(a,b,c,d,color) { this.faces.push(a,b,c,d,color); }
  quad(a,b,c,d,col) {
    this.face(this.point(...a),this.point(...b),this.point(...c),this.point(...d),col);
  }
  tri(a,b,c,col) { this.face(this.point(...a),this.point(...b),this.point(...c),-1,col); }
  // A box may turn about Y and bank about Z. The palette has a warm
  // overhead light, a violet shadow, and a harder edge on its left.
  box(x,y,z,w,h,d,col,yaw=0,roll=0) {
    const i=this.xyz.length;
    const c=cos(yaw),s=sin(yaw),r=cos(roll),v=sin(roll);
    const wx=w*.5*r, wy=w*.5*v, hx=-h*.5*v, hy=h*.5*r;
    const dx=d*.5*s, dz=d*.5*c;
    for (let k=-1;k<=1;k+=2) {
      const px=x+k*dx,pz=z+k*dz;
      this.xyz.push(
        px-c*(wx+hx),y-wy-hy,pz+s*(wx+hx),px+c*(wx-hx),y+wy-hy,pz-s*(wx-hx),
        px+c*(wx+hx),y+wy+hy,pz-s*(wx+hx),px-c*(wx-hx),y-wy+hy,pz+s*(wx-hx));
    }
    this.face(i,i+3,i+6,i+9,col);
    this.face(i+12,i+15,i+18,i+21,dark(col,.19));
    this.face(i,i+12,i+21,i+9,dark(col,.15));
    this.face(i+3,i+6,i+18,i+15,dark(col,.32));
    this.face(i+9,i+6,i+18,i+21,blend(col,0xfff2ce,.16));
    this.face(i,i+3,i+15,i+12,dark(col,.43));
  }
  // Square beams in arbitrary directions, including stair rails and limbs.
  beam(a,b,r,col) {
    const x=b[0]-a[0],y=b[1]-a[1],z=b[2]-a[2],l=hypot(x,z),n=hypot(l,y);
    if (n<.00001) return;
    const i=this.xyz.length, ux=l?r*z/l:r,uz=l?-r*x/l:0;
    const vx=uz*y/n,vy=r*l/n,vz=-ux*y/n;
    for(const p of [a,b]) {
      const [x,y,z]=p;
      this.xyz.push(x+ux+vx,y+vy,z+uz+vz, x-ux+vx,y+vy,z-uz+vz,
        x-ux-vx,y-vy,z-uz-vz, x+ux-vx,y-vy,z+uz-vz);
    }
    this.face(i,i+3,i+15,i+12,blend(col,0xfff4c4,.14));
    this.face(i+3,i+6,i+18,i+15,col);
    this.face(i+6,i+9,i+21,i+18,dark(col,.35));
    this.face(i+9,i,i+12,i+21,dark(col,.19));
    this.face(i,i+3,i+6,i+9,col);
    this.face(i+12,i+15,i+18,i+21,col);
  }
  // A lathe profile is a list of [height,radius] pairs from bottom to top.
  lathe(x,y,z,rx,h,rz,profile,col,n=8,turn=0) {
    let base=this.xyz.length;
    for (let j=0;j<profile.length;j+=2) {
      const level=profile[j],r=profile[j+1];
      for (let k=0;k<n;k++) {
        const a=turn+2*PI*k/n;
        this.xyz.push(x+rx*r*sin(a),y+h*level,z-rz*r*cos(a));
      }
      if (j) for (let k=0;k<n;k++) {
        const a=base+3*k,b=base+3*((k+1)%n),stride=3*n;
        const light=.22*cos(turn+2*PI*(k+.5)/n+.7)+.5*(profile[j-1]-r);
        const c=light<.16 ? dark(col,min(.55,.16-light)) : blend(col,0xfffaca,min(.45,light-.16));
        if (!r) this.face(a,b,a+stride,-1,c);
        else if (!profile[j-1]) this.face(a,b+stride,a+stride,-1,c);
        else this.face(a,b,b+stride,a+stride,c);
      }
      if(j)base+=3*n;
    }
  }
  ball(x,y,z,rx,ry,rz,col,n=8) { this.lathe(x,y,z,rx,ry,rz,round,col,n); }
  cone(x,y,z,r,h,col,n=7) { this.lathe(x,y,z,r,h,r,point,col,n); }
}
const round=[-1,0,-.68,.76,0,1,.68,.76,1,0],point=[0,0,0,1,1,0];

const near=.18;
export class Lens {
  constructor(width=256,height=256) {
    this.width=width; this.height=height;
    this.color=new Uint32Array(width*height);
    this.pixels=new Uint8ClampedArray(this.color.buffer);
    this.depth=new Float32Array(width*height);
    this.cam=new Float32Array(0);
    this.xy=new Float32Array(0);
    this.cut=new Float64Array(18);
    this.triangles=0;
  }
  begin(eye,fog,far) {
    this.eye=eye; this.fog=fog; this.far=far; this.triangles=0;
    this.depth.fill(0);
  }
  // Scan across pixel centres. Inverse depth is affine in screen space.
  triangle(ax,ay,aw,bx,by,bw,cx,cy,cw,color) {
    const width=this.width,height=this.height;
    if ((ax<0&&bx<0&&cx<0)||(ax>=width&&bx>=width&&cx>=width)) return;
    if (ay>by) { let q=ax;ax=bx;bx=q;q=ay;ay=by;by=q;q=aw;aw=bw;bw=q; }
    if (by>cy) { let q=bx;bx=cx;cx=q;q=by;by=cy;cy=q;q=bw;bw=cw;cw=q; }
    if (ay>by) { let q=ax;ax=bx;bx=q;q=ay;ay=by;by=q;q=aw;aw=bw;bw=q; }
    const y0=max(0,ceil(ay-.5)),y1=min(height,ceil(cy-.5));
    if (y1<=y0) return;
    const A=bx-ax,B=cx-ax,C=by-ay,D=cy-ay,det=A*D-B*C;
    if (det===0) return;
    const dw=((bw-aw)*D-(cw-aw)*C)/det;
    const ac=B/D,ab=C?A/C:0,bc=cy===by?0:(cx-bx)/(cy-by);
    const along=(cw-aw)/D;
    const depth=this.depth, rgb=this.color;
    this.triangles++;
    for(let y=y0;y<y1;y++) {
      const py=y+.5;
      const a=ax+ac*(py-ay), b=py<by ? ax+ab*(py-ay) : bx+bc*(py-by);
      const x0=max(0,ceil(min(a,b)-.5)), x1=min(width,ceil(max(a,b)-.5));
      let w=aw+along*(py-ay)+dw*(x0+.5-a);
      const end=y*width+x1;
      for(let i=y*width+x0;i<end;i++,w+=dw) if (w>depth[i]) {
        depth[i]=w; rgb[i]=color;
      }
    }
  }
  // Clip in camera space before dividing. A wall or a rail can cross the
  // near plane while its two ends are well outside the visible square.
  clip(a,b,c,d,color) {
    const m=this.cam, out=this.cut;
    let prev=d<0?c:d, n=0;
    for(let k=0;k<(d<0?3:4);k++) {
      const v=k===0?a:k===1?b:k===2?c:d;
      const z=m[v+2],last=m[prev+2];
      if ((z>=near)!==(last>=near)) {
        const t=(near-last)/(z-last);
        out[n++]=this.width*.5+(m[prev]+t*(m[v]-m[prev]))*(FOCAL/near);
        out[n++]=this.height*.5-(m[prev+1]+t*(m[v+1]-m[prev+1]))*(FOCAL/near);
        out[n++]=1/near;
      }
      if (z>=near) {
        out[n++]=this.xy[v];out[n++]=this.xy[v+1];out[n++]=this.xy[v+2];
      }
      prev=v;
    }
    for(let i=6;i<n;i+=3)
      this.triangle(out[0],out[1],out[2],out[i-3],out[i-2],out[i-1],out[i],out[i+1],out[i+2],color);
  }
  draw(mesh,unlit=false) {
    const {xyz,faces}=mesh, len=xyz.length;
    if(len>this.cam.length) {
      const n=max(4096,2*len);
      this.cam=new Float32Array(n); this.xy=new Float32Array(n);
    }
    const e=this.eye,m=this.cam,p=this.xy,w=this.width*.5,h=this.height*.5;
    for(let i=0;i<len;i+=3) {
      const dx=xyz[i]-e.x,dy=xyz[i+1]-e.y,dz=xyz[i+2]-e.z;
      const side=dx*e.c-dz*e.s, f=dz*e.c+dx*e.s;
      const up=dy*e.cp-f*e.sp,z=f*e.cp+dy*e.sp;
      const x=side*e.cr+up*e.sr, y=up*e.cr-side*e.sr;
      m[i]=x;m[i+1]=y;m[i+2]=z;
      if(z>=near) {
        const q=1/z;
        p[i]=w+x*FOCAL*q;p[i+1]=h-y*FOCAL*q;p[i+2]=q;
      }
    }
    const range=this.far,fog=this.fog;
    for(let i=0;i<faces.length;i+=5) {
      const a=faces[i],b=faces[i+1],c=faces[i+2],d=faces[i+3],f=d<0?c:d;
      const lo=min(m[a+2],m[b+2],m[c+2],m[f+2]);
      if (lo>=range || max(m[a+2],m[b+2],m[c+2],m[f+2])<near) continue;
      if(lo>=near && (min(p[a],p[b],p[c],p[f])>=2*w || max(p[a],p[b],p[c],p[f])<0 ||
          min(p[a+1],p[b+1],p[c+1],p[f+1])>=2*h || max(p[a+1],p[b+1],p[c+1],p[f+1])<0)) continue;
      const tint=faces[i+4],u=max(0,(lo-3)/(range-3));
      const color=rgba(unlit ? tint : blend(tint,fog,u*(.42+.58*u)));
      if (lo<near) {this.clip(a,b,c,d,color);continue;}
      this.triangle(p[a],p[a+1],p[a+2],p[b],p[b+1],p[b+2],p[c],p[c+1],p[c+2],color);
      if(d>=0)this.triangle(p[a],p[a+1],p[a+2],p[c],p[c+1],p[c+2],p[d],p[d+1],p[d+2],color);
    }
  }
}
