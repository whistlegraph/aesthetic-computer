// The glass is fixed to the camera. Intersect the moving spray with the
// moving glass once, then keep the deposit in viewport coordinates.
const clamp = x => Math.max(0,Math.min(1,x));
const dot = (axis,x,y,z) => axis[0]*x+axis[1]*y+axis[2]*z;

export function sprayContact(p,previous,eye,camera) {
  const {forward,right,up,sx,sy} = camera;
  const near = .17;
  const x = p.x-eye.x, y = p.y-eye.y, z = p.z-eye.z;
  const end = dot(forward,x,y,z);
  if (end>near) return;
  const a = p.fromX-previous.x, b = p.fromY-previous.y, c = p.fromZ-previous.z;
  const start = dot(forward,a,b,c);
  if (!(start>near)) return;
  const t = (start-near)/(start-end);
  const project = axis => dot(axis,a+t*(x-a),b+t*(y-b),c+t*(z-c))/near;
  const u = project(right), v = project(up);
  const k = camera.squeeze(u,v);
  const px = u*sx*k+(camera.shiftX||0), py = v*sy*k+(camera.shiftY||0);
  if (Math.abs(px)>1 || Math.abs(py)>1) return;
  return [(1+px)/2,(1-py)/2];
}

// Each bead carries the pigment it picked up at the surface. Large impacts coat the window. A
// receding edge sheds beads, some pinned, others heavy enough to run.
export class LensWater {
  constructor(random=Math.random) {
    this.rand = random;
    this.drops = [];
    this.vx=this.vy=0;
  }

  // Positions stay in viewport fractions. Distances use the shorter edge.
  get spanX() { return Math.max(1,this.aspect); }
  get spanY() { return Math.max(1,1/this.aspect); }

  // Project the old gaze onto the current glass. A fast look to the right
  // leaves the water moving left. Ignore cuts and long frame gaps.
  shake(camera,dt) {
    const prev=this.gaze;
    this.gaze=camera.forward;
    if (!prev || (!this.sheet && !this.drops.length) || dt>.16 ||
        dot(camera.forward,...prev)<.5) {
      this.vx=this.vy=0;
      return;
    }
    if (dt<=0) return;
    const x=dot(camera.right,...prev), y=-dot(camera.up,...prev);
    const r=Math.hypot(x,y);
    // Leave slow looks and ordinary walking sway alone.
    const speed=Math.min(9,Math.max(0,Math.asin(Math.min(1,r))/dt-1.45));
    if (!speed && !this.vx && !this.vy) return;

    // Integrate the easing over the frame so the throw doesn't depend on FPS.
    const gain=speed ? .9*speed/r : 0, tx=x*gain, ty=y*gain;
    const tau=.065, blend=-Math.expm1(-dt/tau);
    const dx=tx*dt+(this.vx-tx)*tau*blend, dy=ty*dt+(this.vy-ty)*tau*blend;
    this.vx+=(tx-this.vx)*blend;
    this.vy+=(ty-this.vy)*blend;
    if (Math.hypot(this.vx,this.vy)<.002) this.vx=this.vy=0;

    const s=this.sheet;
    if (s) {
      const u=dx/this.spanX, v=dy/this.spanY;
      s.x+=u; s.y+=v;
      // Clip after every turn so shaking back can't retrieve spilled water.
      s.left=clamp(s.left+u); s.right=clamp(s.right+u);
      s.top=clamp(s.top+v); s.bottom=clamp(s.bottom+v);
      if (s.left>=s.right || s.top>=s.bottom) this.sheet=null;
    }
    const travel=Math.hypot(dx,dy);
    for (const d of this.drops) {
      // The smallest beads cling more tightly.
      const slip=.36+.8*clamp(d.size/.022);
      d.x+=dx*slip/this.spanX;
      d.y+=dy*slip/this.spanY;
      // Repeated shakes loosen even the drops that never reach an edge.
      d.life-=travel*slip;
    }
  }

  scatter(x,y,radius,count,now,run=false,ink=0) {
    const rand = this.rand;
    for(let i=0;i<count;i++) {
      const a = rand()*Math.PI*2, r = radius*Math.sqrt(rand());
      const u = x+r*Math.cos(a)/this.spanX, v = y+r*Math.sin(a)/this.spanY;
      if (u<0 || u>1 || v<0 || v>1) continue;
      const size = run ? .009+.019*rand() : .0025+.006*rand()**2;
      this.drops.push({x:u,y:v,size,ink,born:now,life:1.1+rand()*2.7,
        delay:.09+rand()*.56,drift:rand()-.5,speed:run ? .26+rand()*.74 : rand()**6*.09});
    }
  }

  coat(x,y,strength,now,ink=0,full=false) {
    const rand = this.rand;
    const reach=strength*(.8+.54*strength);
    this.sheet = {x,y,originX:x,originY:y,ink,reach,full,born:now,phase:rand()*20,left:0,right:1,top:0,bottom:1};
    // A few thicker rivulets keep running after the film has parted.
    const count=Math.round(26*this.spanX*this.spanY);
    for(let i=0;i<count;i++) {
      const u = rand(), v = rand();
      if (!full && Math.hypot((u-x)*this.spanX,(v-y)*this.spanY)>reach) continue;
      this.scatter(u,v,.035,1,now+.28+v*.53,true,ink);
      this.scatter(u,v,.13,5,now+.24+v*.47,false,ink);
    }
  }

  // Fill from the incoming side. Gravity opens the top first. Adjacent
  // columns empty at different rates, pooling along the scalloped lip.
  film(now) {
    const {width:w,height:h} = this;
    const {x,y,originX,originY,born,phase,full,reach} = this.sheet;
    const unit=Math.min(w,h), age=now-born;
    // Surfacing wets even the farthest corner. Local impacts keep their own radius.
    const start=.14*reach*unit;
    const end=full ? Math.hypot(w*Math.max(originX,1-originX),h*Math.max(originY,1-originY))+.12*unit : reach*unit;
    const {left,right,top:upper,bottom:lower}=this.sheet;
    const shift=(x-originX)*w;
    const radius=start+(end-start)*clamp(age*7);
    const t = Math.max(0,age-.12);
    // Vary the speed across the pane. Smooth, broad channels leave
    // rounded tongues of water between the faster runs.
    const {edge,bottom,normal} = this;
    // Drain in the same time on every screen, with equally deep scallops.
    const line=h*(-.17+t*(.38+1.46*t));
    for(let i=0;i<w;i++) {
      const dx=i-x*w;
      const span=radius*radius-dx*dx;
      if(span<=0) { edge[i]=bottom[i]=h*y; continue; }
      const dy=Math.sqrt(span);
      const s=(i-shift)/unit+phase;
      const channels=Math.sin(12*s)+.8*Math.sin(24*s+phase)+.36*Math.sin(46*s)+.09*Math.sin(83*s);
      const wave=Math.atan(channels)*unit;
      const high=h*upper-.05*unit+.03*wave;
      const low=h*lower+.05*unit+.03*wave;
      edge[i]=Math.max(h*y-dy,line+wave*t*t*.78,high);
      bottom[i]=Math.min(h*y+dy,low);
    }
    for(let i=0;i<w;i++) {
      const slope=.5*(edge[Math.min(w-1,i+1)]-edge[Math.max(0,i-1)]);
      normal[i]=1/Math.hypot(1,slope);
    }
    // Separate the horizontal and vertical phases of the ripples so
    // the inner loop needs no trigonometry, even on a fully wet frame.
    const scale=324/unit;
    for(let j=0;j<h;j++) {
      const a=j*scale*.054-t*13, b=j*scale*.153+t*4;
      this.ripples[4*j]=23*Math.sin(a);
      this.ripples[4*j+1]=23*Math.cos(a);
      this.ripples[4*j+2]=14*Math.sin(b);
      this.ripples[4*j+3]=14*Math.cos(b);
    }
    // This sheet is the first layer on the cleared glass. Write its
    // height and pigment directly. Only the beads need an overlap test.
    const {ripples,pixels}=this, bytes=this.texture.rgba, {ink}=this.sheet;
    const red=ink>>16, green=ink>>8;
    for(let i=0;i<w;i++) {
      const s=(i-shift)/unit+phase;
      const swell=2.2*Math.sin(32*s+t*9)+1.4*Math.sin(75*s-t*5);
      const c=Math.cos(swell), v=Math.sin(swell), c2=Math.cos(s*64), v2=Math.sin(s*64);
      const thick=115+37*Math.sin(17*s+t*5)+23*Math.cos(44*s-t*7);
      const top=edge[i], low=bottom[i], weight=normal[i];
      const side=(Math.min(i-left*w,right*w-i)+.05*unit)*scale;
      const stop=Math.min(h,low);
      for(let j=Math.max(0,Math.ceil(top));j<stop;j++) {
        const k=4*j;
        const ripple=c*ripples[k]+v*ripples[k+1]+c2*ripples[k+2]+v2*ripples[k+3];
        const d=Math.min(scale*Math.min((j-top)*weight,low-j),side+.35*ripples[k]+.18*ripples[k+2]);
        if (d<=0) continue;
        // Only the narrow lip fades in or carries extra thickness.
        const depth=d>=14 ? thick+ripple : (thick+ripple+93*(1-d/14))*Math.min(1,d/5);
        const index=i+j*w, at=index*4;
        bytes[at]=pixels[index]=Math.min(255,depth);
        if (ink) {
          bytes[at+1]=red;
          bytes[at+2]=green;
          bytes[at+3]=ink;
        }
      }
    }
  }

  // The thickest drop supplies refraction and pigment at an overlap.
  // Red holds the original height field. GBA hold the local ink.
  deposit(i,height,ink) {
    if (height<=this.pixels[i]) return;
    const bytes=this.texture.rgba, j=i*4;
    bytes[j]=this.pixels[i]=height;
    bytes[j+1]=ink>>16;
    bytes[j+2]=ink>>8;
    bytes[j+3]=ink;
  }

  bead(x,y,radius,volume,ink) {
    const {width:w,height:h} = this;
    const r=Math.max(1.2,radius*Math.min(w,h)), cx=x*w, cy=y*h;
    const lo=Math.max(0,Math.floor(cx-r)), hi=Math.min(w-1,Math.ceil(cx+r));
    for(let j=Math.max(0,Math.floor(cy-r));j<=Math.min(h-1,cy+r);j++) {
      const q=1-((j-cy)/r)**2;
      for(let i=lo;i<=hi;i++) {
        const cap=q-((i-cx)/r)**2;
        if (cap>0) {
          const k=i+j*w;
          this.deposit(k,volume*Math.sqrt(cap),ink);
        }
      }
    }
  }

  draw(now) {
    if(this.sheet && now-this.sheet.born>1.6) this.sheet=null;
    if(!this.sheet && !this.drops.length) return;
    // Same sampling density after rotation, within the existing texture budget.
    const unit=Math.min(384,Math.sqrt(576*384/(this.spanX*this.spanY)));
    const w=Math.round(unit*this.spanX), h=Math.round(unit*this.spanY);
    if(this.width!==w || this.height!==h) {
      this.width=w; this.height=h;
      this.pixels=new Uint8Array(w*h);
      this.texture={width:w,height:h,pixels:this.pixels,rgba:new Uint8Array(w*h*4)};
      this.edge=new Float32Array(w);
      this.normal=new Float32Array(w);
      this.bottom=new Float32Array(w);
      this.ripples=new Float32Array(4*h);
    } else { this.pixels.fill(0); this.texture.rgba.fill(0); }
    if(this.sheet) this.film(now);
    let kept=0;
    for(const d of this.drops) {
      const age=now-d.born;
      if (d.x<-.03 || d.x>1.03 || d.life<=0) continue;
      if (age<0) {
        if (d.y>=0 && d.y<=1) this.drops[kept++]=d;
        continue;
      }
      const t=Math.max(0,age-d.delay);
      const fall=d.speed*t*t/(.65+t);
      const y=d.y+fall/this.spanY, x=d.x+d.drift*(.05*fall+.017*Math.sin(23*fall))/this.spanX;
      if(age>d.life || y<-.03 || y>1.12) continue;
      this.drops[kept++]=d;
      const wet=clamp((d.life-age)*1.5)*clamp(age*18);
      const r=d.size*(.5+.5*wet);
      const vertical=Math.min(.126,fall,d.speed*.14);
      const tx=vertical*d.drift*.08+.018*this.vx, ty=vertical+.018*this.vy;
      const tail=Math.hypot(tx,ty);
      for(let k=1;k<=12 && tail>r;k++) {
        const f=k/12;
        this.bead(x-tx*f/this.spanX,y-ty*f/this.spanY,r*(.6-.38*f),wet*135*(1-f),d.ink);
      }
      this.bead(x,y,r,wet*(d.size>.009?220:155),d.ink);
    }
    this.drops.length=kept;
    if(this.sheet || kept) return this.texture;
  }

  frame(room,now,eye,camera,level,course,wave,particles) {
    const prev=this.eye;
    const cut=!room || this.room!==room || !prev || now<this.now || now-this.now>.5 ||
      Math.hypot(eye.x-prev.x,eye.y-prev.y,eye.z-prev.z)>5;
    // Small head bobs around the waterline must not keep re-wetting the glass.
    const under = eye.y<level+(cut ? 0 : this.under ? .02 : -.02);
    if (cut || under) {
      this.sheet=null;
      this.drops.length=0;
      this.lastWave=null;
      this.gaze=null;
      this.vx=this.vy=0;
    }
    const dt=now-this.now;
    this.room=room;
    this.eye={x:eye.x,y:eye.y,z:eye.z};
    this.now=now;
    const emerged=!cut && this.under && !under;
    this.under=under;
    if (!room || this.under) return;
    this.aspect=Math.max(1/16,Math.min(16,camera.sy/camera.sx));
    this.shake(camera,dt);
    if (emerged) {
      this.coat(.5,.65,1,now,this.dye?.pigment(course?.wash,eye.x,level,eye.z),true);
      this.lastWave=wave?.[2];
      this.flooded=true;
    } else if (wave && wave[0]<.35) {
      const a=course.wash.angle;
      const side=dot(camera.right,Math.sin(a),0,Math.cos(a));
      const ahead=dot(camera.forward,Math.sin(a),0,Math.cos(a));
      const x=.5+.48*side, y=.62-.29*dot(camera.up,Math.sin(a),0,Math.cos(a));
      const strength=wave[1]*clamp(1+ahead*.73);
      if(wave[2]!==this.lastWave) {
        this.lastWave=wave[2];
        this.flooded=false;
        this.scatter(x,y,.23+.33*strength,Math.ceil(260*strength),now);
      }
      // The leading mist and the body of the same breaker share an id.
      if (!this.flooded && strength>.49) {
        this.flooded=true;
        this.coat(x,y,Math.min(1,strength*1.52),now);
      }
    }
    if(!cut) for (const p of particles) {
      if(p.air || p.life<=0 || p.fromX==null) continue;
      const at=sprayContact(p,prev,eye,camera);
      if (!at) continue;
      p.life=0;
      const energy=clamp(p.size*14+.06*Math.hypot(p.vx,p.vy,p.vz));
      this.scatter(at[0],at[1],.045+.2*energy,Math.ceil(12+63*energy),now,false,p.ink);
    }
    return this.draw(now);
  }
}
