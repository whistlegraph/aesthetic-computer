// One instanced quad per luminous filament, shaft, glint or dust mote.
// Bounds live in the flat camera's tangent plane. Both resolutions of
// the lens can use the same stream before the lens bends the picture.
export const LIGHT_FLOATS=16;
const limit=1536;
const filament=0, shaft=1, flare=2, mote=3, lamp=4, blob=5;

// Same roll, pitch, yaw order as Projector.draw, in deck metres.
export function lightTransform(x,y,z,yaw=0,pitch=0,scale=1,roll=0) {
  const cr=Math.cos(roll),sr=Math.sin(roll),cp=Math.cos(pitch),sp=Math.sin(pitch);
  const cy=Math.cos(yaw),sy=Math.sin(yaw);
  return ([u,v,w])=>{
    const side=u*cr-v*sr, height=u*sr+v*cr, front=w*cp+height*sp;
    return [x+scale*(side*cy+front*sy),y+scale*(height*cp-w*sp),z+scale*(front*cy-side*sy)];
  };
}

export class LightVolumes {
  count=0;
  begin(camera,time,still,quality) {
    this.count=0;
    this.camera=camera;
    this.time=still ? 0 : time;
    this.still=still;
    this.quality=quality;
    this.width=(1+Math.abs(camera.shiftX || 0))/(camera.sx*(camera.stretch || 1));
    this.height=(1+Math.abs(camera.shiftY || 0))/(camera.sy*(camera.stretch || 1));
    return this;
  }

  // Bound the end spheres separately, including the case where the eye
  // enters a beam. Clamp to the visible picture before the detail zoom.
  emit(kind,a,b,r,s,color,power) {
    if (this.count>=limit || power<.002) return;
    const {eye,right,up,forward}=this.camera;
    const x=a[0]-eye.x,y=a[1]-eye.y,z=a[2]-eye.z;
    const u=b[0]-eye.x,v=b[1]-eye.y,w=b[2]-eye.z;
    const az=x*forward[0]+y*forward[1]+z*forward[2];
    const bz=u*forward[0]+v*forward[1]+w*forward[2];
    if (Math.max(az+r,bz+s)<.08) return;
    const ax=x*right[0]+y*right[1]+z*right[2], ay=x*up[0]+y*up[1]+z*up[2];
    const bx=u*right[0]+v*right[1]+w*right[2], by=u*up[0]+v*up[1]+w*up[2];
    const eyes=this.camera.eyeBounds;
    const offset=eyes ? eyes.gap/Math.max(.05,Math.min(az-r,bz-s))+eyes.turn : 0;
    const far=Math.max(az+r,bz+s);
    if (Math.min(ax-r,bx-s)>far*(this.width+offset) || Math.max(ax+r,bx+s)<-far*(this.width+offset) ||
        Math.min(ay-r,by-s)>far*(this.height+offset) || Math.max(ay+r,by+s)<-far*(this.height+offset)) return;
    const dx=Math.max(.01,az),dy=Math.max(.01,bz);
    const ea=r/Math.max(.01,az-r),eb=s/Math.max(.01,bz-s);
    const ra=(1+Math.abs(ax/dx))*ea,rb=(1+Math.abs(bx/dy))*eb;
    const sa=(1+Math.abs(ay/dx))*ea,sb=(1+Math.abs(by/dy))*eb;
    const left=Math.max(-this.width,Math.min(ax/dx-ra,bx/dy-rb)-offset);
    const rightEdge=Math.min(this.width,Math.max(ax/dx+ra,bx/dy+rb)+offset);
    const bottom=Math.max(-this.height,Math.min(ay/dx-sa,by/dy-sb)-offset);
    const top=Math.min(this.height,Math.max(ay/dx+sa,by/dy+sb)+offset);
    if (rightEdge<=left || top<=bottom) return;
    const d=this.data ??= new Float32Array(limit*LIGHT_FLOATS);
    let i=this.count++*LIGHT_FLOATS;
    d[i++]=left; d[i++]=bottom; d[i++]=rightEdge; d[i++]=top;
    d[i++]=ax; d[i++]=ay; d[i++]=az; d[i++]=r;
    d[i++]=bx; d[i++]=by; d[i++]=bz; d[i++]=s;
    d[i++]=color[0]*power; d[i++]=color[1]*power; d[i++]=color[2]*power; d[i]=kind;
    return true;
  }

  point(at,r,color,power) {
    this.emit(lamp,at,at,r,r,color,power);
  }
  blob(at,r,color,power) {
    this.emit(blob,at,at,r,r,color,power);
  }
  line(a,b,r,color,power) {
    this.emit(filament,a,b,r,r,color,power);
  }
  glint(at,r,color,power) {
    this.emit(flare,at,at,r,r,color,power);
  }
  beam(a,b,r,s,color,power,seed) {
    if (!this.emit(shaft,a,b,r,s,color,power)) return;
    if (this.still || this.quality>=2) return;
    // Deterministic drift in deck metres, with a soft entrance and exit.
    // A paused clock freezes the motes even if the camera moves.
    for (let j=0;j<15;j++) {
      const k=seed*47+j, t=(k*.618034+this.time*(.085+.012*(j%5)))%1;
      const angle=k*2.39996+.55*Math.sin(k+this.time*.65);
      const d=(r+(s-r)*t)*(.25+.48*((k*.75488)%1));
      const at=[a[0]+(b[0]-a[0])*t+Math.cos(angle)*d,a[1]+(b[1]-a[1])*t,
        a[2]+(b[2]-a[2])*t+Math.sin(angle)*d];
      const size=.035+.021*(1+Math.cos(k));
      this.emit(mote,at,at,size,size,color,power*(.9+1.75*Math.sin(k+this.time*1.6)**4)*Math.sin(Math.PI*t));
    }
  }
}
