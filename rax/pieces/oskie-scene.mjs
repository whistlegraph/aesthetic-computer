// The engine sends clipped, projected, flat-colour faces. At stone size we
// can depth-test them directly in the worker, without a GPU readback competing
// with the room. The host downsamples this layer 2:1 for four samples per pixel.
// Serialized into the opaque worker. Keep the function self-contained.
export function createPanelScene(surface) {
  const {width,height} = surface;
  const ctx = surface.getContext('2d',{willReadFrequently:true});
  const image = ctx.createImageData(width,height);
  const pixels = new Uint32Array(image.data.buffer);
  const depth = new Float32Array(width*height);
  const rgba = new Uint8ClampedArray(4), ink = new Uint32Array(rgba.buffer);
  // Same normalized depth and less-or-equal test as scene3d-webgl.mjs.
  const clip = z => Math.max(0, Math.min(1, (z+1.5)/3));
  let sx, sy, samples = 0;
  return {
    backend:'Panel',
    setLogicalSize(w,h) { sx=width/w; sy=height/h; },
    beginFrame() { samples=0; depth.fill(1); pixels.fill(0); },
    triangle3d(ax,ay,az,bx,by,bz,cx,cy,cz,r=255,g=255,b=255) {
      // Sort by Y. The long edge runs from A to C. Switch the opposing
      // edge at B, taking top and left edges but excluding bottom and right.
      if (ay>by) { [ax,bx]=[bx,ax]; [ay,by]=[by,ay]; [az,bz]=[bz,az]; }
      if (by>cy) { [bx,cx]=[cx,bx]; [by,cy]=[cy,by]; [bz,cz]=[cz,bz]; }
      if (ay>by) { [ax,bx]=[bx,ax]; [ay,by]=[by,ay]; [az,bz]=[bz,az]; }
      ay*=sy; by*=sy; cy*=sy;
      const top=Math.max(0,Math.ceil(ay-.5)), bottom=Math.min(height,Math.ceil(cy-.5));
      if (!(top<bottom)) return;
      ax*=sx; bx*=sx; cx*=sx;
      const abX=bx-ax, abY=by-ay, acX=cx-ax, acY=cy-ay;
      const area=abX*acY-acX*abY;
      if (!area) return;
      az=clip(az); bz=clip(bz); cz=clip(cz);
      const dzdx=((bz-az)*acY-(cz-az)*abY)/area;
      const dzdy=((cz-az)*abX-(bz-az)*acX)/area;
      rgba[0]=r; rgba[1]=g; rgba[2]=b; rgba[3]=255;
      const colour=ink[0], edge=acX/acY, upper=abX/abY, lower=(cx-bx)/(cy-by);
      for (let y=top;y<bottom;y++) {
        const dy=y+.5-ay;
        const a=ax+dy*edge, b=dy<abY ? ax+dy*upper : bx+(dy-abY)*lower;
        const left=Math.max(0,Math.ceil(Math.min(a,b)-.5));
        const right=Math.min(width,Math.ceil(Math.max(a,b)-.5));
        if (!(left<right)) continue;
        samples+=right-left;
        let z=az+dzdx*(left+.5-ax)+dzdy*dy;
        const end=y*width+right;
        for (let i=y*width+left;i<end;i++,z+=dzdx) {
          const d=Math.fround(z);
          if (d<=depth[i]) { depth[i]=d; pixels[i]=colour; }
        }
      }
    },
    get heavy() { return samples>width*height*4; },
    present() { ctx.putImageData(image,0,0); },
    destroy() {},
  };
}
