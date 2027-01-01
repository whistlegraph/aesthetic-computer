import { WALK } from './bowl-walk.mjs';

// Half-metre cells, stepped at 30 Hz like the water mesh. The speed of
// shallow waves is sqrt(g * depth). Displace the middle of a contact
// down and its neighbours up, so one splash never adds water.
const half = Math.ceil(2*WALK.inner)+2, width = 2*half+1;
export class Wake {
  height = new Float32Array(width*width);
  previous = new Float32Array(width*width);
  elapsed = 0;

  push(x,z,power) {
    const i = Math.round(2*x)+half + width*(Math.round(2*z)+half);
    for (const h of [this.height,this.previous]) {
      const dy = .22*power;
      h[i] -= dy;
      h[i-1] += dy/4;
      h[i+1] += dy/4;
      h[i-width] += dy/4;
      h[i+width] += dy/4;
    }
    this.life = 2;
  }

  step(dt,depth) {
    this.life -= dt;
    this.elapsed += dt;
    const k = 9.81*depth*(2/30)**2;
    while (this.elapsed>=1/30) {
      this.elapsed -= 1/30;
      const h = this.height, next = this.previous;
      for (let j=width;j<width*(width-1);j+=width) {
        for (let i=j+1;i<j+width-1;i++) {
          const lap = h[i-1]+h[i+1]+h[i-width]+h[i+width]-4*h[i];
          next[i] = h[i]+.885*(h[i]-next[i])+k*lap;
        }
      }
      this.previous = h;
      this.height = next;
    }
  }

  sample(x,z) {
    const u = 2*x+half, v = 2*z+half;
    const i = Math.floor(u), j = Math.floor(v);
    if (i<0 || j<0 || i>=width-1 || j>=width-1) return 0;
    const a = u-i, b = v-j, k = i+width*j, h = this.height;
    return (1-b)*((1-a)*h[k]+a*h[k+1])+b*((1-a)*h[k+width]+a*h[k+width+1]);
  }
}
