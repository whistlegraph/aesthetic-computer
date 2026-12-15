// Rax's version of the AC bubble voice by @mxsage and @jeffrey.
// van den Doel, Physically Based Models for Liquid Sounds (2005), eqs. 1–3.
// The thermal loss term is inverse radius to the 3/2 power. Keep the
// original instrument's longer decay for pieces that already play it.
const tau = 2 * Math.PI;
const unit = x => Math.max(0, Math.min(1, x));

export function bubbleImpulse(rate, mm, rise = 0) {
  const r = mm * .001;
  const damping = .13/r + .0072/(r*Math.sqrt(r));
  const gain = Math.exp(-damping/rate);
  let phase = 0, step = 3/r/rate, amp = 1;
  const sweep = step * damping * rise / rate;
  const wave = new Float32Array(Math.ceil(7 * rate/damping));
  for (let i=0;i<wave.length;i++) {
    wave[i] = Math.min(1,phase) * amp * Math.sin(tau*phase);
    phase += step;
    step += sweep;
    amp *= gain;
  }
  return wave;
}

// A cloud also moves as a whole. Approximate that mode with a broad,
// short resonance excited by the same births, lower in denser water.
// This avoids solving a coupled oscillator system for every air pocket.
export function cloudFrequency(density) {
  return 255 / Math.sqrt(1 + 8*unit(density));
}

function addCloud(wave, pulses, rate, density, random) {
  const hz = cloudFrequency(density) * (.93+.14*random());
  const decay = Math.exp(-hz*1.22/rate);
  const a = 2*decay*Math.cos(tau*hz/rate), b = decay*decay;
  const drive = .48 * density * Math.sin(tau*hz/rate);
  let y = 0, prev = 0;
  for (let i=0;i<pulses.length;i++) {
    const next = a*y - b*prev + drive*pulses[i];
    prev = y;
    y = next;
    wave[i] += y;
  }
}

const mono = size => new Float32Array(size);

// A rendered bead represents many smaller air pockets. Use its energy,
// not its drawn diameter, to choose the acoustic radii (millimetres).
function cloud(hit, power) {
  const depth = unit((hit.depth || 0)/.6);
  const span = Math.max(.015,Math.min(.12,hit.duration || .06));
  switch (hit.kind) {
    case 'drain': {
      const density = unit(hit.density || 0);
      return {span, births:span*(140+670*density), low:.85, high:3.6+6*density,
        volume:.00105, density, rise:.07};
    }
    case 'wade':
      return {span, births:span*(160+780*power), low:.48, high:2.3+3.3*depth,
        volume:.003, density:0, rise:.16};
    case 'drops':
      return {span:.032, births:2+22*power, low:.42, high:1.7+1.8*power,
        volume:.0024, density:0, rise:.24};
    case 'step':
      return {span:.11, births:8+42*power, low:.5, high:2.5+2.8*depth,
        volume:.0038, density:0, rise:.18};
    case 'stroke':
      return {span:.21, births:18+90*power, low:.62, high:5.6,
        volume:.004, density:0, rise:.12};
    case 'jump':
      return {span:.15, births:20+66*power, low:.53, high:4.9,
        volume:.0047, density:0, rise:.2};
    case 'entry':
      return {span:.28, births:45+180*power, low:.7, high:5+4*power,
        volume:.0052, density:power, rise:.09};
  }
}

// Combine arrivals into one spatial source per disturbance. Reuse impulse
// responses on a logarithmic radius grid, including a few rising variants.
export class BubbleBank {
  constructor(rate, random = Math.random) {
    this.rate = rate;
    this.random = random;
    this.waves = new Map();
  }

  render(hit, allocate = mono) {
    const power = unit(hit.power);
    if (!(power>0)) return;
    const shape = cloud(hit,power);
    if (!shape) return;
    const {rate,random} = this;
    const {span,births,low,high,volume,density,rise} = shape;
    const count = Math.max(1,Math.floor(births + random()));
    // Smaller bubbles are more common. A large bubble contributes more
    // energy, without individually normalizing each tiny high ping.
    const floor = Math.max(low, 8000/rate);
    const sustained = hit.kind==='wade' || hit.kind==='drain';
    // Reference energy of a single damped pulse at the mix level.
    const gain = volume * Math.sqrt(power * span / (count*.0005));
    // Leave room for the longest decay in this radius band.
    const samples = allocate(Math.ceil(rate*(span+.032*high+.055)));
    const pulses = density>0 ? new Float32Array(Math.ceil(rate*(span+.08))) : null;
    for (let n=0;n<count;n++) {
      const radius = floor * (high/floor)**(random()**1.55);
      const bin = Math.round(24*Math.log2(radius));
      const mm = 2**(bin/24);
      const chirp = random()<rise ? 1+Math.floor(3*random()) : 0;
      const key = bin*4 + chirp;
      let wave = this.waves.get(key);
      if (!wave) {
        wave = bubbleImpulse(rate,mm,chirp*.012);
        this.waves.set(key,wave);
      }
      const at = Math.floor(rate*span*(sustained ? random() : random()**1.7));
      const amp = gain * (.3+random()) * (mm/high)**.8;
      if (pulses) pulses[at] += random()<.5 ? amp : -amp;
      for (let i=0;i<wave.length;i++) samples[at+i] += amp*wave[i];
    }
    if (pulses) addCloud(samples,pulses,rate,density,random);
    return samples;
  }
}
