// Rax's version of the AC bubble voice by @mxsage and @jeffrey.
// van den Doel, Physically Based Models for Liquid Sounds (2005), eqs. 1–3.
// The thermal loss term is inverse radius to the 3/2 power. Keep the
// original instrument's longer decay for pieces that already play it.
const tau = 2 * Math.PI;
const unit = x => Math.max(0, Math.min(1, x));

export function bubbleImpulse(rate, mm, rise = 0, loss = 0) {
  const r = mm * .001;
  const damping = .13/r + .0072/(r*Math.sqrt(r));
  const gain = Math.exp(-(damping+loss)/rate);
  let phase = 0, step = 3/r/rate, amp = 1;
  const sweep = step * damping * rise / rate;
  const wave = new Float32Array(Math.ceil(7 * rate/(damping+loss)));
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
      return {span, births:span*(140+670*density), low:1.65, high:3.9+8*density,
        volume:.00105, density, rise:.07};
    }
    case 'wade':
      return {span, births:span*(115+435*power), low:1.6, high:4.5+4.1*depth,
        volume:.0021, density:0, rise:.12};
    case 'drops':
      return {span:.032, births:2+10*power, low:1.9, high:4+2.3*power,
        volume:.00088, density:0, rise:.12};
    case 'step':
      return {span:.11, births:6+30*power, low:1.4, high:4.5+2.6*depth,
        volume:.003, density:0, rise:.12};
    case 'stroke':
      return {span:.21, births:8+32*power, low:2.6, high:8.3,
        volume:.0024, density:0, rise:.1};
    case 'jump':
      return {span:.15, births:12+46*power, low:1.6, high:7.8,
        volume:.0036, density:0, rise:.14};
    case 'entry':
      return {span:.28, births:30+100*power, low:1.65, high:7+4*power,
        volume:.0042, density:power, rise:.09};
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

// Measured envelopes from sounds/water.mp3 (credits in sounds/CREDITS.md).
// Rows are seconds and RMS x 1000 in octaves centred on 110 Hz through
// 7 kHz. These control turbulent motion independently of ringing bubbles.
// In particular the bass of a plunge dies away before its spray lands.
const profiles = {
  step: [
    [0,    3, 4, 6,13,12, 6, 5],
    [.045,16,27,42,64,69,41,36],
    [.105, 6,10,21,49,68,37,43],
    [.18,  3, 4, 5,21,42,23,15],
    [.255, 2, 2, 3, 7, 9, 5, 4],
    [.37,  0, 0, 0, 0, 0, 0, 0],
  ],
  wade: [
    [0,    4, 5, 6,10,22,12, 6],
    [.035,14,25,18,36,116,81,15],
    [.105,10,18,20,23,26,29, 9],
    [.175, 9,10, 9,14,14,18, 6],
    [.26, 10,14,13,21,45,36,10],
    [.36,  9,11,13,31,31,26, 7],
    [.49,  0, 0, 0, 0, 0, 0, 0],
  ],
  stroke: [
    [0,    4, 2, 8,10,21,12, 2],
    [.065, 5, 5,31,39,39,52, 7],
    [.15,  6, 8,40,82,59,55, 9],
    [.3,   6, 5,20,45,30,39, 8],
    [.44,  6, 6,31,41,44,56,12],
    [.6,   0, 0, 0, 0, 0, 0, 0],
  ],
  jump: [
    [0,    2, 3, 8,15,14,15,10],
    [.09,  6,10,41,62,46,30,27],
    [.18,  4, 8,27,36,34,28,17],
    [.32,  2, 3, 6, 9, 8, 6, 3],
    [.54,  4, 4,13,21,16,16, 7],
    [.76,  0, 0, 0, 0, 0, 0, 0],
  ],
  entry: [
    [0,   20,21,13,16,15,17,26],
    [.08, 34,44,30,28,30,34,39],
    [.29, 25,30,25,22,22,21,21],
    [.52, 28,38,36,21,20,21,24],
    [.87,  5,11,16,21,26,31,34],
    [1.24, 2, 6,12,15,18,22,18],
    [1.8,  2, 3, 6, 7, 9, 9, 8],
    [2.16, 0, 0, 0, 0, 0, 0, 0],
  ],
};
// Keep the measured timing. Let displaced water carry the weight of
// each contact, especially the pull of an arm below the surface.
// [body through 440 Hz, spray from 880 Hz up]
const gains = {
  step:[.17,.045], wade:[.206,.05], stroke:[.123,.014],
  jump:[.205,.064], entry:[.198,.085],
};

// The same short, windowed grains feed every contact. A cascade of two
// bandpasses colours each grain. Spend more cycles on low frequencies,
// keep the fine droplets short, and normalize energy before mixing.
function octave(rate, band, random) {
  const w = tau * 110 * 2**band / rate;
  const alpha = Math.sin(w)/2, a = 2*Math.cos(w)/(1+alpha);
  const b = (1-alpha)/(1+alpha), c = alpha/(1+alpha);
  const n = Math.round(rate*Math.max(.01,.08/2**band));
  const grains = [];
  let x1=0,x2=0,y1=0,y2=0,z1=0,z2=0;
  for (let j=0;j<12;j++) {
    const grain = new Float32Array(n);
    let energy = 0;
    for (let i=0;i<n;i++) {
      const x = random()-.5;
      const y = c*(x-x2)+a*y1-b*y2;
      const z = c*(y-y2)+a*z1-b*z2;
      x2=x1; x1=x; y2=y1; y1=y; z2=z1; z1=z;
      grain[i] = z*Math.sin(Math.PI*i/n);
      energy += grain[i]*grain[i];
    }
    const scale = Math.sqrt(.5*n/Math.max(1e-12,energy));
    for (let i=0;i<n;i++) grain[i]*=scale;
    grains.push(grain);
  }
  return grains;
}

// 24 kHz retains the upper spray band and bounds synthesis work on
// high-rate audio devices. Web Audio resamples at the output.
export class WaterSynth extends BubbleBank {
  constructor(random = Math.random) {
    super(24000,random);
    this.bands = new Array(7);
    this.sheets = new Map();
    this.gulps = new Map();
    this.windows = [.06,.018].map(seconds=>{
      const n = 2*Math.round(seconds*this.rate/2);
      return Float32Array.from({length:n},(_,i)=>Math.sin(Math.PI*i/n));
    });
  }

  warm() {
    const jobs = Object.keys(profiles);
    const schedule = globalThis.requestIdleCallback || setTimeout;
    let b = 0;
    const next = () => {
      if (b<this.bands.length) {
        this.bands[b] ??= octave(this.rate,b,this.random);
        b++;
      } else if (jobs.length) this.sheet(jobs.shift());
      else return;
      schedule(next);
    };
    schedule(next);
  }

  // Build the low displacement and the finer breaking water separately.
  // Their relative timing and strength change on every strike.
  sheet(kind) {
    if (this.sheets.has(kind)) return this.sheets.get(kind);
    const profile = profiles[kind], length = Math.ceil(profile.at(-1)[0]*this.rate);
    const sheet = [new Float32Array(length),new Float32Array(length)];
    this.texture(profile,sheet[0],sheet[1],.7);
    // A displaced window can cross the onset mid-grain.
    const ramp = Math.round(this.rate*.003);
    for (const band of sheet) for (let i=0;i<ramp;i++) band[i]*=i/ramp;
    this.sheets.set(kind,sheet);
    return sheet;
  }

  texture(profile, body, spray, scatter) {
    const {random,rate} = this, length = body.length;
    const end = profile.at(-1)[0];
    for (let band=0;band<this.bands.length;band++) {
      const grains = this.bands[band] ??= octave(rate,band,random);
      const n = grains[0].length;
      const out = band<3 ? body : spray;
      let row = 0;
      for (let at=-Math.floor(n*random());at<length;) {
        const time = end*unit((at+n*.5)/length);
        while (row+2<profile.length && time>profile[row+1][0]) row++;
        const lo = profile[row], hi = profile[row+1];
        const u = (time-lo[0])/(hi[0]-lo[0]);
        const rms = lo[band+1]*(1-u)+hi[band+1]*u;
        const grain = grains[Math.floor(random()*grains.length)];
        const amp = .001*rms*(1+scatter*(2*random()-1));
        const last = Math.min(n,length-at);
        for (let i=Math.max(0,-at);i<last;i++) out[at+i]+=amp*grain[i];
        at+=Math.round(n*(.33+.34*random()));
      }
    }
  }

  // Overlap randomly displaced windows along the synthesized envelope.
  // The window squares sum to one. Avoid a resampling pass or a graph
  // of independent Web Audio nodes for each disturbance.
  scatter(out, kind, span, level, tilt) {
    const sheet = this.sheet(kind), random = this.random;
    const length = Math.min(out.length,Math.round(span*this.rate));
    for (let layer=0;layer<2;layer++) {
      const src = sheet[layer], window = this.windows[layer], n = window.length;
      const stretch = src.length/length;
      const gain = level*gains[kind][layer]*(1+(layer ? .55 : -.7)*tilt);
      for (let at=-n/2;at<length;at+=n/2) {
        const from = Math.round(at*stretch+(random()-.5)*n);
        const amp = gain*(.64+.68*random());
        const last = Math.min(n,length-at,src.length-from);
        for (let i=Math.max(0,-at,-from);i<last;i++) out[at+i]+=amp*window[i]*src[from+i];
      }
    }
  }

  // A pocket pinches off under the hand, then breaks into smaller ones.
  // The pitch rises as the pocket shrinks. Breakup damps it quickly so
  // even the largest bubbles make a short gulp instead of a held note.
  gulp(out, seconds, mm, gain) {
    const start = Math.round(seconds*this.rate);
    const radius = Math.round(mm*2)/2;
    let pulse = this.gulps.get(radius);
    if (!pulse) {
      pulse = bubbleImpulse(this.rate,radius,.65,23);
      this.gulps.set(radius,pulse);
    }
    const length = Math.min(pulse.length,out.length-start);
    for (let i=0;i<length;i++) out[start+i]+=pulse[i]*gain;
  }

  // The moving shin ('wade') is distinct from a planted foot in deep water.
  render(hit, allocate = mono) {
    const power = unit(hit.power);
    if (!(power>0)) return;
    const kind = hit.kind;
    if (kind==='wade' || !Object.hasOwn(profiles,kind)) return super.render(hit,allocate);
    const depth = hit.depth || 0;
    const wade = kind==='step' ? unit((depth-.1)/.22) : 0;
    const seconds = profiles[kind].at(-1)[0];
    const span = (seconds+(profiles.wade.at(-1)[0]-seconds)*wade)*(.76+.24*power+.12*this.random());
    const out = super.render(hit,n=>allocate(Math.max(n,Math.ceil(span*this.rate))));
    const tilt = .14*(power-.5)-.26*unit(depth/.65)+.18*(this.random()-.5);
    if (wade<1) this.scatter(out,kind,span,Math.sqrt(power*(1-wade)),tilt);
    if (wade>0) this.scatter(out,'wade',span,Math.sqrt(power*wade),tilt);
    const pocket = {stroke:.044,entry:.048,jump:.024,step:.024*wade}[kind];
    if (pocket>0) {
      const stroke = kind==='stroke';
      const gain = Math.sqrt(power)*pocket;
      const radius = (stroke ? 16 : kind==='entry' ? 20 : 12) * (.84+.25*this.random()+.1*power);
      const first = .012+.022*this.random();
      this.gulp(out,first,radius,gain);
      this.gulp(out,first+.014+.018*this.random(),radius*.68,gain*.46);
      if (stroke || kind==='entry') {
        const second = first+.136+.065*this.random();
        this.gulp(out,second,radius*(.71+.18*this.random()),gain*(.58+.27*this.random()));
        this.gulp(out,second+.021,radius*.55,gain*.28);
      }
    }
    const fade = Math.round(this.rate*.012);
    for (let i=0;i<fade;i++) out[out.length-1-i]*=i/fade;
    return out;
  }

  // Generate seamless, reusable turbulence. The live filters, playback
  // speed, source positions and flow envelope continue to move over it.
  bed(kind, allocate = mono) {
    const bands = kind==='drain' ? [38,20,28,16,8,6,11] : [29,40,38,26,15,7,3];
    const out = allocate(this.rate*2);
    const seam = this.rate*.1;
    const raw = new Float32Array(out.length+seam);
    this.texture([[0,...bands],[1,...bands]],raw,raw,.5);
    out.set(raw.subarray(0,out.length));
    for (let i=0;i<seam;i++) {
      const phase = Math.PI*.5*i/seam;
      out[i] = raw[i]*Math.sin(phase)+raw[out.length+i]*Math.cos(phase);
    }
    return out;
  }
}

// A short strike on the grate, with two faster-decaying inharmonic partials.
export function drainBell(rate = 24000) {
  return Float32Array.from({ length: Math.floor(rate*1.3) }, (_, i) => {
    const t = i/rate, phase = tau*880*t;
    return Math.min(1, t*500)*(.58*Math.sin(phase)*Math.exp(-5*t)
      + .23*Math.sin(phase*2.71)*Math.exp(-9*t) + .12*Math.sin(phase*4.17)*Math.exp(-16*t));
  });
}

// The pool clock's own small speaker: a piezo square with a thin body, one
// beep a second. Every fifth second is higher, the last five are doubled,
// and the last second of all is tripled, so the count is heard without looking.
export function clockBeep(left, rate = 24000) {
  const last = left <= 5, hz = last ? 1760 : left % 5 === 0 ? 1568 : 1175;
  const count = left <= 1 ? 3 : last ? 2 : 1, each = last ? .055 : .075, gap = .105;
  const out = new Float32Array(Math.floor(rate*((count-1)*gap+each+.03)));
  for (let n=0; n<count; n++) {
    const start = Math.floor(n*gap*rate);
    for (let i=0; start+i<out.length; i++) {
      const t = i/rate, phase = tau*hz*t;
      // Three odd partials make the square. The cone rings on a little after the drive stops.
      const body = Math.sin(phase)+.31*Math.sin(3*phase)+.16*Math.sin(5*phase);
      const drive = Math.min(1,t*900)*(t<each ? 1 : Math.exp(-(t-each)*170));
      if (t>each+.03) break;
      out[start+i] += .56*body*drive;
    }
  }
  return out;
}

// Play one short generated sound through `output`, then let go of its nodes.
export function strike(audio, output, gain, samples, ended) {
  const source = audio.createBufferSource(), volume = audio.createGain();
  source.buffer = audio.createBuffer(1, samples.length, 24000);
  source.buffer.getChannelData(0).set(samples);
  volume.gain.value = gain;
  source.connect(volume).connect(output);
  source.onended = () => { source.disconnect(); volume.disconnect(); ended?.(); };
  source.start();
}
export const ringDrain = (audio, output, gain, ended) => strike(audio, output, gain, drainBell(), ended);
