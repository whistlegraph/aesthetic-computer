// The pool radio plays these local KidLisp scores from its own audio.
export const radioScores = {
  ac: `black
(zoom (+ 1.058 (* amp 0.13) (* kick 0.04)))
(spin (+ 1.6 (* 2 highMid)))
(ink 7 14 41 17)
(box 0 0 w h)
(ink 88 61 236)
(circle w/2 h/2 (+ 9 (* 22 bass)) 0)
(ink 25 252 224)
(circle (+ w/2 (* 4 (sin (* frame 0.13)))) h/2 (+ 8 (* 46 leftAmp)) 0)
(ink 255 72 106)
(circle (- w/2 (* 4 (sin (* frame 0.13)))) h/2 (+ 8 (* 46 rightAmp)) 0)
(ink 3 17 42)
(circle w/2 h/2 (+ 5 (* amp 25)) 1)
(ink 253 186 81)
(circle w/2 h/2 (+ 2 (* amp 17) (* kick 3)) 1)
(ink 255 255 232)
(repeat 4 i
  (circle (+ w/2 (* (+ 13 (* 55 treble)) (cos (+ (* frame 0.067) (* i 1.5708)))))
          (+ h/2 (* (+ 13 (* 55 treble)) (sin (+ (* frame 0.067) (* i 1.5708)))))
          (+ 0.6 (* 3 presence)) 1))`,

  // Stereo variation on @jeffrey's $2rv, https://aesthetic.computer/$2rv
  // Start with wider strokes to fill the glass during the fade.
  kpbj: `black
(def stripe 2)
(now stripe (max 2 (- 16 frame)))
(scroll stripe 0)
(ink 7 14 38)
(box w/2 0 stripe h)
(ink 23 53 111)
(box w/2 (- h/2 (* h 0.48 bass)) stripe (* h 0.96 bass))
(ink 117 77 224)
(box w/2 (- h/2 (* h 0.48 mid)) stripe (* h 0.96 mid))
(ink 255 74 122)
(box w/2 (- h/2 (* h 0.9 rightAmp)) stripe (* h 0.9 rightAmp))
(ink 61 236 213)
(box w/2 h/2 stripe (* h 0.9 leftAmp))
(ink 255 207 105)
(box w/2 (- h/2 (* h 0.23 treble)) stripe (+ 1 (* h 0.46 treble)))
(ink 239 255 242)
(box w/2 (- h/2 (* h 0.17 amp)) stripe (+ 1 (* h 0.34 amp)))
(box w/2 (- h/2 (* h 0.48 bass)) stripe 1)
(box w/2 (+ h/2 (* h 0.48 bass)) stripe 1)`,

  r8dio: `black
(zoom (+ 1.037 (* amp 0.125)))
(spin (+ 1.8 (* 2 mid)))
(ink 17 6 35 13)
(box 0 0 w h)
(ink 247 65 120)
(repeat 6 i
  (circle (+ w/2 (* (+ 5 (* bass 13)) (cos (+ (* frame 0.02) (* i 1.0472)))))
          (+ h/2 (* (+ 5 (* bass 13)) (sin (+ (* frame 0.02) (* i 1.0472)))))
          (+ 3 (* amp 23)) 0))
(ink 255 166 76)
(repeat 6 i
  (circle (+ w/2 (* (+ 5 (* amp 16)) (cos (+ (* frame 0.02) (* i 1.0472)))))
          (+ h/2 (* (+ 5 (* amp 16)) (sin (+ (* frame 0.02) (* i 1.0472)))))
          (+ 1 (* treble 7)) 1))
(ink 38 12 54)
(circle w/2 h/2 (+ 5 (* amp 12)) 1)
(ink 255 239 127)
(circle w/2 h/2 (+ 2 (* amp 10) (* beat 2)) 1)`,
};

const idleMs = 8000, fadeMs = 1000, quietMs = 2500;
const preference = 'rax:pool-visualizer';

function preferred() {
  try {
    const saved = localStorage.getItem(preference);
    if (saved !== null) return saved === 'on';
  } catch {}
  return !globalThis.matchMedia?.('(prefers-reduced-motion: reduce)').matches;
}

// KidLisp Lab's jukebox scale, from the receiver after the volume control.
// The little scope's display trace is auto-gained. Use its raw L/R samples.
function rms(samples, count = samples.length) {
  let energy = 0;
  for (let i=0; i<count; i++) energy += samples[i]*samples[i];
  return count ? Math.sqrt(energy/count) : 0;
}

export function radioAnalyzer(meter) {
  const bins = new Uint8Array(meter.frequencyBinCount);
  const hz = meter.context.sampleRate/meter.fftSize;
  const bassEnd = Math.min(bins.length, Math.floor(250/hz));
  const band = (low, high) => {
    const start = Math.floor(low/hz), end = Math.min(bins.length-1, Math.floor(high/hz));
    let sum = 0;
    for (let i=start; i<=end; i++) sum += bins[i];
    return end < start ? 0 : sum/((end-start+1)*255);
  };
  const history = [];
  let lastBeat = -Infinity;
  return (scope, now) => {
    const leftAmp = scope ? Math.min(1,1.5*rms(scope.samples[0])) : 0;
    const rightAmp = scope ? Math.min(1,1.5*rms(scope.samples[1])) : 0;
    if (leftAmp || rightAmp) meter.getByteFrequencyData(bins);
    else bins.fill(0);
    // As in Lab, expose mean band levels and detect kicks from bass RMS.
    const energy = rms(bins,bassEnd)/255;
    history.push(energy);
    if (history.length > 10) history.shift();
    const mean = history.reduce((a,b)=>a+b,0)/history.length;
    const kick = +(history.length === 10 && energy > mean*1.12 && now-lastBeat > 60);
    if (kick) lastBeat = now;
    return { amp:(leftAmp+rightAmp)/2, leftAmp, rightAmp, beat:kick, kick,
      bass:band(20,250), mid:band(250,2000), treble:band(2000,20000), highMid:band(1000,4000), presence:band(2500,5000) };
  };
}

async function loadScreen(source, screen) {
  const { createKidLispScreen } = await import('./ac/lib/kidlisp-screen.mjs');
  const width = 96, height = Math.round(width * screen.height / screen.width);
  return createKidLispScreen(source, {width, height, logical:width});
}

// Stepped by the panel. No timer, second stream or audio connection.
export function radioVisualizer({loadVisualizer = loadScreen, lastInput} = {}) {
  let enabled = preferred(), meter = null, tuned, run = null, due = 0;
  let x = -1, y = -1;
  return {
    get enabled() { return enabled; },
    get active() { return run?.start != null; },
    toggle(now) {
      enabled = !enabled;
      try { localStorage.setItem(preference, enabled ? 'on' : 'off'); } catch {}
      due = now; // Turning it back on previews the score immediately.
    },
    interact(e, now) {
      // The aim can trail a gesture by a frame. Ignore later camera drift,
      // but always accept a press, even at the very same pixel.
      if (e.is('move')) {
        if (e.x < 0 || e.y < 0) { x = y = -1; return false; }
        if (lastInput && now-lastInput() > 250) return false;
        if (x >= 0 && Math.abs(e.x-x) <= 1 && Math.abs(e.y-y) <= 1) return false;
      }
      x = e.x; y = e.y;
      due = now + idleMs;
      // A press that wakes the screen must never reach a hidden station.
      return this.active;
    },
    paint({screen, paste, pen}, station, signal, now) {
      const receiver = signal?.radioMeter ?? null;
      if (receiver !== meter || station !== tuned) {
        meter = receiver;
        tuned = station;
        due = now + idleMs;
        run = null;
      }
      // An MP3 queue can briefly empty between chunks. A stopped or muted
      // receiver loses its meter immediately, even in the middle of a fade.
      if (!enabled || !meter || pen.down || now < due ||
          (!signal.radioWave && (!run || now-run.lastSound > quietMs))) {
        run = null;
        return false;
      }
      if (!run) {
        const pending = run = { analyze:radioAnalyzer(meter), lastSound:now };
        loadVisualizer(radioScores[station] || radioScores.ac, screen).then(program => {
          if (run === pending) run.program = program;
        }).catch(error => {
          // Leave the dial available. Try again after the next interaction.
          if (run === pending) console.warn('Pool visualizer failed to load', error);
        });
        return false;
      }
      if (signal.radioWave) run.lastSound = now;
      if (!run.program) return false;
      const {width, height, pixels} = screen;
      try {
        run.program.sim(run.analyze(signal.radioWave, now));
        run.program.step();
      } catch (error) {
        console.warn('Pool visualizer stopped', error);
        run.program = run.from = run.start = null;
        return false;
      }
      if (run.start == null) {
        run.start = now;
        run.from = pixels.slice();
      }
      const mix = Math.min(1, (now-run.start)/fadeMs);
      paste(run.program, 0, 0, {width,height});
      if (mix < 1) {
        for (let i=0; i<pixels.length; i++) pixels[i] = run.from[i]*(1-mix) + pixels[i]*mix;
      } else run.from = null;
      return true;
    },
  };
}
