// Moonbell, 26.12.15.10.22
// A jellyfish swims in four-beat breaths.

const moonbell = `
(def tide 0)
(now tide (* 0.00314159265 (% (clock) 32000)))
(def pulse 0)
(now pulse (cos tide))
(def unit 0)
(now unit (/ (min w h) 100))
(def cx 0)
(now cx (+ w/2 (* unit 8 (sin (* tide 0.125)))))
(def cy 0)
(now cy (+ h/2 (* unit (+ -9 (* -3 (sin tide)) (* 2 (cos (* tide 0.25)))))))
(def rad 0)
(now rad (* unit (- 24 (* 2 pulse))))

(wipe 6 9 38)
(repeat 24 i
  (ink (+ 6 (* i 0.3)) (+ 9 (* i 2)) (+ 38 (* i 3)))
  (box 0 (* h (/ i 24)) w (+ 1 (/ h 24)) "fill"))

(repeat 48 i
  (def bx (+ (* w (% (* 0.618034 i) 1)) (* unit 2 (sin (+ i (* tide 0.5))))))
  (def by (* h (- 1 (% (+ (* 0.347 i) (/ (* tide (+ 1 (% i 3))) 100.530965)) 1))))
  (ink 62 134 174)
  (circle bx by (* unit 0.36) "fill")
  (if (= (% i 5) 0)
    (ink 95 196 217)
    (circle bx by (* unit 1.25) "fill")
    (ink 11 36 79)
    (circle bx by (* unit 0.91) "fill")
    (ink 177 246 255)
    (circle (- bx (* unit 0.52)) (- by (* unit 0.52)) (* unit 0.34) "fill")))

; Long threads, then the thicker inner ribbons.
(repeat 9 i
  (def side (- i 4))
  (def root (+ cx (* rad 0.204 side)))
  (def wave (+ tide (* side 0.71)))
  (def span (* unit (+ 42 (* -1 side side) (* 3 (cos wave)))))
  (def sway (* unit 3.4))
  (def tip (+ root (* sway (sin (- wave 5))) (* unit side 0.7)))
  (def ribbon (* unit (+ 1.1 (* 2.6 (% i 2)))))
  (def ax (+ root (* sway (sin wave))))
  (def mx (+ root (* sway (sin (- wave 1.7)))))
  (def zx (+ root (* sway (sin (- wave 3.4)))))
  (def ay (+ cy (* span 0.22)))
  (def my (+ cy (* span 0.48)))
  (def zy (+ cy (* span 0.74)))
  (def ty (+ cy span))
  (ink 94 222 239)
  (if (% i 2) (ink 242 120 202))
  (mark root cy ribbon ax (+ ay 1) ribbon mx (+ my 1) (* ribbon 0.85)
        zx (+ zy 1) (* ribbon 0.62) tip ty 1)
  (mark root cy ribbon ax ay ribbon mx my (* ribbon 0.85) zx zy (* ribbon 0.62) tip ty 1)
  (if (% i 2)
    (ink 255 173 189)
    (mark root cy unit ax ay unit mx my unit zx zy 1 tip ty 1))
  (ink 255 234 176)
  (circle tip (+ cy span) (* unit 0.95) "fill"))

; Scalloped hem and dome.
(repeat 7 i
  (def lip (+ cx (* rad (- i 3) 0.28)))
  (ink 255 182 156)
  (circle lip cy (* rad 0.165) "fill")
  (ink 218 77 167)
  (circle lip (- cy unit) (* rad 0.155) "fill"))
(mask 0 0 w cy)
(ink 255 224 169)
(circle cx cy rad "fill")
(ink 255 146 163)
(circle cx cy (- rad unit) "fill")
(ink 249 100 159)
(circle cx (+ cy (* unit 4)) (* rad 0.98) "fill")
(ink 232 77 158)
(circle cx (+ cy (* unit 10)) rad "fill")
(unmask)

(ink 255 245 209)
(mark (- cx (* rad 0.73)) (- cy (* rad 0.47)) unit
      (- cx (* rad 0.56)) (- cy (* rad 0.66)) (* unit 2.6)
      (- cx (* rad 0.32)) (- cy (* rad 0.79)) unit)
(circle (- cx (* rad 0.18)) (- cy (* rad 0.83)) unit "fill")
(ink 255 192 165)
(circle (+ cx (* rad 0.48)) (- cy (* rad 0.63)) (* unit 1.35) "fill")
(circle (+ cx (* rad 0.62)) (- cy (* rad 0.52)) (* unit 0.8) "fill")
(circle (+ cx (* rad 0.32)) (- cy (* rad 0.67)) (* unit 0.6) "fill")

(def eye 0)
(now eye (- cy (* rad 0.33)))
(repeat 2 i
  (def sign (- (* i 2) 1))
  (def ex (+ cx (* sign rad 0.36)))
  (ink 255 166 153)
  (circle (+ ex (* sign unit 3)) (+ eye (* unit 2)) (* unit 2.25) "fill")
  (ink 37 14 64)
  (def blink (cos (* tide 0.25)))
  (if (> blink 0.997)
    (mark (- ex (* unit 1.6)) eye unit ex (+ eye unit) unit (+ ex (* unit 1.6)) eye unit))
  (if (not (> blink 0.997))
    (circle ex eye (* unit 1.9) "fill")
    (ink 255 252 210)
    (circle (- ex (* unit 0.6)) (- eye (* unit 0.6)) (* unit 0.68) "fill")))
(ink 37 14 64)
(mark (- cx (* unit 2)) (+ eye unit) unit cx (+ eye (* unit 2.25)) unit
      (+ cx (* unit 2)) (+ eye unit) unit)
`;

let lastBeat, resyncAt;
const notes = [293.66, 440, 587.33, 659.26, 392, 493.88, 440, 329.63];

export function boot({ clock }) {
  clock.resync();
  const now = clock.time().getTime();
  resyncAt = now + 30000;
  lastBeat = Math.floor(now / 500);
}

export function sim({ clock, sound }) {
  const now = clock.time().getTime();
  if (now >= resyncAt) {
    clock.resync();
    resyncAt = now + 30000;
  }
  const beat = Math.floor(now / 500);
  if (beat <= lastBeat) return;
  lastBeat = beat;
  if (beat % 2 || now % 500 > 120) return;
  const tone = notes[(beat / 2) % notes.length];
  sound.synth({ type: "sine", tone, attack: 0.025, duration: 1.4, decay: 1.3, volume: 0.12 });
  if (beat % 4 === 0)
    sound.synth({ type: "sine", tone: tone * 2.01, attack: 0.01, duration: 0.52, decay: 0.5, volume: 0.04 });
}

export function paint({ kidlisp, screen }) {
  kidlisp(0, 0, screen.width, screen.height, moonbell);
}
