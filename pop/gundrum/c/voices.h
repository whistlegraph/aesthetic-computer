// Reads notes in playing order. A double here is a JS Number. The buses round
// to float on every write, including when a second note lands on the first.
typedef struct { float *l, *r; } Pair;
static float *track(void) { return ac_alloc(N, sizeof(float)); }
static Pair stereo(void) { return (Pair){track(), track()}; }
static void discard(Pair *p) { free(p->l); free(p->r); *p = (Pair){0}; }
static double unit(double x) { return fmax(0, fmin(1, x)); }
static double sq(double x) { return x * x; }
static double uniform(uint32_t *s) {
    *s = *s * 1664525u + 1013904223u;
    return *s / 4294967296.;
}
static double noise(uint32_t *s) { return 2 * uniform(s) - 1; }
static void lowpass(float *x, int n, double hz) {
    double w = AC_TAU * hz / SR, c = cos(w), a = sin(w) / M_SQRT2, a0 = 1 + a;
    double b0 = (1 - c) / 2 / a0, b1 = (1 - c) / a0, a1 = -2 * c / a0, a2 = (1 - a) / a0;
    for (int pass = 0; pass < 2; pass++) {
        double x1 = 0, x2 = 0, y1 = 0, y2 = 0;
        for (int i = 0; i < n; i++) {
            double v = b0 * x[i] + b1 * x1 + b0 * x2 - a1 * y1 - a2 * y2;
            x2 = x1; x1 = x[i]; y2 = y1; y1 = v; x[i] = v;
        }
    }
}

typedef struct { float *near, *far; int delay; double a, b, shade, lp; } Ear;
static const double gap = .0875 / 343;
static Ear ear(Pair bus, double pan) {
    double t = fmin(1, fmax(-1, pan)) * M_PI / 2, s = fabs(sin(t));
    return (Ear){pan >= 0 ? bus.r : bus.l, pan >= 0 ? bus.l : bus.r,
        ac_round(gap * (fabs(t) + s) * SR), .707 * (1 + .12 * s), .707 * (1 - .3 * s),
        1 - exp(-AC_TAU * (20000 / (1 + 4 * s)) / SR), 0};
}
static inline void strike(Ear *e, int i, double v) {
    if ((unsigned)i < (unsigned)N) ac_add(e->near, i, e->a * v);
    e->lp += e->shade * (v - e->lp);
    int j = i + e->delay;
    if ((unsigned)j < (unsigned)N) ac_add(e->far, j, e->b * e->lp);
}
static void play(Pair out, const AcSmp *s, int on, int lead, double pan, double vel, int fade) {
    Ear e = ear(out, pan);
    int start = on - lead, len = fmin(s->n, N - start);
    for (int i = fade || start >= 0 ? 0 : -start; i < len; i++) {
        double v = vel * s->d[i];
        strike(&e, start + i, fade ? v * fmin(1, (s->n - i) / (double)fade) : v);
    }
}

static void piano(Pair out, const AcSmp *s, int on, int held, double rate,
                  double gain, double open, double left, double right) {
    // Every hammer has the same damper.
    static double *tail;
    if (!tail) {
        tail = ac_alloc(57600, sizeof(double));
        for (int i = 0; i < 57600; i++) tail[i] = exp(-i / (.22 * SR));
    }
    int n = fmin(floor((s->n - 2) / rate), held + 57600);
    double lp = 0;
    for (int i = 0; i < n && on + i < N; i++) {
        double p = i * rate;
        int j = (int)p;
        double f = p - j, damp = i < held ? 1 : tail[i - held];
        lp += open * (s->d[j] * (1 - f) + s->d[j + 1] * f - lp);
        double v = gain * lp * damp * fmin(1, (n - i) / (.03 * SR));
        ac_add(out.l, on + i, v * left);
        ac_add(out.r, on + i, v * right);
    }
}
static void epiano(Pair out, int on, int held, double hz, double vel) {
    double tau = 1.1 * pow(262 / hz, .35), bark = .35 + 2.4 * pow(fmin(1.2, vel), 1.5);
    for (int i = 0; i < held + 16800 && on + i < N; i++) {
        double t = i / SR, v = vel * (fmin(1, i / 144.) * exp(-t / tau) * (i < held ? 1 : exp(-(i - held) / (.06 * SR))));
        double idx = .22 + bark * exp(-t / .25), tine = .22 * vel * exp(-t / .04) * sin(AC_TAU * hz * 7.01 * t);
        double a = AC_TAU * hz * 1.0015 * t, b = AC_TAU * hz / 1.0015 * t;
        a = sin(a + idx * sin(a)); b = sin(b + idx * sin(b));
        double sway = .28 * sin(AC_TAU * 4.6 * (on + i) / SR);
        ac_add(out.l, on + i, v * ((.8 * a + .35 * b + tine) * (1 + sway)));
        ac_add(out.r, on + i, v * ((.35 * a + .8 * b + tine) * (1 - sway)));
    }
}
static void chorus(float *out, double sign) {
    lowpass(out, N, 4500);
    for (int i = N - 1; i >= 0; i--) {
        double p = i - (.013 + sign * .003 * sin(AC_TAU * .6 * i / SR)) * SR;
        if (p < 0) continue;
        int j = (int)p;
        double f = p - j;
        out[i] += .55 * (out[j] * (1 - f) + out[j + 1] * f);
    }
}

static double shape(int i) {
    double on = i < 384 ? .5 - .5 * cos(M_PI * i / 384) : 1;
    return on * (.72 + .28 * exp(-(i / SR) / .35));
}
static void bass(Pair b, int on, int n, double hz, double vel) {
    double lean = fmin(1.25, pow(65 / hz, .35)), end = shape(n);
    // Keep the fractional sample on the last time constant (edit v5).
    for (int i = 0; i < n + 5 * (.07 * SR) && on + i < N; i++) {
        double t = i / SR, env = i < n ? shape(i) : end * exp(-(i - n) / (.07 * SR));
        double p = AC_TAU * hz * t, f = 2 * hz * 1.007 * t, g = 2 * hz / 1.007 * t;
        ac_add(b.l, on + i, vel * lean * env * tanh(1.4 * (sin(p) + .22 * sin(2 * p) + .1 * sin(3 * p))));
        // bass 01-dub-bass R10. Let the small speaker carry the line
        // at five, seven and ten times the fundamental, in the middle.
        if (story) ac_add(b.l, on + i, vel * env * (.13 * sin(5 * p) + .08 * sin(7 * p) + .04 * sin(10 * p)));
        ac_add(b.r, on + i, vel * env * .5 * ((2 * (f - floor(f)) - 1) + (2 * (g - floor(g)) - 1)));
    }
}
typedef struct { int on, full; double vel; } Beat;
static Beat beat[2048];
static int beats;
static float *duck(double depth, double tau, int mid) {
    float *d = track();
    for (int i = 0; i < N; i++) d[i] = 1;
    int n = ceil((mid ? .25 : 6 * tau) * SR);
    float *dip = ac_alloc(n, sizeof(float));
    for (int i = 0; i < n; i++) dip[i] = 1 - depth * (mid ? exp(-i / SR / tau) : exp(-i / (tau * SR)) * fmin(1, i / 96.));
    for (int k = 0; k < beats; k++) if (mid || beat[k].full) {
        int on = beat[k].on;
        for (int i = 0; i < n && on + i < N; i++)
            if (on + i >= 0 && dip[i] < d[on + i]) d[on + i] = dip[i];
    }
    free(dip);
    return d;
}
static void thump(Pair *b) {
    // The right channel has been carrying the detuned pair above the sub.
    lowpass(b->r, N, 420);
    // bass 02-wub-bass R10. About six dB off the leading edge, then back.
    float *d = story ? duck(.48, .08, 0) : duck(release ? .85 : .75, .06, 0);
    for (int i = 0; i < N; i++) {
        b->l[i] += .16 * b->r[i];
        b->l[i] *= d[i];
    }
    free(b->r); b->r = NULL;
    free(d);
    for (int k = 0; k < beats; k++) if (beat[k].full) {
        double ph = 0;
        for (int i = 0; i < .26 * SR && beat[k].on + i < N; i++) {
            double t = i / SR;
            ph += AC_TAU * (46 + 89 * exp(-t / .028)) / SR;
            double tone = sin(ph);
            if (story) tone += .085 * sin(4 * ph) + .05 * sin(6 * ph);
            ac_add(b->l, beat[k].on + i, (story ? 1.36 : 1.5) * beat[k].vel * fmin(1, i / 40.) * exp(-t / .1) * tone);
        }
    }
}

typedef struct { int on, gate; double m, vel; } Note;
static void line(Pair b, int pad, double pan, int stop, const Note *notes, int n) {
    Ear e = ear(b, pan);
    double up = exp(-1 / ((pad ? .6 : .018) * SR)), down = exp(-1 / ((pad ? 2.8 : .3) * SR));
    double slide = exp(-1 / ((pad ? .25 : .07) * SR)), sustain = pad ? .8 : .55;
    double a = 0, ph = 0, m = notes[0].m;
    int age = 0;
    for (int k = 0; k < n; k++) {
        const Note x = notes[k];
        int next = k + 1 < n ? notes[k + 1].on : stop, gate = x.on + x.gate;
        if (next - gate < .03 * SR) gate = next;
        for (int i = x.on; i < next; i++) {
            double t = (i - x.on) / SR;
            double target = i < gate ? (float)(x.vel * (sustain + (1 - sustain) * exp(-t / (pad ? 1.4 : .22)))) : 0;
            a = target + (a - target) * (target > a ? up : down);
            if (a < 1e-4) { m = x.m; age = 0; } else m = x.m + (m - x.m) * slide;
            age++;
            double vib = (pad ? .05 : .16) * unit((age / SR - (pad ? .25 : .1)) / .4) * wheel[age];
            ph += AC_TAU * 440 * pow(2, (m + vib - 69) / 12) / SR;
            if (ph > AC_TAU) ph -= AC_TAU;
            strike(&e, i, a * sin(ph));
        }
    }
}

static double wrap(double x) { return x - floor(x); }
static void phrase(Pair b, double pan, int stop, const Note *notes, int n, double gain, const float *dip) {
    Ear e = ear(b, pan);
    int start = notes[0].on, cur = 0, pitch = 0;
    double up = exp(-1 / (.006 * SR)), down = exp(-1 / (.15 * SR));
    double slide = exp(-1 / (.045 * SR)), scoop = exp(-1 / (.03 * SR));
    double a = 0, m = notes[0].m - 1, low = 0, band = 0;
    double p1 = wrap(start * .618), p2 = wrap(start * .382), p3 = 0, vp = wrap(start * .137);
    for (int i = start; i < stop + .9 * SR && i < N; i++) {
        while (cur + 1 < n && i >= notes[cur + 1].on) cur++;
        // The slide leaves 35 ms early. Its envelope stays on the beat.
        while (pitch + 1 < n && i >= notes[pitch + 1].on - 1680) pitch++;
        Note x = notes[cur];
        double age = (i - x.on) / SR;
        double amp = i < stop && (!x.gate || i - x.on < x.gate) ?
            (float)(gain * x.vel * (.7 + .3 * exp(-age / .16))) : 0;
        double midi = (float)(notes[pitch].m - 5 * unit((i - stop) / SR / .35));
        a = amp + (a - amp) * (amp > a ? up : down);
        m = midi + (m - midi) * (i - start < .06 * SR ? scoop : slide);
        double pulse = (i / SR) / (60 / bpm);
        vp = wrap(vp + 3 * bpm / 60 / SR);
        double vib = .3 * unit((age - .1) / .25) * sin(AC_TAU * vp);
        double hz = ac_mtof(m + vib);
        p1 = wrap(p1 + hz * 1.004 / SR);
        p2 = wrap(p2 + hz / 1.004 / SR);
        p3 = wrap(p3 + hz / 2 / SR);
        double v = (2 * p1 - 1) + (2 * p2 - 1) + .6 * (p3 < .5 ? 1 : -1);
        double pump = exp(-wrap(pulse) * 3.2), down1 = fmod(pulse, 4) < 1;
        double fc = fmin(.45 * SR, 420 + hz * 1.4 + 600 * (double)(float)x.vel + (500 + 500 * down1) * pump);
        double f = 2 * sin(M_PI * fc / SR);
        band += f * (v - low - .5 * band); low += f * band;
        strike(&e, i, a * (1 + .18 * down1 * pump) * dip[i] * tanh(.6 * low));
    }
}
