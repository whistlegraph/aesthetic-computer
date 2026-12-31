static void bite(Pair b, int on, double pan, double vel, int vowel, int period) {
    static uint32_t seed = 404;
    static const double mouths[][6] = {
        {850,1600,2800, 320,900,2400}, {550,2000,2700, 400,800,2500},
        {330,850,2400, 300,2300,3000}, {320,900,2400, 900,1500,2900}
    };
    double dur = .17 + .1 * uniform(&seed);
    int n = ac_round(dur * SR), cracks = 40 + floor(40 * uniform(&seed));
    float *x = ac_alloc(n + 2400, sizeof(float)), *comb = ac_alloc(period, sizeof(float));
    for (int c = 0; c < cracks; c++) {
        int at = floor(dur * pow(uniform(&seed), 2.4) * SR);
        double len = (.0004 + .003 * uniform(&seed)) * SR;
        double f = 1800 + 6200 * uniform(&seed);
        double amp = pow(1 - (double)at / n, 1.5) * (.4 + .6 * uniform(&seed));
        double ph = 6.28 * uniform(&seed);
        for (int j = 0; j < 6 * len && at + j < n + 2400; j++) {
            double crack = j < len ? .6 * noise(&seed) * (1 - j / len) : 0;
            x[at + j] += amp * (exp(-j / len) * sin(AC_TAU * f * j / SR + ph) + crack);
        }
    }
    Ear e = ear(b, pan);
    const double *from = mouths[vowel], weight[] = {.9, .7, .45};
    double lo[3] = {0}, bp[3] = {0};
    for (int i = 0; i < n + 2400 && on + i < N; i++) {
        double w = fmin(1, (double)i / n), sung = x[i] + .82 * comb[i % period];
        comb[i % period] = sung;
        double out = .3 * x[i] + .22 * sung;
        for (int k = 0; k < 3; k++) {
            double fc = from[k] * pow(from[k + 3] / from[k], w), g = 2 * sin(M_PI * fc / SR);
            bp[k] += g * (sung - lo[k] - .09 * bp[k]);
            lo[k] += g * bp[k]; out += weight[k] * bp[k];
        }
        strike(&e, on + i, vel * out * fmin(1, (n + 2400 - i) / 1200.));
    }
    free(x); free(comb);
}
static void pop(Pair b, int on, double pan, double vel, double hz) {
    Ear e = ear(b, pan);
    double ph = 0;
    for (int i = 0; i < .06 * SR && on + i < N; i++) {
        double t = i / SR, f = hz * pow(1.5, fmin(1, t / .018));
        ph += AC_TAU * f / SR;
        double tick = i < 24 ? .5 * (1 - i / 24.) * (i % 2 ? 1 : -1) : 0;
        strike(&e, on + i, vel * (fmin(1, t / .0008) * exp(-t / .016) * sin(ph) + tick));
    }
}

static void scatter(float *x, double at, double v) {
    int j = floor(at);
    double f = at - j;
    if (j >= 0 && j + 1 < N) { x[j] += v * (1 - f); x[j + 1] += v * f; }
}
typedef struct { double l, r; } Shadow;
static void moving(Pair out, Shadow *lp, int at, double v, double pan) {
    double th = fmin(1, fmax(-1, pan)) * M_PI / 2, s = sin(th), a = fabs(s);
    double itd = gap * (fabs(th) + a) * SR;
    double shade = 1 - exp(-AC_TAU * (20000 / (1 + 4 * a)) / SR), open = 1 - exp(-AC_TAU * 20000 / SR);
    lp->l += (s > 0 ? shade : open) * (v - lp->l);
    lp->r += (s < 0 ? shade : open) * (v - lp->r);
    scatter(out.l, at + (s > 0 ? itd : 0), .707 * (1 + (s < 0 ? .12 : -.3) * a) * lp->l);
    scatter(out.r, at + (s < 0 ? itd : 0), .707 * (1 + (s > 0 ? .12 : -.3) * a) * lp->r);
}
static void swell(Pair out, const AcSmp *s, int end, int n, int spiral) {
    static uint32_t seed = 77;
    Shadow l = {0}, r = {0};
    Ear center = ear(out, 0);
    double lp1 = 0, lp2 = 0, ph = 0;
    for (int i = 0; i < n; i++) {
        int at = end - n + i, back = n - i;
        double u = (double)i / n, fc = 250 * pow(32, u), a = 1 - exp(-AC_TAU * fc / SR), amp = u * u * u;
        lp1 += a * (noise(&seed) - lp1);
        lp2 += a * (noise(&seed) - lp2);
        double v = back < s->n ? .9 * s->d[back] * pow(u, 1.5) : 0;
        double wide = pow(1 - u, .8) * .95;
        double p = spiral ? sin(AC_TAU * 2.5 * pow(1 - u, 1.4)) * wide : -wide;
        moving(out, &l, at, amp * lp1 + (spiral ? v : .5 * v), p);
        moving(out, &r, at, amp * lp2 + (spiral ? 0 : .5 * v), -p);
        ph += AC_TAU * (28 * pow(80. / 28, u)) / SR;
        strike(&center, at, .5 * u * u * sin(ph));
    }
    for (int i = 0; i < .12 * SR; i++) {
        double tick = i < 96 ? .8 * noise(&seed) * (1 - i / 96.) : 0;
        strike(&center, end + i, tick + sin(AC_TAU * 55 * i / SR) * exp(-i / (.05 * SR)));
    }
}

static Pair boomSend;
static float *drop;
static void boom(Pair out, int on, double from, double to, double travel, double dist,
                 double vel, int sub, int count, char **layers) {
    int n = 0;
    for (int k = 0; k < count; k += 2) n = fmax(n, ac_smp_get(layers[k])->n);
    n = fmin(n, 6.5 * SR);
    float *src = ac_alloc(n, sizeof(float));
    for (int k = 0; k < count; k += 2) {
        AcSmp *s = ac_smp_get(layers[k]);
        double weight = ac_num(layers[k + 1]);
        for (int i = 0; i < n && i < s->n; i++) src[i] += weight * s->d[i];
    }
    lowpass(src, n, 14000 / (1 + dist / 3));
    double gain = vel * pow(dist / 4, -.35);
    for (int i = 0; i < n && on + i < N; i++) {
        double f = travel ? fmin(1, i / (travel * SR)) : 0;
        double p = from + (to - from) * f * f * (3 - 2 * f), t = (p + 1) * M_PI / 4;
        double v = src[i] * gain, l = cos(t), r = sin(t);
        ac_add(out.l, on + i, v * l); ac_add(out.r, on + i, v * r);
        ac_add(boomSend.l, on + i, v * (.6 + .4 * l)); ac_add(boomSend.r, on + i, v * (.6 + .4 * r));
    }
    free(src);
    if (!sub) return;
    double ph = 0;
    for (int i = 0; i < 2 * SR && on + i < N; i++) {
        double t = i / SR;
        ph += AC_TAU * (30 + 60 * exp(-t / .35)) / SR;
        ac_add(drop, on + i, vel * fmin(1, i / 200.) * exp(-t / .55) * sin(ph));
    }
}
