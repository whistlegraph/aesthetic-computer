#include "wave.h"

static uint32_t pcm24(double x) {
    if (!isfinite(x)) ac_die("non-finite sample", NULL);
    return (uint32_t)ac_round(fmin(1, fmax(-1, x)) * 8388607) & 0xffffffu;
}
static void write24(const char *path, Pair b) {
    FILE *f = wave(path, N, 1);
    uint32_t block[3 * 4096];
    for (int i = 0; i < N; i += 8192) {
        int n = fmin(8192, N - i);
        for (int j = 0; j < n; j += 2) {
            uint32_t a = pcm24(b.l[i + j]), c = pcm24(b.r[i + j]);
            uint32_t d = j + 1 < n ? pcm24(b.l[i + j + 1]) : 0;
            uint32_t e = j + 1 < n ? pcm24(b.r[i + j + 1]) : 0;
            block[j / 2 * 3] = a | c << 24;
            block[j / 2 * 3 + 1] = c >> 8 | d << 16;
            block[j / 2 * 3 + 2] = d >> 16 | e << 8;
        }
        put(f, block, n * 6);
    }
    done(f);
}

// BS.1770 at 48 kHz. We need just the gated integral to set preview gain.
// The delivered files get an independent ebur128 measurement.
typedef struct { double p1, p2, q1, q2; } Weight;
static double powerK(Weight *s, double x) {
    double p = x + 1.69065929318241 * s->p1 - .73248077421585 * s->p2;
    double y = 1.53512485958697 * p - 2.69169618940638 * s->p1 + 1.19839281085285 * s->p2;
    s->p2 = s->p1; s->p1 = p;
    double q = y + 1.99004745483398 * s->q1 - .99007225036621 * s->q2;
    y = q - 2 * s->q1 + s->q2;
    s->q2 = s->q1; s->q1 = q;
    return y * y;
}
static double integral(Pair b) {
    Weight l = {0}, r = {0};
    int count = 0;
    double *blocks = ac_alloc(N / 4800, sizeof(double)), recent[4] = {0}, sum = 0;
    for (int k = 0; k < N / 4800; k++) {
        double e = 0;
        for (int i = k * 4800; i < (k + 1) * 4800; i++) e += powerK(&l, b.l[i]) + powerK(&r, b.r[i]);
        recent[k % 4] = e;
        e = (recent[0] + recent[1] + recent[2] + recent[3]) / 19200;
        if (k >= 3 && e > 1.1724653e-7) {
            // ebur128 uses 0.01 LU bins.
            double lu = floor((10 * log10(e) - .691) * 100) / 100;
            blocks[count++] = pow(10, (lu + .691) / 10);
            sum += e;
        }
    }
    double gate = count ? .1 * sum / count : 0;
    sum = 0;
    int kept = 0;
    for (int i = 0; i < count; i++) if (blocks[i] >= gate) { sum += blocks[i]; kept++; }
    free(blocks);
    return kept ? round((10 * log10(sum / kept) - .691) * 10) / 10 : -70;
}

static double taps[3][16];
static inline double between(const float *x, int i) {
    double p = fabs(x[i]);
    if (p < .3 || i < 8 || i > N - 9) return p;
    for (int k = 0; k < 3; k++) {
        double v = 0;
        for (int j = 0; j < 16; j++) v += x[i - 7 + j] * taps[k][j];
        p = fmax(p, fabs(v));
    }
    return p;
}
static void limit(Pair src, Pair b, double makeup, float *gr, float *ahead) {
    const double ceil = pow(10, -1.5 / 20);
    for (int i = 0; i < N; i++) {
        b.l[i] = src.l[i] * makeup;
        b.r[i] = src.r[i] * makeup;
    }
    double g = 1, last = 0;
    for (int i = 0; i < N; i++) {
        double here = fmax(between(b.l, i), between(b.r, i)), p = fmax(here, last);
        last = here;
        gr[i] = g = fmin(p > ceil ? ceil / p : 1, g + (1 - g) * .0004);
    }
    // Monotone queue. Each sample enters and leaves the look-ahead once.
    enum { look = 240, mask = 255 };
    int q[mask + 1], head = 0, tail = 0;
    for (int i = N - 1; i >= 0; i--) {
        while (tail > head && q[head & mask] >= i + look) head++;
        while (tail > head && gr[q[(tail - 1) & mask]] >= gr[i]) tail--;
        q[tail++ & mask] = i;
        ahead[i] = gr[q[head & mask]];
    }
    double sum = 0;
    for (int i = 0; i < N; i++) {
        sum += (double)ahead[i] - (i >= look ? ahead[i - look] : 0);
        gr[i] = sum / fmin(look, i + 1);
        double scale = gr[i] * (!ending.d && i > N - 72000 ? sq((N - i) / 72000.) : 1);
        b.l[i] *= scale; b.r[i] *= scale;
    }
}
static void preview(Pair src, const char *path, int end, double target) {
    for (int k = 0; k < 3; k++) for (int j = 0; j < 16; j++) {
        double x = M_PI * (j - 7 - (k + 1) * .25);
        taps[k][j] = sin(x) / x * (.5 + .5 * cos(x / 8));
    }
    Pair b = stereo();
    float *gr = track(), *ahead = track();
    double makeup = 1;
    // Match the old preview's trim in memory. The shorter cut overshoots
    // by 0.3 LU on the first correction. Only the last buffer goes to disk.
    for (int pass = 0; ; pass++) {
        limit(src, b, makeup, gr, ahead);
        double loud = integral(b);
        if (fabs(loud - target) < .15 || pass == 4) break;
        printf("measure %.3f %.1f\n", 20 * log10(makeup), loud);
        makeup *= pow(10, 1.5 * (target - loud) / 20);
    }
    free(ahead);
    write24(path, b);
    discard(&b);
    // Hundredths are as fine as the report. No array of eight million boxed numbers.
    int hist[10001] = {0}, one = 0, three = 0;
    double sum = 0, max = 0;
    for (int i = 0; i < end; i++) {
        double db = -20 * log10(gr[i]);
        hist[(int)fmin(10000, fmax(0, ac_round(db * 100)))]++;
        sum += db; max = fmax(db, max);
        one += db > 1; three += db > 3;
    }
    free(gr);
    int med = 0, high = 0;
    for (int i = 0, n = 0; i <= 10000; i++) {
        n += hist[i];
        if (n <= end / 2) med = i + 1;
        if (n <= (int)(end * .95)) high = i + 1;
    }
    printf("limiter %.3f %.2f %.2f %.2f %.2f %.3f %.3f\n", 20 * log10(makeup), sum / end,
        med / 100., high / 100., max, (double)one / end, (double)three / end);
}
