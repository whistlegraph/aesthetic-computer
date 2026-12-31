// The room is printed with the kit. The two longer sends go to the space stem.
static Pair farSend;
static float *roomSend;
static void pole(float *x, double a) {
    double lp = 0;
    for (int i = 0; i < N; i++) x[i] = lp = (1 - a) * x[i] + a * lp;
}
static void place(Pair b, double pan, double dist, double wet, double far, int pd, int drum, double a) {
    if (dist > 0) {
        double g = fmin(1.1, pow(dist / 1.5, -.35));
        pole(b.l, a); pole(b.r, a);
        float *mono = track();
        for (int i = 0; i < N; i++) {
            b.l[i] *= g; b.r[i] *= g;
            mono[i] = .5 * ((double)b.l[i] + b.r[i]);
        }
        pole(mono, exp(-AC_TAU * 5000 / SR));
        const double ms[] = {4.5, 7.5, 11, 15, 21, 29};
        for (int k = 0; k < 6; k++) {
            int d = ac_round(ms[k] / (1 + dist / 5) * SR / 1000);
            double gain = .3 * pow(.8, k) * dist / (dist + 2);
            float *side = (k % 2 ? pan < 0 : pan >= 0) ? b.r : b.l;
            for (int i = d; i < N; i++) side[i] += mono[i - d] * gain;
        }
        free(mono);
    }
    if (drum && wet) for (int i = 0; i + pd < N; i++)
        roomSend[i + pd] += ((double)b.l[i] + b.r[i]) * .7 * wet;
    if (far) for (int i = 0; i + pd < N; i++) {
        farSend.l[i + pd] += b.l[i] * far;
        farSend.r[i + pd] += b.r[i] * far;
    }
}
static float *room(uint32_t seed) {
    float *x = track();
    for (int k = 0; k < 36; k++) {
        double ms = 8 + 240 * pow(uniform(&seed), 1.6);
        int d = ac_round(ms * SR / 1000);
        double g = (uniform(&seed) < .5 ? -1 : 1) * .5 * pow(10, -3 * ms / 260);
        for (int i = d; i < N; i++) x[i] += roomSend[i - d] * g;
    }
    lowpass(x, N, 6000);
    return x;
}

// Eight delays. The Hadamard butterflies have to meet in this order.
static void hall(Pair in, double rt60, double damp, double size) {
    int lens[] = {1931,2213,2617,2903,3329,3761,4127,4549}, at[8] = {0};
    double lp[8] = {0}, fb[8], a = exp(-AC_TAU * damp / SR);
    float *delay[8];
    for (int k = 0; k < 8; k++) {
        lens[k] = ac_round(lens[k] * size);
        delay[k] = ac_alloc(lens[k], sizeof(float));
        fb[k] = pow(10, -3 * lens[k] / SR / rt60);
    }
    for (int i = 0; i < N; i++) {
        double h[8];
        for (int k = 0; k < 8; k++) h[k] = lp[k] = (1 - a) * delay[k][at[k]] + a * lp[k];
        double l = in.l[i] * .3, r = in.r[i] * .3;
        in.l[i] = (h[0] - h[2] + h[4] - h[6]) * .5;
        in.r[i] = (h[1] - h[3] + h[5] - h[7]) * .5;
        for (int stride = 1; stride < 8; stride *= 2) {
            for (int k = 0; k < 8; k++) if (!(k & stride)) {
                double x = h[k], y = h[k + stride];
                h[k] = x + y; h[k + stride] = x - y;
            }
        }
        for (int k = 0; k < 8; k++) {
            delay[k][at[k]] = h[k] * fb[k] / sqrt(8.) + (k & 1 ? r : l);
            if (++at[k] == lens[k]) at[k] = 0;
        }
    }
    for (int k = 0; k < 8; k++) free(delay[k]);
}

typedef struct { double step, bars, wet; } Section;
static Section sections[64];
static int nsec;
static float *cathedralLevel(void) {
    Section last = sections[nsec - 1];
    double close = (last.step + last.bars * 12 - 12) * step;
    float *x = track();
    for (int i = 0, k = 0; i < N; i++) {
        double t = i / SR, st = t / step;
        while (k + 1 < nsec && sections[k + 1].step <= st) k++;
        double into = (st - sections[k].step) / 12, left = sections[k].bars - into;
        double a = sections[k].wet;
        if (into < .5 && k) {
            double prev = sections[k - 1].wet;
            a = prev + (a - prev) * unit(into * 2);
        }
        if (left < 1 && k + 1 < nsec && sections[k + 1].wet > a) a += (.8 - a) * unit(1 - left);
        x[i] = t >= close ? 1 : a;
    }
    return x;
}
static void send(Pair to, const float *amount, Pair from, double weight) {
    int pre = ac_round(.065 * SR);
    for (int i = 0; i + pre < N; i++) {
        double a = weight * amount[i];
        to.l[i + pre] += a * from.l[i];
        to.r[i + pre] += a * from.r[i];
    }
}
static void cathedral(Pair b) {
    const double sec[] = {.09, .142, .213, .331}, gains[] = {.5, -.4, .35, -.28};
    // Walk backwards so all four taps still read the dry sound.
    int d[4];
    for (int k = 0; k < 4; k++) d[k] = ac_round(sec[k] * SR);
    for (int i = N - 1; i >= 0; i--) for (int k = 0; k < 4 && i >= d[k]; k++) {
        b.l[i] += gains[k] * b.l[i - d[k]];
        b.r[i] += gains[k] * b.r[i - d[k]];
    }
    hall(b, 8.5, 2200, 1.75);
    float *dip = duck(.5, .14, 0);
    for (int i = 0; i < N; i++) {
        double g = (release ? 1 : .85) * dip[i];
        b.l[i] *= g; b.r[i] *= g;
    }
    free(dip);
}
