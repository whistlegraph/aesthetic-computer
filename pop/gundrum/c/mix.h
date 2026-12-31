typedef struct {
    char key[24];
    double level, pan, dist, wet, far, pole;
    int pd, drum, electric;
    Pair bus;
} Voice;
static Voice voices[48];
static int voiceCount;
static Pair kit;
static float *pump, *midDip, *attacks;
static double pulseTime[16384];
static int pulses;
static double drive;
typedef struct { double at, db; } Point;
static Point curve[256];
static int ncurve;
static float *dynamics(void) {
    float *d = track();
    for (int i = 0, k = 0; i < N; i++) {
        double t = (i / SR) / step;
        while (k + 1 < ncurve && curve[k + 1].at <= t) k++;
        double db = curve[k].db;
        if (k + 1 < ncurve) db += (curve[k + 1].db - db) * unit((t - curve[k].at) / (curve[k + 1].at - curve[k].at));
        d[i] = pow(10, db / 20);
    }
    return d;
}

static double loudPart(Pair b) {
    const int hop = 2400, count = N / hop;
    double *energy = ac_alloc(count, sizeof(double));
    double top = 0, sum = 0;
    int on = 0;
    for (int k = 0; k < count; k++) {
        double v = 0;
        for (int i = k * hop; i < (k + 1) * hop; i++)
            v += sq(b.l[i]) + (b.r ? sq(b.r[i]) : 0);
        energy[k] = v / hop;
        top = fmax(top, energy[k]);
    }
    for (int k = 0; k < count; k++) if (energy[k] > top * .01) {
        sum += energy[k]; on++;
    }
    free(energy);
    return on ? sqrt(sum / on) : 0;
}
static double soft(double v, double knee) {
    double a = fabs(v);
    return a < knee ? v : copysign(knee + (1 - knee) * tanh((a - knee) / (1 - knee)), v);
}
static double balance(Pair b, double level, double knee, const float *dip) {
    double rms = loudPart(b);
    if (!rms && !knee) return 0;
    double gain = pow(10, level / 20) / (rms ? rms : 1);
    for (int ch = 0; ch < 2; ch++) {
        float *x = ch ? b.r : b.l;
        if (!x) continue;
        for (int i = 0; i < N; i++) {
            double v = x[i] * gain;
            x[i] = knee ? soft(v, knee) : v;
            if (dip) x[i] *= dip[i];
        }
    }
    return gain;
}
static Pair get(const char *key) {
    for (int i = 0; i < voiceCount; i++) if (!strcmp(voices[i].key, key)) return voices[i].bus;
    ac_die("missing bus", key);
    return (Pair){0};
}
static int order(const void *x, const void *y) {
    double a = *(const double *)x, b = *(const double *)y;
    return (a > b) - (a < b);
}

// Find the first sound of a hit after a rest, on the bus after the room's early reflections.
static void readDrum(Voice *v, int first) {
    Pair b = v->bus;
    double peak = 0;
    int check = b.r && strcmp(v->key, "orn");
    for (int i = 0; i < N; i++) {
        double l = fabs(b.l[i]), r = b.r ? fabs(b.r[i]) : 0;
        peak = fmax(peak, fmax(l, r));
        if (check) attacks[i] += l + r;
    }
    int worst = 0, count = 0;
    for (int i = first; check && i < pulses; i++) {
        if (i > first && pulseTime[i] - pulseTime[i - 1] < .25) continue;
        int c = ac_round(pulseTime[i] * SR), a = fmax(0, c - 480), z = fmin(N, c + 960);
        double top = 0;
        for (int j = a; j < z; j++) top = fmax(top, fabs(b.l[j]) + fabs(b.r[j]));
        for (int j = a; j < z; j++) if (fabs(b.l[j]) + fabs(b.r[j]) > .12 * top) {
            worst = fmax(worst, abs(j - c)); count++; break;
        }
    }
    printf("drum %s %.15g %.15g %d %.2f\n", v->key, loudPart(b) / (b.r ? M_SQRT2 : 1), peak, count, worst / SR * 1000);
}
static void timing(void) {
    qsort(pulseTime, pulses, sizeof(double), order);
    int n = N / 48, found = 0, close = 0;
    for (int i = 0; i < n; i++) {
        double peak = 0;
        for (int j = 0; j < 48; j++) peak = fmax(peak, attacks[i * 48 + j]);
        attacks[i] = peak;
    }
    double *errors = ac_alloc(n, sizeof(double));
    for (int i = 12, k = 0; i < n; i++) {
        double before = 0;
        for (int j = i - 12; j < i - 1; j++) before = fmax(before, attacks[j]);
        if (attacks[i] > .08 && attacks[i] > 2.2 * before) {
            double t = i * 48 / SR;
            while (k + 1 < pulses && fabs(pulseTime[k + 1] - t) <= fabs(pulseTime[k] - t)) k++;
            double ms = fabs(pulseTime[k] - t) * 1000;
            errors[found++] = ms; close += ms <= 3; i += 16;
        }
    }
    qsort(errors, found, sizeof(double), order);
    if (found) printf("timing %d %.2f %.3f %.2f\n", found, errors[found / 2], (double)close / found, errors[found - 1]);
    free(errors); free(attacks);
}

static void finish(Voice *v, int first) {
    if (!v) return;
    const char *key = v->key;
    int sub = !strcmp(key, "sub");
    if (sub) thump(&v->bus);
    Pair b = v->bus;
    if (v->electric) { chorus(b.l, 1); chorus(b.r, -1); }
    int ducks = !strcmp(key, "pad") || !strcmp(key, "keys") || !strcmp(key, "hi") || !strcmp(key, "bell");
    double g = balance(b, v->level, sub ? .7 : v->drum ? .75 : 0, ducks ? pump : NULL);
    printf("bus %s %.15g %g\n", key, g, v->level);
    if (g && !sub && strcmp(key, "kick") && strcmp(key, "boom"))
        place(b, v->pan, v->dist, v->wet, v->far, v->pd, v->drum, v->pole);
    if (v->drum || sub) readDrum(v, first);
    if (!v->drum) return;
    for (int i = 0; i < N; i++) {
        kit.l[i] += b.l[i]; kit.r[i] += b.r[i];
    }
    // Only these five drums ring in the cathedral.
    if (strcmp(key,"S") && strcmp(key,"A") && strcmp(key,"snare") && strcmp(key,"cry") && strcmp(key,"crunch"))
        discard(&v->bus);
}
static void driveKit(const float *dyn) {
    float *sub = get("sub").l;
    float *l = room(7), *r = room(1311);
    free(roomSend);
    int sound = 0, knee = 0;
    for (int i = 0; i < N; i++) {
        double s = sub[i] * M_SQRT1_2;
        kit.l[i] += l[i] + s; kit.r[i] += r[i] + s;
        kit.l[i] *= dyn[i]; kit.r[i] *= dyn[i];
        double a = kit.l[i] * drive, b = kit.r[i] * drive;
        double p = fmax(fabs(a), fabs(b));
        sound += p > .01; knee += p > .5;
        kit.l[i] = soft(a, .5); kit.r[i] = soft(b, .5);
    }
    printf("knee %.3f\n", (double)knee / sound);
    free(l); free(r); free(sub);
}

// Only the November print had the slow leveller.
static double *leveller(Pair b) {
    int hop = 2400, count = (N + hop - 1) / hop;
    double *v = ac_alloc(count, sizeof(double)), *sorted = ac_alloc(count, sizeof(double));
    for (int k = 0; k < count; k++) {
        int a = fmax(0, k * hop - 9600), z = fmin(N, k * hop + 9600);
        double e = 0;
        for (int j = a; j < z; j += 4) e += sq(b.l[j]) + sq(b.r[j]);
        v[k] = sorted[k] = sqrt(e / fmax(1, (z - a) / 4.) / 2) + 1e-9;
    }
    qsort(sorted, count, sizeof(double), order);
    double loud = sorted[(int)(count * .7)], g = 1;
    for (int k = 0; k < count; k++) {
        double want = fmin(2, fmax(.5, sqrt(loud / v[k])));
        g += (want - g) * (want < g ? .25 : .05);
        v[k] = g;
    }
    free(sorted);
    double *gain = ac_alloc(N, sizeof(double));
    for (int i = 0; i < N; i++) {
        int k = i / hop;
        double f = (double)i / hop - k, gg = v[k] * (1 - f) + v[k + (k + 1 < count)] * f;
        b.l[i] *= gg; b.r[i] *= gg; gain[i] = gg;
    }
    free(v);
    return gain;
}

static void mix(const char *dir, const char *wav, int end, double target, float *dyn) {
    free(pump); free(midDip);
    Pair cath = stereo();
    float *amount = cathedralLevel();
    const char *feed[] = {"cry", "crunch", "bite", "bell", "hi", "pad", "keys", "drink", "S", "snare", "A", "pop", "stamp"};
    double wet[] = {1, .45, .8, 1, 1, .5, .7, .8, .4, .25, .2, .8, 1};
    for (int k = 0; k < 12 + release; k++) {
        Pair b = get(feed[k]);
        send(cath, amount, b, wet[k]);
        if (k < 2 || (k >= 8 && k <= 10)) discard(&b);
    }
    free(amount);
    cathedral(cath);
    hall(farSend, 3.6, 4800, 1.15);
    balance(boomSend, -17, 0, NULL);
    hall(boomSend, 5.5, 3200, 1.35);
    double g = balance((Pair){drop, NULL}, -19, 0, NULL);
    printf("bus drop %.15g -19\n", g);
    float *dip = duck(.72, .08, 0);
    Pair keys = get("keys"), mid = get("mid"), hi = get("hi"), pad = get("pad"), bell = get("bell");
    Pair pop = get("pop"), boom = get("boom"), stamp = get("stamp"), swell = get("implode");
    Pair bite = get("bite"), drink = get("drink");
    Pair vox = hasVox ? get("vox") : (Pair){0};
    // Keep the long take for the players' levels. Cut the print and the
    // eight stems together, after the returns from the room.
    if (ending.d) N = frames;
    Pair master = wav || !release ? stereo() : (Pair){0};
    for (int c = 0; c < 2 && master.l; c++) {
        float *x = c ? master.r : master.l;
        // Sum in double. A preview made by adding back rounded stems misses the last bit.
        #define V(b) ((double)(c ? (b).r : (b).l)[i])
        for (int i = 0; i < N; i++) {
            double clean = V(stamp) + V(swell) + V(keys) + V(bite) + V(drink) + V(pop)
                         + V(mid) + V(hi) + V(pad) + V(bell) + V(farSend) + V(cath);
            if (hasVox) clean += V(vox);
            double dm = (double)drop[i] * dip[i] * M_SQRT1_2;
            x[i] = V(kit) + (clean * dyn[i] + (V(boom) + .5 * V(boomSend)) * dip[i] + dm);
        }
        for (int i = 0; i < ending.n; i++) x[N - ending.n + i] *= ending.d[i];
    }
    double *lev = release ? NULL : leveller(master);
    if (dir) {
        const char *names[] = {"kit", "keys", "tones", "voices", "fx", "space", "stamp", "vox"};
        int count = 6 + release + hasVox;
        FILE *files[8];
        enum { chunk = 4096 };
        float block[8][chunk * 2];
        for (int j = 0; j < count; j++) {
            char path[4096];
            if (snprintf(path, sizeof path, "%s/%s.wav", dir, names[j]) >= (int)sizeof path) ac_die("path too long", dir);
            files[j] = wave(path, N, 0);
        }
        for (int start = 0; start < N; start += chunk) {
            int n = fmin(N - start, chunk);
            for (int c = 0; c < 2; c++) for (int i = start; i < start + n; i++) {
                int k = 2 * (i - start) + c;
                double g = dyn[i], d = dip[i], dm = drop[i] * d * M_SQRT1_2;
                block[0][k] = V(kit);
                block[1][k] = V(keys) * g;
                block[2][k] = (V(pop) + V(mid) + V(hi) + V(pad) + V(bell)) * g;
                block[3][k] = ((release ? 0 : V(stamp)) + V(bite) + V(drink)) * g;
                block[4][k] = V(swell) * g + V(boom) * d + dm;
                block[5][k] = (V(farSend) + V(cath)) * g + .5 * V(boomSend) * d;
                if (release) block[6][k] = V(stamp) * g;
                if (hasVox) block[7][k] = V(vox) * g;
                if (lev) for (int j = 0; j < count; j++) block[j][k] *= lev[i];
                if (i >= N - ending.n)
                    for (int j = 0; j < count; j++) block[j][k] *= ending.d[i - (N - ending.n)];
            }
            for (int j = 0; j < count; j++) put(files[j], block[j], n * 2 * sizeof(float));
        }
        for (int j = 0; j < count; j++) done(files[j]);
    }
    #undef V
    free(lev); free(dyn); free(drop); free(dip);
    discard(&kit); discard(&cath); discard(&farSend); discard(&boomSend);
    discard(&keys); discard(&mid); discard(&hi); discard(&pad); discard(&bell);
    discard(&pop); discard(&boom); discard(&stamp); discard(&swell); discard(&bite); discard(&drink);
    if (hasVox) discard(&vox);
    if (wav) preview(master, wav, end, target);
    discard(&master);
}
