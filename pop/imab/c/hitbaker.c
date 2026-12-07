// hitbaker.c — the imab hitbaker engine. The composition lives in
// bin/hitbaker.mjs: it decides every note, sample and level, writes them to
// a score, and this file plays the score into the stereo premaster the JS
// mix used to write (`node bin/hitbaker.mjs --js` still mixes in JS, for
// comparison). The master chain after the premaster stays in hitbaker.mjs.
//
// Two kinds of sound:
//
//   SYNTH — the marimba bars (bass, vibraphone, glockenspiel …: modal
//           sines, a mallet bump and a tube band-pass, line for line
//           pop/marimba/synths/marimba.mjs), the sub's driven sine and
//           the held sines of the choir pad
//   FROZEN — everything recorded or prepared before the score was written:
//           the kit, the textures, his voice and its choirs, read as raw
//           f32 files
//
// then the stage: each bus placed on an equal-power pan with an interaural
// side send, its gain curve (the kick's pump, the follower that leans away
// from the voice, the per-bar staging), the side return, the level arc,
// the tail fade and the body-peak normalise.
//
// Build:  ./build.sh
// Run:    ./hitbaker <score>        (writes the premaster named by `out`)
//
// Score (text, one item per line):
//   sr <hz> · frames <n> · bus <name> · smp <id> <path.f32>
//   put <bus> <smp> <t> <g>                        put a sample at t seconds
//   putf <bus> <smp> <t> <g> <fadeIn> <lim> <fadeOut>   with fades, in samples
//   mar <bus> <t> <midi> <dur> <gain> <preset> <decayMul>
//   sub <bus> <t> <hz> <n> <tau> <g>
//   sine <bus> <t> <n> <hz> <g> <atk> <rel> <lfoHz> <lfoT0> <depth>
//   wobble <bus> amp|filter <rate> <depth> <cutoffHz>
//   eq <bus> peak|hshelf|lshelf|hp|lp <hz> <dB> <q>   one biquad over a whole bus (after its puts)
//   duck <t> [depth tau]                           one kick's pump
//   stage <key> <gain per bar…> · vlean            the per-bar staging
//   place <bus> <deg> <depth> <gain> <curve> <side>
//   orbit <bus> <rateHz> <depthDeg> <gain> <curve> <side> <phase>
//   voice <plain> <vlean> [curve] [cap] [wide]     lead, halo and choir, gained against the band
//   seat <bus> <deg> <depth> <rel> <curve> <side>  a voice at rel × the lead's gain (after voice)
//   side · trim <dB per bar…> · edit <bar ranges…> · fade <n> · out <path.f32>

#define _POSIX_C_SOURCE 200809L
#include "../../lib/c/ac_bake.h"

#define MAXBUS 96
#define MAXSMP 4096
#define MAXSTAGE 32

static double SR = 48000;
static long NT = 0;
static const double BPM = 124, BEAT = 60.0 / 124, BAR = 4 * (60.0 / 124);

typedef struct { char name[32]; float *b; } Bus;
static Bus buses[MAXBUS]; static int nbus = 0;
typedef struct { float *y; long n; } Smp;
static Smp smps[MAXSMP];
typedef struct { char key[32]; double *g; int n; } Stage;
static Stage stages[MAXSTAGE]; static int nstage = 0;

static float *duck, *hduck, *fo, *L, *R, *sideB;   // hduck: the piano's hammers pressing the voices
static int vlean = 0, foReady = 0;
// HB_SOLO=bus,bus,…: the engine plays the whole score as always (every gain, the
// follower and the final scale come from the full mix) but writes only these buses,
// so a stem is exactly what that bus contributes to the premaster
static const char *solo = NULL;
static float *SL, *SRt, *sideS;

static float *bus_of(const char *name) {
    for (int i = 0; i < nbus; i++) if (!strcmp(buses[i].name, name)) return buses[i].b;
    ac_die("unknown bus", name); return NULL;
}
static Smp *smp_of(const char *id) {
    long k = atol(id);
    if (k < 0 || k >= MAXSMP || !smps[k].y) ac_die("unknown sample", id);
    return &smps[k];
}
static void load_smp(long id, const char *path) {
    FILE *f = fopen(path, "rb");
    if (!f) ac_die("cannot open sample", path);
    fseek(f, 0, SEEK_END); long bytes = ftell(f); fseek(f, 0, SEEK_SET);
    smps[id].n = bytes / 4;
    smps[id].y = ac_alloc(smps[id].n, sizeof(float));
    if (fread(smps[id].y, 4, smps[id].n, f) != (size_t)smps[id].n) ac_die("short sample", path);
    fclose(f);
}

// ── the marimba: pop/marimba/synths/marimba.mjs renderMarimba + mixEventMarimba ──
typedef struct {
    const char *name; int m; double partials[5], amps[5], decays[5];
    double mallet, resQ, resGain, strike, tremHz, tremDepth, attack, decay;
} Preset;
static const Preset PRESETS[] = {
    { "rosewood", 3, {1.0, 4.0, 9.2}, {1.00, 0.32, 0.10}, {1.60, 0.32, 0.09}, 0.0025, 18, 0.65, 0.5, 0, 0, 0.0005, 0.2 },
    { "kelon", 3, {1.0, 4.0, 10.0}, {1.00, 0.40, 0.16}, {1.10, 0.26, 0.08}, 0.0018, 20, 0.55, 0.5, 0, 0, 0.0005, 0.2 },
    { "bass", 2, {1.0, 4.0}, {1.00, 0.18}, {2.40, 0.55}, 0.0038, 25, 1.00, 0.5, 0, 0, 0.0008, 0.3 },
    { "vibraphone", 3, {1.0, 4.0, 10.0}, {1.00, 0.22, 0.08}, {4.50, 0.90, 0.25}, 0.0040, 22, 0.80, 0.5, 5.5, 0.55, 0.0010, 0.5 },
    { "vibraphone_off", 3, {1.0, 4.0, 10.0}, {1.00, 0.22, 0.08}, {4.50, 0.90, 0.25}, 0.0040, 22, 0.80, 0.5, 0, 0, 0.0010, 0.5 },
    { "glockenspiel", 4, {1.0, 2.76, 5.40, 8.93}, {0.70, 1.00, 0.45, 0.18}, {2.20, 1.40, 0.45, 0.12}, 0.0008, 8, 0.0, 0.5, 0, 0, 0.0003, 0.2 },
    { "kalimba", 3, {1.0, 5.9, 8.1}, {1.00, 0.20, 0.08}, {1.80, 0.30, 0.12}, 0.0025, 14, 0.25, 0.5, 0, 0, 0.0010, 0.3 },
};

static void marimba(float *bus, double start, double midi, double dur, double gain, const char *preset, double decayMul) {
    const Preset *P = NULL;
    for (size_t k = 0; k < sizeof PRESETS / sizeof *PRESETS; k++) if (!strcmp(PRESETS[k].name, preset)) P = &PRESETS[k];
    if (!P) ac_die("unknown marimba preset", preset);
    if (!(dur > 0) || gain == 0) return;
    double longest = 0; for (int n = 0; n < P->m; n++) longest = fmax(longest, P->decays[n]);
    longest *= decayMul;
    double tailSec = fmax(dur, longest * 1.2) + P->decay;
    long ns = (long)ceil(tailSec * SR);
    long attS = (long)fmax(1, floor(P->attack * SR));
    long relS = (long)fmax(1, floor(P->decay * SR));
    long releaseStart = (long)fmax(attS + 1, ceil(dur * SR));
    double f0 = 440 * pow(2, (midi - 69) / 12);
    double freq[5], amp0[5], alpha[5], phase[5] = {0};
    double ampSum = 0; for (int n = 0; n < P->m; n++) ampSum += P->amps[n];
    if (ampSum == 0) ampSum = 1;
    for (int n = 0; n < P->m; n++) {
        freq[n] = f0 * P->partials[n];
        double shape = fabs(cos((n + 1) * M_PI * P->strike));
        amp0[n] = (P->amps[n] / ampSum) * (0.35 + 0.65 * shape);
        alpha[n] = log(1000) / fmax(0.01, P->decays[n] * decayMul);
    }
    long malletS = (long)fmax(1, floor(P->mallet * SR));
    double resK = 2 * sin(M_PI * fmin(f0, SR / 6) / SR);
    double resDamp = 1 / fmax(1, P->resQ), resGain = P->resGain;
    double lp = 0, bp = 0, tremPhase = 0;
    int trem = P->tremHz > 0 && P->tremDepth > 0;
    double tremDepth = fmax(0, fmin(1, P->tremDepth));
    double dt = 1 / SR;
    long at = (long)floor(start * SR);
    for (long i = 0; i < ns; i++) {
        double force = 0;
        if (i < malletS) force = 0.5 * (1 - cos((M_PI * 2 * i) / malletS));
        double dry = 0;
        for (int n = 0; n < P->m; n++) {
            phase[n] += freq[n] * dt;
            if (phase[n] >= 1) phase[n] -= floor(phase[n]);
            double decayEnv = exp(-alpha[n] * i * dt);
            double s = sin(2 * M_PI * phase[n]);
            double drive = force > 0 ? (0.6 + 0.4 * force) : 1.0;
            dry += s * amp0[n] * decayEnv * drive;
        }
        double hi = dry - lp - resDamp * bp;
        bp += resK * hi;
        lp += resK * bp;
        double resOut = bp * resGain;
        if (trem) {
            tremPhase += P->tremHz * dt;
            if (tremPhase >= 1) tremPhase -= 1;
            double lfo = 0.5 * (1 + sin(2 * M_PI * tremPhase));
            resOut *= 1 - tremDepth + tremDepth * lfo;
        }
        double wet = dry + resOut, env = 1;
        if (i < attS) env = (double)i / attS;
        else if (i >= releaseStart) { double r = (double)(i - releaseStart) / relS; env = r >= 1 ? 0 : 1 - r; }
        if (env <= 0 && i > releaseStart) break;
        long dst = at + i;
        if (dst >= 0 && dst < NT) ac_add(bus, dst, (float)(wet * env * gain));
    }
}

// ── pop/dance/synths/fx.mjs applyWobble over the whole bus ───────────────
static void wobble(float *b, int amp, double rate, double depth, double cutoff) {
    double phase = 0, lp = 0, dt = 1 / SR;
    for (long i = 0; i < NT; i++) {
        phase += rate * dt;
        if (phase >= 1) phase -= floor(phase);
        double modUnit = (sin(phase * 2 * M_PI) + 1) * 0.5;
        if (amp) b[i] = (float)(b[i] * (1 - depth + depth * modUnit));
        else {
            double minCut = cutoff * (1 - depth);
            double c = minCut + (cutoff - minCut) * modUnit;
            double rc = 1 / (2 * M_PI * fmax(20, c));
            double a = dt / (rc + dt);
            lp += a * (b[i] - lp);
            b[i] = (float)lp;
        }
    }
}

static int soloed(const float *src) {
    if (!solo) return 0;
    for (int i = 0; i < nbus; i++) if (buses[i].b == src) {
        size_t n = strlen(buses[i].name);
        for (const char *p = solo; (p = strstr(p, buses[i].name)); p += n)
            if ((p == solo || p[-1] == ',') && (p[n] == ',' || p[n] == 0)) return 1;
    }
    return 0;
}

// one RBJ biquad over a bus: peak / high shelf / low shelf (dB, q) or a 12 dB high- or low-pass (q)
static void eq(float *b, const char *type, double hz, double dB, double q) {
    double A = pow(10, dB / 40), w = 2 * M_PI * hz / SR, c = cos(w), al = sin(w) / (2 * q);
    double b0, b1, b2, a0, a1, a2;
    if (!strcmp(type, "peak")) { b0 = 1 + al * A; b1 = -2 * c; b2 = 1 - al * A; a0 = 1 + al / A; a1 = -2 * c; a2 = 1 - al / A; }
    else if (!strcmp(type, "hshelf")) { double s2 = 2 * sqrt(A) * al;
        b0 = A * ((A + 1) + (A - 1) * c + s2); b1 = -2 * A * ((A - 1) + (A + 1) * c); b2 = A * ((A + 1) + (A - 1) * c - s2);
        a0 = (A + 1) - (A - 1) * c + s2; a1 = 2 * ((A - 1) - (A + 1) * c); a2 = (A + 1) - (A - 1) * c - s2; }
    else if (!strcmp(type, "lshelf")) { double s2 = 2 * sqrt(A) * al;
        b0 = A * ((A + 1) - (A - 1) * c + s2); b1 = 2 * A * ((A - 1) - (A + 1) * c); b2 = A * ((A + 1) - (A - 1) * c - s2);
        a0 = (A + 1) + (A - 1) * c + s2; a1 = -2 * ((A - 1) + (A + 1) * c); a2 = (A + 1) + (A - 1) * c - s2; }
    else if (!strcmp(type, "hp")) { b0 = (1 + c) / 2; b1 = -(1 + c); b2 = (1 + c) / 2; a0 = 1 + al; a1 = -2 * c; a2 = 1 - al; }
    else if (!strcmp(type, "lp")) { b0 = (1 - c) / 2; b1 = 1 - c; b2 = (1 - c) / 2; a0 = 1 + al; a1 = -2 * c; a2 = 1 - al; }
    else { ac_die("unknown eq type", type); return; }
    b0 /= a0; b1 /= a0; b2 /= a0; a1 /= a0; a2 /= a0;
    double x1 = 0, x2 = 0, y1 = 0, y2 = 0;
    for (long i = 0; i < NT; i++) {
        double x = b[i], y = b0 * x + b1 * x1 + b2 * x2 - a1 * y1 - a2 * y2;
        x2 = x1; x1 = x; y2 = y1; y1 = y; b[i] = (float)y;
    }
}

// ── gain curves ──────────────────────────────────────────────────────────
static Stage *stage_of(const char *key) {
    for (int i = 0; i < nstage; i++) if (!strcmp(stages[i].key, key)) return &stages[i];
    ac_die("unknown stage", key); return NULL;
}
// per-bar gain, ramped over a beat from the bar before (stored as float, as the JS env was)
static float stage_at(const Stage *s, long i) {
    double t = i / SR;
    long bar = (long)fmin(s->n - 1, floor(t / BAR));
    long into = i - (long)floor(bar * BAR * SR);
    long ramp = (long)floor(BEAT * SR);
    double cur = s->g[bar], prev = bar > 0 ? s->g[bar - 1] : cur;
    return (float)(into < ramp ? prev + (cur - prev) * ((double)into / ramp) : cur);
}
typedef enum { C_NONE, C_PUMP, C_PUMPVOX, C_VOXDUCK, C_PUMPVOXDUCK, C_PUMPLIGHT, C_PUMPLIGHTVOX, C_HAMMER, C_PUMPHAMMER } Curve;
typedef struct { const Stage *stage; Curve curve; int any; } Gain;
static Curve curve_of(const char *name) {
    if (!strcmp(name, "-")) return C_NONE;
    if (!strcmp(name, "pump")) return C_PUMP;
    if (!strcmp(name, "pumpvox")) return C_PUMPVOX;
    if (!strcmp(name, "voxduck")) return C_VOXDUCK;
    if (!strcmp(name, "pumpvoxduck")) return C_PUMPVOXDUCK;
    if (!strcmp(name, "pumplight")) return C_PUMPLIGHT;
    if (!strcmp(name, "pumplightvox")) return C_PUMPLIGHTVOX;
    if (!strcmp(name, "hammer")) return C_HAMMER;
    if (!strcmp(name, "pumphammer")) return C_PUMPHAMMER;
    ac_die("unknown gain curve", name); return C_NONE;
}
static Gain gain_of(const char *tag) {
    Gain g = { NULL, C_NONE, 0 };
    if (!strcmp(tag, "-")) return g;
    g.any = 1;
    const char *bar = strchr(tag, '|');
    if (bar) {
        char key[32]; size_t k = (size_t)(bar - tag);
        if (k >= sizeof key) ac_die("stage key too long", tag);
        memcpy(key, tag, k); key[k] = 0;
        g.stage = stage_of(key);
        g.curve = curve_of(bar + 1);
    } else g.curve = curve_of(tag);
    return g;
}
static double curve_at(Curve c, long i) {
    switch (c) {
    case C_PUMP: return duck[i];
    case C_PUMPVOX: return duck[i] * (1 - 0.35 * fo[i]);
    case C_VOXDUCK: return 1 - 0.3 * fo[i];
    case C_PUMPVOXDUCK: return (double)duck[i] * (1 - 0.3 * fo[i]);
    case C_PUMPLIGHT: return 1 - (1 - duck[i]) * 0.5;     // the voice breathing with the kick, half as deep
    case C_PUMPLIGHTVOX: return (1 - (1 - duck[i]) * 0.5) * (1 - 0.22 * fo[i]);   // …and a little out of his way while he sings
    case C_HAMMER: return hduck[i];                        // the voice pressed by the piano's hammers
    case C_PUMPHAMMER: return (double)duck[i] * hduck[i];
    default: return 1;
    }
}
static double gain_at(const Gain *g, long i) {
    if (!g->any) return 1;
    if (g->stage) return g->curve == C_NONE ? stage_at(g->stage, i) : stage_at(g->stage, i) * curve_at(g->curve, i);
    return curve_at(g->curve, i);
}

// the follower: how hard the voice is singing, 0..1 against its own 98th percentile
static int cmp_float(const void *a, const void *b) { float x = *(const float *)a, y = *(const float *)b; return (x > y) - (x < y); }
static void follower(void) {
    if (foReady) return;
    foReady = 1;
    const float *vox = bus_of("vox");
    double atk = 1 - exp(-1 / (0.015 * SR)), rel = 1 - exp(-1 / (0.25 * SR)), f = 0;
    for (long i = 0; i < NT; i++) {
        double e = fabs(vox[i]);
        f += (e > f ? atk : rel) * (e - f); fo[i] = (float)f;
    }
    float *nz = ac_alloc(NT / 16 + 1, sizeof(float)); long n = 0;
    for (long i = 0; i < NT; i += 16) if (fo[i] > 1e-5) nz[n++] = fo[i];
    qsort(nz, n, sizeof(float), cmp_float);
    double p98 = n ? nz[(long)floor(n * 0.98)] : 0;
    if (!p98) p98 = 1;
    for (long i = 0; i < NT; i++) fo[i] = (float)fmin(1, fo[i] / p98);
    free(nz);
}

// ── the stage ────────────────────────────────────────────────────────────
static void place(const float *src, double deg, double depth, double gain, const char *tag, double sideAmt) {
    follower();
    Gain g = gain_of(tag);
    const int so = soloed(src);
    const float *m = src; float *filtered = NULL;
    if (depth > 0) {
        double a = 1 - exp(-2 * M_PI * (9000 - 6500 * depth) / SR), acc = 0;
        filtered = ac_alloc(NT, sizeof(float));
        for (long i = 0; i < NT; i++) { acc += a * (src[i] - acc); filtered[i] = (float)acc; }
        m = filtered; gain *= 1 - 0.25 * depth;
    }
    double pan = fmax(-1, fmin(1, deg / 40));
    double a = (M_PI / 4) * (1 + pan), gl = cos(a), gr = sin(a);
    double az = pan * 1.2;
    long itd = ac_round(0.00027 * SR * sin(az));
    double shadow = 0.35 * sin(az);
    for (long i = 0; i < NT; i++) {
        double e = gain * gain_at(&g, i);
        double v = m[i] * e;
        ac_add(L, i, v * gl); ac_add(R, i, v * gr);
        if (so) { ac_add(SL, i, v * gl); ac_add(SRt, i, v * gr); }
        if (sideAmt != 0) {
            long li = i + itd, ri = i - itd;
            double l = li >= 0 && li < NT ? v * (1 - shadow) : 0;
            double r = ri >= 0 && ri < NT ? v * (1 + shadow) : 0;
            ac_add(sideB, i, 0.5 * (l - r) * sideAmt);
            if (so) ac_add(sideS, i, 0.5 * (l - r) * sideAmt);
        }
    }
    free(filtered);
}
static void orbit(const float *src, double rate, double depthDeg, double gain, const char *tag, double sideAmt, double phase) {
    follower();
    Gain g = gain_of(tag);
    const int so = soloed(src);
    for (long i = 0; i < NT; i++) {
        double e = gain * gain_at(&g, i);
        double v = src[i] * e;
        if (v == 0) continue;
        double pan = (depthDeg / 40) * sin(2 * M_PI * rate * ((double)i / SR) + phase);
        double a = (M_PI / 4) * (1 + pan);
        ac_add(L, i, v * cos(a)); ac_add(R, i, v * sin(a));
        if (sideAmt != 0) ac_add(sideB, i, 0.5 * v * -sin(pan * 1.2) * 0.35 * sideAmt);
        if (so) { ac_add(SL, i, v * cos(a)); ac_add(SRt, i, v * sin(a)); if (sideAmt != 0) ac_add(sideS, i, 0.5 * v * -sin(pan * 1.2) * 0.35 * sideAmt); }
    }
}
static double rms(const float *a) {
    double s = 0; long n = 0;
    for (long i = 0; i < NT; i++) if (fabs(a[i]) > 1e-4) { s += (double)a[i] * a[i]; n++; }
    return sqrt(s / fmax(1, n));
}
// the voice against the band: lead in front, its church either side, the choir wide
static double lead_gain = 0;   // vg, kept for `seat`
static void voice(int plain, int vl, const char *leadCurve, double cap, int wide) {
    follower();
    float *inst = ac_alloc(NT, sizeof(float));
    for (long i = 0; i < NT; i++) inst[i] = (float)(((double)L[i] + R[i]) / 2);
    double ri = rms(inst);
    free(inst);
    const float *vox = bus_of("vox"), *halo = bus_of("halo"), *choir = bus_of("choir");
    double vg = fmin(cap, (ri * (plain ? 4.4 : 3.2)) / fmax(1e-9, rms(vox)));
    lead_gain = vg;
    place(vox, 0, 0, vg, leadCurve, 0);
    place(halo, 24, vl ? 0.1 : 0.25, vg * 0.3, leadCurve, 0);
    place(halo, -24, vl ? 0.1 : 0.25, vg * 0.24, leadCurve, 0);
    double rc = rms(choir); if (rc == 0) rc = 1;
    double cg = fmin(8, (ri * (plain ? 1.2 : vl ? 1.7 : 1.3)) / fmax(1e-9, rc));
    if (wide) { place(choir, 26, 0.2, cg * 0.6, "pumpvox", 0.5); place(choir, -26, 0.2, cg * 0.6, "pumpvox", 0.5); }   // --reveal's growing choir
    else if (vl) { place(choir, 22, 0.15, cg * 0.72, "pumpvox", 0.5); place(choir, -22, 0.15, cg * 0.72, "pumpvox", 0.5); }
    else place(choir, 0, 0.3, cg, "pumpvox", 0);
    printf("voice: lead ×%.2f · choir ×%.2f\n", vg, cg);
}

static void finish(long fadeN, const char *path) {
    for (long i = 0; i < fadeN && i < NT; i++) {
        double g = (double)i / fadeN;
        L[NT - 1 - i] = (float)(L[NT - 1 - i] * g); R[NT - 1 - i] = (float)(R[NT - 1 - i] * g);
        if (solo) { SL[NT - 1 - i] = (float)(SL[NT - 1 - i] * g); SRt[NT - 1 - i] = (float)(SRt[NT - 1 - i] * g); }
    }
    float *mags = ac_alloc(NT / 4 + 1, sizeof(float)); long n = 0;
    for (long i = 0; i < NT; i += 4) { float a = fabsf(L[i]); if (a > 1e-4) mags[n++] = a; }
    qsort(mags, n, sizeof(float), cmp_float);
    double p999 = n ? mags[(long)floor(n * 0.999)] : 0;
    if (!p999) p999 = 1;
    free(mags);
    double scale = 0.85 / p999;
    float *st = ac_alloc(NT * 2, sizeof(float));
    const float *wl = solo ? SL : L, *wr = solo ? SRt : R;   // the scale is the full mix's either way
    for (long i = 0; i < NT; i++) { st[2 * i] = (float)(wl[i] * scale); st[2 * i + 1] = (float)(wr[i] * scale); }
    FILE *f = fopen(path, "wb");
    if (!f) ac_die("cannot write", path);
    fwrite(st, sizeof(float), NT * 2, f);
    fclose(f);
    free(st);
}

int main(int argc, char **argv) {
    ac_engine = "hitbaker";
    if (argc < 2) ac_die("usage: hitbaker <score>", NULL);
    FILE *f = fopen(argv[1], "r");
    if (!f) ac_die("cannot open score", argv[1]);
    solo = getenv("HB_SOLO"); if (solo && !*solo) solo = NULL;
    const char *soloOut = getenv("HB_SOLO_OUT");
    char *line = NULL; size_t cap = 0; long lineNo = 0;
    char *tok[128];
    while (getline(&line, &cap, f) > 0) {
        lineNo++;
        int nt = 0;
        for (char *p = strtok(line, " \t\r\n"); p && nt < 128; p = strtok(NULL, " \t\r\n")) tok[nt++] = p;
        if (!nt) continue;
        const char *c = tok[0];
        #define D(k) strtod(tok[k], NULL)
        if (!strcmp(c, "sr")) SR = D(1);
        else if (!strcmp(c, "frames")) {
            NT = atol(tok[1]);
            duck = ac_alloc(NT, sizeof(float)); for (long i = 0; i < NT; i++) duck[i] = 1;
            hduck = ac_alloc(NT, sizeof(float)); for (long i = 0; i < NT; i++) hduck[i] = 1;
            fo = ac_alloc(NT, sizeof(float));
            L = ac_alloc(NT, sizeof(float)); R = ac_alloc(NT, sizeof(float)); sideB = ac_alloc(NT, sizeof(float));
            if (solo) { SL = ac_alloc(NT, sizeof(float)); SRt = ac_alloc(NT, sizeof(float)); sideS = ac_alloc(NT, sizeof(float)); }
        }
        else if (!strcmp(c, "bus")) {
            if (nbus >= MAXBUS) ac_die("too many buses", NULL);
            snprintf(buses[nbus].name, sizeof buses[nbus].name, "%s", tok[1]);
            buses[nbus++].b = ac_alloc(NT, sizeof(float));
        }
        else if (!strcmp(c, "smp")) {
            long id = atol(tok[1]);
            if (id < 0 || id >= MAXSMP) ac_die("sample id out of range", tok[1]);
            load_smp(id, tok[2]);
        }
        else if (!strcmp(c, "put")) {
            float *b = bus_of(tok[1]); Smp *s = smp_of(tok[2]);
            double g = D(4);
            long a = (long)floor(D(3) * SR);
            if (a < 0 || a >= NT) continue;
            long z = a + s->n < NT ? a + s->n : NT;
            for (long j = 0; a + j < z; j++) ac_add(b, a + j, s->y[j] * g);
        }
        else if (!strcmp(c, "putf")) {
            float *b = bus_of(tok[1]); Smp *s = smp_of(tok[2]);
            double g = D(4), fadeIn = D(5), lim = D(6), fadeOut = D(7);
            long a = (long)floor(D(3) * SR);
            for (long j = 0; j < s->n && j < lim && a + j < NT; j++) {
                if (a + j < 0) continue;
                double fd = fadeIn > 0 ? fmin(j / fadeIn, 1) : 1;
                if (fadeOut > 0) fd = fmin(fd, fmax(0, (lim - j) / fadeOut));
                ac_add(b, a + j, s->y[j] * fd * g);
            }
        }
        else if (!strcmp(c, "mar")) marimba(bus_of(tok[1]), D(2), D(3), D(4), D(5), tok[6], D(7));
        else if (!strcmp(c, "sub")) {
            float *b = bus_of(tok[1]);
            double hz = D(3), tau = D(5), g = D(6); long n = atol(tok[4]);
            long at = (long)floor(D(2) * SR);
            for (long j = 0; j < n && at + j < NT; j++) {
                double s = j / SR;
                double env = fmin(s / 0.005, 1) * exp(-s / tau);
                ac_add(b, at + j, tanh(2.2 * sin(2 * M_PI * hz * s)) * env * g);
            }
        }
        else if (!strcmp(c, "sine")) {
            float *b = bus_of(tok[1]);
            long n = atol(tok[3]);
            double hz = D(4), g = D(5), atk = D(6), rel = D(7), lfo = D(8), lfoT0 = D(9), depth = D(10);
            long a = (long)floor(D(2) * SR);
            for (long j = 0; j < n && a + j < NT; j++) {
                if (a + j < 0) continue;
                double s = j / SR;
                double env = fmin(s / atk, 1) * fmin((n / SR - s) / rel, 1);
                ac_add(b, a + j, sin(2 * M_PI * hz * s) * g * env * ((1 - depth) + depth * sin(2 * M_PI * lfo * (lfoT0 + s))));
            }
        }
        else if (!strcmp(c, "wobble")) wobble(bus_of(tok[1]), !strcmp(tok[2], "amp"), D(3), D(4), D(5));
        else if (!strcmp(c, "eq")) eq(bus_of(tok[1]), tok[2], D(3), D(4), nt > 5 ? D(5) : 0.707);
        else if (!strcmp(c, "hduck")) {   // hduck <t> <depth> <tau>: one piano hammer dipping the voices
            // The dip comes in over 6 ms (a raised cosine), not in one sample. @jeffrey
            // 2026-12-06: "at 1:33-34 i hear a pop in the 'aaaaa'". An instant 11-22% gain
            // step on a held harmony vowel is a click, and the piano's soft hammer does not
            // cover it the way a kick covers its own duck.
            long at = (long)floor(D(1) * SR), win = (long)floor(0.4 * SR), atk = (long)floor(0.006 * SR);
            double depth = D(2), tau = D(3) * SR;
            for (long j = 0; j < win && at + j < NT; j++) {
                double in = j < atk ? 0.5 - 0.5 * cos(M_PI * j / atk) : 1;
                hduck[at + j] = (float)fmin(hduck[at + j], 1 - depth * in * exp(-(j < atk ? 0 : j - atk) / tau));
            }
        }
        else if (!strcmp(c, "duck")) {   // duck <t> [depth tau]: one kick's press (default 0.72 deep, 0.16 s)
            // in over 4 ms (a raised cosine), not one sample: a held voice pressed in a
            // single sample clicks wherever the kick is too soft to cover it
            long at = (long)floor(D(1) * SR), win = (long)floor(0.5 * SR), atk = (long)floor(0.004 * SR);
            double depth = nt > 2 ? D(2) : 0.72, tau = (nt > 3 ? D(3) : 0.16) * SR;
            for (long j = 0; j < win && at + j < NT; j++) {
                double in = j < atk ? 0.5 - 0.5 * cos(M_PI * j / atk) : 1;
                duck[at + j] = (float)fmin(duck[at + j], 1 - depth * in * exp(-(j < atk ? 0 : j - atk) / tau));
            }
        }
        else if (!strcmp(c, "stage")) {
            if (nstage >= MAXSTAGE) ac_die("too many stages", NULL);
            Stage *s = &stages[nstage++];
            snprintf(s->key, sizeof s->key, "%s", tok[1]);
            s->n = nt - 2; s->g = ac_alloc(s->n, sizeof(double));
            for (int k = 0; k < s->n; k++) s->g[k] = D(k + 2);
        }
        else if (!strcmp(c, "vlean")) {
            vlean = 1;
            const Stage *kick = stage_of("kick");   // no ghost pump where the kick is out
            for (long i = 0; i < NT; i++) duck[i] = (float)(1 - (1 - duck[i]) * fmin(1, stage_at(kick, i) * 1.3));
        }
        else if (!strcmp(c, "place")) place(bus_of(tok[1]), D(2), D(3), D(4), tok[5], D(6));
        else if (!strcmp(c, "orbit")) orbit(bus_of(tok[1]), D(2), D(3), D(4), tok[5], D(6), D(7));
        else if (!strcmp(c, "seat")) {   // seat <bus> <deg> <depth> <rel> <curve> <side>: a voice placed relative to the lead (after voice)
            if (lead_gain == 0) { fprintf(stderr, "seat before voice\n"); exit(1); }
            place(bus_of(tok[1]), D(2), D(3), lead_gain * D(4), tok[5], D(6));
        }
        else if (!strcmp(c, "voice"))   // voice <plain> <vlean> [leadCurve] [cap] [wide]
            voice(atoi(tok[1]), atoi(tok[2]), nt > 3 ? tok[3] : "-", nt > 4 ? D(4) : (atoi(tok[1]) ? 20 : 10),
                  nt > 5 && !strcmp(tok[5], "wide"));
        else if (!strcmp(c, "edit")) {
            // edit <bar0> <bar1> …: the release arrangement. The stereo mix becomes these bar ranges joined
            // end to end, each join a 40 ms equal-power crossfade from the outgoing bars into the bars just
            // before the incoming range (so every range keeps its own downbeat)
            long xf = (long)floor(0.04 * SR), cap2 = NT, n = 0;
            for (int pass = 0; pass < (solo ? 2 : 1); pass++) {
            float *eL = pass ? SL : L, *eR = pass ? SRt : R; n = 0;
            float *nl = ac_alloc(cap2, sizeof(float)), *nr = ac_alloc(cap2, sizeof(float));
            // an odd count of values ends with the bar the last range runs to (so composed bars
            // after it — an intro composed past the end, say — stay out of the tail)
            int pairsEnd = ((nt - 1) % 2) ? nt - 1 : nt;
            double tailBar = ((nt - 1) % 2) ? D(nt - 1) : -1;
            long prevB = -1;
            for (int k = 1; k + 1 < pairsEnd; k += 2) {
                long a = (long)floor(D(k) * BAR * SR), b = (long)fmin(NT, floor(D(k + 1) * BAR * SR));
                long ringAt = -1;
                if (k + 2 >= pairsEnd) b = tailBar > 0 ? (long)fmin(NT, floor(tailBar * BAR * SR)) : NT;   // the last range runs on through its tail
                if (n > 0 && a - xf >= 0 && n >= xf)
                    for (long j = 0; j < xf; j++) {
                        double w = (double)j / xf, go = cos(w * M_PI / 2), come = sin(w * M_PI / 2);
                        nl[n - xf + j] = (float)(nl[n - xf + j] * go + eL[a - xf + j] * come);
                        nr[n - xf + j] = (float)(nr[n - xf + j] * go + eR[a - xf + j] * come);
                    }
                // an incoming range with nothing before it (bar 0) can't be crossfaded into;
                // instead the outgoing bars' ring carries over the join, fading over 400 ms
                // (a hard cut there popped at 0:08)
                else if (n > 0 && prevB > 0) ringAt = n;
                for (long i = a; i < b && n < cap2; i++) { nl[n] = eL[i]; nr[n] = eR[i]; n++; }
                if (ringAt >= 0) {
                    long ring = (long)floor(0.4 * SR);
                    for (long j = 0; j < ring && prevB + j < NT && ringAt + j < n; j++) {
                        double g = 1 - (double)j / ring; g *= g;
                        nl[ringAt + j] += (float)(eL[prevB + j] * g); nr[ringAt + j] += (float)(eR[prevB + j] * g);
                    }
                }
                prevB = b;
            }
            free(eL); free(eR); if (pass) { SL = nl; SRt = nr; } else { L = nl; R = nr; }
            }
            NT = n;
            printf("release edit: %.1f s\n", NT / SR);
        }
        else if (!strcmp(c, "side")) {
            double lpLo = 0, lpHi = 0, sLo = 0, sHi = 0;
            double aLo = 1 - exp(-2 * M_PI * 250 / SR), aHi = 1 - exp(-2 * M_PI * 8000 / SR);
            for (long i = 0; i < NT; i++) {
                lpLo += aLo * (sideB[i] - lpLo);
                lpHi += aHi * (sideB[i] - lpHi);
                double band = (lpHi - lpLo) * 0.6 * (0.5 + 0.5 * duck[i]);
                ac_add(L, i, band); ac_add(R, i, -band);
                if (solo) {
                    sLo += aLo * (sideS[i] - sLo); sHi += aHi * (sideS[i] - sHi);
                    double sb = (sHi - sLo) * 0.6 * (0.5 + 0.5 * duck[i]);
                    ac_add(SL, i, sb); ac_add(SRt, i, -sb);
                }
            }
        }
        else if (!strcmp(c, "trim")) {
            int nb = nt - 1; double *db = ac_alloc(nb, sizeof(double));
            for (int k = 0; k < nb; k++) db[k] = D(k + 1);
            long ramp = (long)floor(BEAT * SR);
            for (long i = 0; i < NT; i++) {
                long bar = (long)fmin(nb - 1, floor(i / SR / BAR));
                long into = i - (long)floor(bar * BAR * SR);
                double cur = db[bar], prev = bar > 0 ? db[bar - 1] : cur;
                double g = pow(10, (into < ramp ? prev + (cur - prev) * ((double)into / ramp) : cur) / 20);
                L[i] = (float)(L[i] * g); R[i] = (float)(R[i] * g);
                if (solo) { SL[i] = (float)(SL[i] * g); SRt[i] = (float)(SRt[i] * g); }
            }
            free(db);
        }
        else if (!strcmp(c, "fade")) {
            long fadeN = atol(tok[1]);
            if (!fgets(line, (int)cap, f)) ac_die("fade must be followed by out", NULL);
            lineNo++;
            char *o = strtok(line, " \t\r\n"), *path = strtok(NULL, " \t\r\n");
            if (!o || strcmp(o, "out") || !path) ac_die("fade must be followed by out", NULL);
            finish(fadeN, solo && soloOut ? soloOut : path);
            printf("premaster → %s\n", path);
        }
        else { char where[64]; snprintf(where, sizeof where, "%s (line %ld)", c, lineNo); ac_die("unknown score item", where); }
        #undef D
    }
    free(line);
    fclose(f);
    (void)BPM; (void)vlean;
    return 0;
}
