// blaaclub.c — "det blå bånd (take 04) — club mix", the C engine.
//
// Prutti's tape (sack 95d, 2026-12-08): sixteen mono tracks off a 16-track,
// one take at 112.3 BPM. @jeffrey: "maybe we can make a club mix · that
// realigns and grid everything · keeps it super berlin pumpy simple · and
// nice bachian counterpoint from our papers platter wisdom" · "in c right?
// like our other /pop renderers · we should be able to re-use all that work".
//
// So the deal is loner v4's: bin/grid.py owns everything WORLD — it warps
// all the stems onto one strict grid (one rubberband timemap, so the tape's
// tracks stay locked to each other), reads a triad per bar, solves the
// counterpoint and writes c/blaa-chart.h. This file IS the score, and its
// voices and rooms are lonerremix.c's, spliced in unchanged (kick, clap,
// airhat, pad, bass, pluck, duck_env, the dub delay, the Schroeder pair,
// the vocal chain), so a fix to the fleet's kick is a fix here too.
//
//   FLOOR     Four on it; offbeat open air-hat; clap 2 & 4. Strict.
//   PUMP      Berlin, not polite: the band ducks 0.62 on every kick and
//             recovers inside the beat; the voices duck 0.34. Drums never duck.
//   SUB       offbeat 8ths on the bar's root, from the chart's chords.
//   THE TAPE  every track as played, warped not edited: the band on the
//             music bus, vox1–3 and the kor pair on the vox bus.
//   COUNTERPOINT the chart's soprano (grid.py, Bach shelf digests 02 + 06),
//             on the pluck. In the drop it is joined by itself an octave
//             down two bars later — a canon at the octave, which grid.py
//             made the line pass before it was chosen.
//
// Form, at CHART_BPM:
//   INTRO   0–16       kick from bar 0, hat from 4, sub from 8
//   TAPE    16–BRK     the take, pumping
//   BREAK   BRK–+8     kick out: the voices, a pad on the chords, the line alone
//   DROP    +8–+24     everything, and the canon
//   TAPE    …–end      the rest of the take
//   OUT     16 bars    floor, sub and the line finish it; fade over the last 8
//
// Build:  bash pop/blaabaand/c/build.sh
// Run:    STEMS=<session>/club pop/blaabaand/c/blaaclub   # → pop/blaabaand/out/blaa-club-full.wav
//         then bash pop/blaabaand/c/cut.sh

#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "blaa-chart.h"

#define SR CHART_SR
#define TAU 6.283185307179586
static const double BPM = CHART_BPM;
static const double TONIC = 440.0;        // hz_of(st): st = MIDI − 69
static double BEAT, BAR;
static long N;
#define LANE "pop/blaabaand"
#define INTRO 16
#define OUTRO 16
static int BRK;                           // first bar of the break, on an 8-bar line
static int TOTAL;

static float *drumsL, *drumsR, *musicL, *musicR, *voxL, *voxR;
static float *bassL, *bassR;
static float *sideV, *sideB, *dlySend, *rvbSend;
static const double VOXG = 0.9;

static double at(double bar) { return bar * BAR; }
static double hz_of(double st) { return TONIC * pow(2.0, st / 12.0); }
#define MAX_KICKS 4096
static double kickT[MAX_KICKS]; static int kickN = 0;
static const double KSAT_24 = 0.983674092938487; // tanh(2.4)
static uint32_t nseed = 20261208u;
typedef struct { long itd; double gl, gr; } Spatial;
#define BUS_DRUMS 0
#define BUS_MUSIC 1
#define BUS_VOX 2
#define BUS_BASS 3

// ── the fleet's voices and plumbing, from loner/c/lonerremix.c ─────────
static double clampd(double v, double a, double b) { return v < a ? a : v > b ? b : v; }
static double smoothstep(double u) { return u <= 0 ? 0 : u >= 1 ? 1 : u * u * (3 - 2 * u); }

static double tail_fade(long i, long n) {
    double u = (double)(n - 1 - i) / (0.010 * SR);
    return u >= 1 ? 1 : u <= 0 ? 0 : u * u * (3 - 2 * u);
}

static double nrnd(void) {
    nseed ^= nseed << 13; nseed ^= nseed >> 17; nseed ^= nseed << 5;
    return (nseed / 4294967296.0) * 2 - 1;
}

static Spatial spatial(double az) {
    Spatial s;
    s.itd = lround(0.00027 * SR * sin(az));
    double shadow = 0.35 * sin(az);
    s.gl = 1 - shadow; s.gr = 1 + shadow;
    return s;
}

static void emit(int bus, long i, double mono, double pan, const Spatial *sp,
                 double sideAmt, double dly, double rvb) {
    if (i < 0 || i >= N) return;
    double a = (M_PI / 4) * (1 + pan), cl = cos(a), cr = sin(a);
    if (bus == 0) { drumsL[i] += mono * cl; drumsR[i] += mono * cr; }
    else if (bus == 2) { voxL[i] += mono * cl; voxR[i] += mono * cr; }
    else if (bus == 3) { bassL[i] += mono * cl; bassR[i] += mono * cr; }
    else { musicL[i] += mono * cl; musicR[i] += mono * cr; }
    if (dly) dlySend[i] += mono * dly;
    if (rvb) rvbSend[i] += mono * rvb;
    if (sp && sideAmt) {
        long li = i + sp->itd, ri = i - sp->itd;
        double l = (li >= 0 && li < N) ? mono * sp->gl : 0;
        double r = (ri >= 0 && ri < N) ? mono * sp->gr : 0;
        double s = 0.5 * (l - r) * sideAmt;
        if (bus == 2) sideV[i] += s; else sideB[i] += s;
    }
}

static float *load_wav_mono(const char *path, long *out_n, int *out_sr) {
    FILE *f = fopen(path, "rb"); if (!f) return NULL;
    fseek(f, 0, SEEK_END); long sz = ftell(f); fseek(f, 0, SEEK_SET);
    uint8_t *buf = (uint8_t *)malloc(sz);
    if (!buf || (long)fread(buf, 1, sz, f) != sz) { fclose(f); free(buf); return NULL; }
    fclose(f);
    if (sz < 12 || memcmp(buf, "RIFF", 4) || memcmp(buf + 8, "WAVE", 4)) { free(buf); return NULL; }
    long p = 12; int fmt = 1, channels = 1, bits = 16; uint32_t rate = SR;
    long dOff = 0, dLen = 0;
    while (p + 8 <= sz) {
        uint32_t s = (uint32_t)buf[p+4] | (uint32_t)buf[p+5] << 8 | (uint32_t)buf[p+6] << 16 | (uint32_t)buf[p+7] << 24;
        if (!memcmp(buf + p, "fmt ", 4)) {
            fmt = buf[p+8] | (buf[p+9] << 8); channels = buf[p+10] | (buf[p+11] << 8);
            rate = (uint32_t)buf[p+12] | (uint32_t)buf[p+13] << 8 | (uint32_t)buf[p+14] << 16 | (uint32_t)buf[p+15] << 24;
            bits = buf[p+22] | (buf[p+23] << 8);
        } else if (!memcmp(buf + p, "data", 4)) { dOff = p + 8; dLen = s; break; }
        p += 8 + s + (s & 1);
    }
    if (!channels || !bits || !dOff) { free(buf); return NULL; }
    const int bps = bits / 8, fb = bps * channels;
    const long frames = dLen / fb;
    float *mono = (float *)malloc(frames * sizeof(float));
    for (long i = 0; i < frames; i++) {
        double acc = 0;
        for (int c = 0; c < channels; c++) {
            const long o = dOff + (i * channels + c) * bps;
            if (fmt == 3 && bits == 32) { float v; memcpy(&v, buf + o, 4); acc += v; }
            else if (bits == 32) { int32_t v; memcpy(&v, buf + o, 4); acc += (double)v / 2147483648.0; }
            else if (bits == 24) { int32_t v = buf[o] | (buf[o+1] << 8) | ((int32_t)(int8_t)buf[o+2] << 16); acc += (double)v / 8388608.0; }
            else { int16_t v; memcpy(&v, buf + o, 2); acc += (double)v / 32768.0; }
        }
        mono[i] = (float)(acc / channels);
    }
    free(buf);
    *out_n = frames; *out_sr = (int)rate;
    return mono;
}

static void write_wav_f32_stereo(const char *path, const float *L, const float *R, long n) {
    FILE *f = fopen(path, "wb");
    if (!f) { fprintf(stderr, "! cannot write %s\n", path); exit(1); }
    uint32_t dsz = (uint32_t)(n * 8), riff = 36 + dsz, sr = SR, br = SR * 8, fsz = 16;
    uint16_t fmt = 3, ch = 2, ba = 8, bits = 32;
    fwrite("RIFF", 1, 4, f); fwrite(&riff, 4, 1, f); fwrite("WAVE", 1, 4, f);
    fwrite("fmt ", 1, 4, f); fwrite(&fsz, 4, 1, f);
    fwrite(&fmt, 2, 1, f); fwrite(&ch, 2, 1, f); fwrite(&sr, 4, 1, f);
    fwrite(&br, 4, 1, f); fwrite(&ba, 2, 1, f); fwrite(&bits, 2, 1, f);
    fwrite("data", 1, 4, f); fwrite(&dsz, 4, 1, f);
    float *inter = (float *)malloc(n * 2 * sizeof(float));
    for (long i = 0; i < n; i++) { inter[i*2] = L[i]; inter[i*2+1] = R[i]; }
    fwrite(inter, sizeof(float), n * 2, f);
    free(inter); fclose(f);
}

static void kick(double t, double gain) {
    if (kickN < MAX_KICKS) kickT[kickN++] = t;
    long n = lround(0.46 * SR), i0 = lround(t * SR);   // room for the tail
    double ph = 0, sub = 0, knk = 0;
    for (long i = 0; i < n; i++) {
        double u = i / (double)SR;
        // DEEPER — @jeffrey: "maybe a deeper kick". The body used to bottom
        // out at 50 Hz and get there in 17 ms; it now falls to 38 and takes
        // its time about it, which is what a big kick actually is — not
        // more level down low but longer SPENT down low. The sub under it
        // drops from 45 to 36 Hz and rings twice as long. The knock and the
        // click are untouched: they are what carries the kick on a laptop
        // speaker, and none of this is audible there at all.
        // …AND DEEP FROM THE FIRST SAMPLE — @jeffrey: "it should be deeper
        // especially at the beginnign". Measured, the old attack was not
        // deep at all: over its first 25 ms only 5% of the energy sat
        // under 60 Hz, with 63% at 60–150 and 31% above that. All the low
        // end was in the TAIL. A pitch envelope starting at 180 Hz means
        // the sound you hear land is a midrange thump and the depth only
        // catches up afterwards, which reads as sharp however gently the
        // click is treated. It now starts at 112 and settles to 34.
        double f = 34 + 78 * exp(-u * 30);
        ph += (TAU * f) / SR;
        sub += (TAU * 36) / SR;
        knk += (TAU * 300) / SR;
        // TOO SHARP — @jeffrey. Three things were making the edge, and all
        // three were deliberate once: the drive was pushed to 3.8 (nearly
        // a square wave) and the click to 0.30 back when the brief was
        // "can the kick be harder · so i can hear it better on laptop
        // speakers with the AC on lol". That kick had to fight; this one
        // does not — it is deep now, and a deep kick with a square top is
        // just a click sitting on a note.
        //
        // So the drive comes back to 2.4, where the saturation is adding
        // harmonics rather than corners; the click drops to a third and
        // moves down an octave, from 2.4/4.3 kHz to 1.5/2.7; and the
        // attack takes 2.2 ms instead of 0.8, which is the difference
        // between a beater and a spike. The knock stays — that is the part
        // a laptop can actually reproduce.
        double env = (0.6 * exp(-u * 30) + 0.5 * exp(-u * 9)) * fmin(1, u / 0.0022);
        double body = tanh(sin(ph) * env * 2.4) / KSAT_24;
        // the sub is at full from sample zero — it is the only part of the
        // kick that is already low when the hit arrives
        double low = sin(sub) * exp(-u * 3.2) * 0.52;
        double knock = sin(knk) * exp(-u * 95) * 0.17;   // ~10 ms at 300 Hz
        double click = exp(-u * 150) * 0.10 *
                       (sin(TAU * 1500 * u) + 0.7 * sin(TAU * 2700 * u));
        emit(BUS_DRUMS, i0 + i,
             (body + low + knock + click) * 0.86 * gain * tail_fade(i, n),
             0, NULL, 0, 0, 0);
    }
}

static void clap(double t, double gain, double pan) {
    long n = lround(0.22 * SR), i0 = lround(t * SR);
    Spatial sp = spatial(pan * 1.2);
    double bp = 0, bp2 = 0;
    double k = 1 - exp((-TAU * 3000) / SR), k2 = 1 - exp((-TAU * 1100) / SR);
    for (long i = 0; i < n; i++) {
        double u = i / (double)SR;
        double w = nrnd();
        bp += k * (w - bp); bp2 += k2 * (w - bp2);
        double env = 0;
        for (int b = 0; b < 3; b++) {
            double dt = u - b * 0.011;
            if (dt > 0) env += exp(-dt * (b == 2 ? 26 : 90)) * (b == 2 ? 1.0 : 0.6);
        }
        double s = tanh((bp - bp2) * 2.1 * env);
        emit(BUS_DRUMS, i0 + i, s * 0.46 * gain * fmin(1, u / 0.001) * tail_fade(i, n),
             pan, &sp, 0.35, 0, 0.06);
    }
}

static void airhat(double t, double gain, double pan, int open) {
    double ring = open ? 0.38 : 0.14;
    double decay = open ? 7.0 : 24.0;
    long n = lround(ring * SR), i0 = lround(t * SR);
    Spatial sp = spatial(pan * 1.2);
    double bp = 0, bp2 = 0;
    double k = 1 - exp((-TAU * (open ? 9200 : 10500)) / SR);
    double k2 = 1 - exp((-TAU * 7200) / SR);
    for (long i = 0; i < n; i++) {
        double u = i / (double)SR;
        double w = nrnd();
        bp += k * (w - bp); bp2 += k2 * (w - bp2);
        emit(BUS_DRUMS, i0 + i,
             (bp - bp2) * exp(-u * decay) * 1.1 * gain * (open ? 0.86 : 1.0)
             * tail_fade(i, n),
             pan, &sp, 0.45, 0, open ? 0.10 : 0.03);
    }
}

static void pad(double t, const double *sts, int nst, double dur, double gain,
                double attack, double pan, double side, double dly, double dark) {
    long n = lround((dur + 0.9) * SR), i0 = lround(t * SR);
    Spatial sp = spatial(pan * 1.2);
    double ph[6][2], drift[6];
    for (int v = 0; v < nst; v++) {
        ph[v][0] = fmod(t * 7 + v * 2.39, 1.0) * TAU;
        ph[v][1] = fmod(t * 3 + v * 1.17, 1.0) * TAU;
        drift[v] = 0.055 + 0.02 * v;
    }
    double lp = 0;
    for (long i = 0; i < n; i++) {
        double u = i / (double)SR;
        double wall = (i0 + i) / (double)SR;
        double wow = 0.0023 * sin(TAU * 0.38 * wall) + 0.0011 * sin(TAU * 0.11 * wall + 1.7);
        double s = 0;
        for (int v = 0; v < nst; v++) {
            double f = hz_of(sts[v]) * (1 + wow + 0.0007 * sin(TAU * drift[v] * wall + v * 2.1));
            ph[v][0] += (TAU * f) / SR;
            ph[v][1] += (TAU * f * 1.0028) / SR;
            s += sin(ph[v][0]) + 0.62 * sin(ph[v][1]);
        }
        s /= nst * 1.62;
        lp += (1 - dark) * 0.32 * (s - lp);
        double env = smoothstep(u / attack);
        if (u > dur) env *= fmax(0, 1 - (u - dur) / 0.9);
        emit(BUS_MUSIC, i0 + i, lp * env * gain * tail_fade(i, n), pan, &sp, side, dly, 0);
    }
}

static void bass(double t, double st, double dur, double gain, double attack) {
    long n = lround((dur + 0.16) * SR), i0 = lround(t * SR);
    double f = hz_of(st);
    double p1 = 0, p2 = 0, p3 = 0, lp = 0;
    for (long i = 0; i < n; i++) {
        double u = i / (double)SR;
        p1 += (TAU * f) / SR; p2 += (TAU * f * 0.5) / SR; p3 += (TAU * f * 2) / SR;
        double env = smoothstep(u / attack);
        if (u > dur) env *= fmax(0, 1 - (u - dur) / 0.16);
        double s = sin(p1) + 0.48 * sin(p2) + 0.07 * sin(p3);
        lp += 0.42 * (s - lp);
        emit(BUS_BASS, i0 + i, lp * 0.38 * env * gain * tail_fade(i, n), 0, NULL, 0, 0, 0);
    }
}

static void pluck(double t, double st, double dur, double gain, double pan) {
    double ring = fmin(dur * 1.15 + 0.25, 1.6);
    long n = lround(ring * SR), i0 = lround(t * SR);
    Spatial sp = spatial(pan * 1.2);
    double f = hz_of(st);
    double p1 = 0, p2 = 0, p3 = 0;
    for (long i = 0; i < n; i++) {
        double u = i / (double)SR;
        p1 += (TAU * f) / SR;
        p2 += (TAU * f * 1.003) / SR;
        p3 += (TAU * f * 2.7) / SR;
        double env = fmin(1, u / 0.006) * exp(-u * (3.4 / ring));
        double s = (sin(p1) + 0.85 * sin(p2)) * 0.5 + 0.22 * sin(p3) * exp(-u * 11);
        emit(BUS_MUSIC, i0 + i, s * 0.30 * env * gain * tail_fade(i, n),
             pan, &sp, 0.55, 0.22, 0);
    }
}

static float *duck_env(double depth, double atk, double rel) {
    float *e = (float *)malloc(N * sizeof(float));
    for (long i = 0; i < N; i++) e[i] = 1;
    long pre = lround(0.010 * SR);
    for (int k = 0; k < kickN; k++) {
        long i0 = lround(kickT[k] * SR) - pre;
        long span = pre + lround((atk + rel) * SR);
        for (long i = 0; i < span; i++) {
            long j = i0 + i;
            if (j < 0) continue;
            if (j >= N) break;
            double dt = i / (double)SR - 0.010;
            double g;
            if (dt < atk) g = 1 - depth * clampd((dt + 0.010) / (0.010 + atk), 0, 1);
            else { double u = clampd((dt - atk) / rel, 0, 1); g = (1 - depth) + depth * smoothstep(u); }
            if (g < e[j]) e[j] = (float)g;
        }
    }
    return e;
}


// ── the score ─────────────────────────────────────────────────────────
static int in_break(int bar) { return bar >= BRK && bar < BRK + 8; }
static int in_drop(int bar) { return bar >= BRK + 8 && bar < BRK + 24; }
static int song_bar(int bar) {           // the chart bar under a club bar
    int b = bar - INTRO;
    return b < 0 ? 0 : b >= CHART_BARS ? CHART_BARS - 1 : b;
}
static int kick_on(int bar) { return !in_break(bar) && bar < TOTAL - 2; }
// the bar's root as a bass pitch, C2..B2 (MIDI 36–47), as st from A4
static double root_st(int bar) { return 36 + CHART_ROOT[song_bar(bar)] - 69; }

static void floor_bar(int bar) {
    double t0 = at(bar);
    if (!kick_on(bar)) return;
    for (int q = 0; q < 4; q++) {
        kick(t0 + q * BEAT, 1.0);
        if (bar >= 4) airhat(t0 + (q + 0.5) * BEAT, 0.42, 0.18, 1);
        if (bar >= INTRO && bar < TOTAL - 8 && (q == 1 || q == 3)) clap(t0 + q * BEAT, 0.8, -0.05);
    }
}
static void sub_bar(int bar) {
    if (bar < 8 || in_break(bar) || bar >= TOTAL - 4) return;
    for (int q = 0; q < 4; q++)
        bass(at(bar) + (q + 0.5) * BEAT, root_st(bar), BEAT * 0.42, 1.25, 0.004);
}
// the line: two notes a bar from the chart; `delayBars` and `oct` make the canon
static void line_bar(int bar, int delayBars, int oct, double gain, double pan) {
    int src = song_bar(bar - delayBars);
    if (bar - delayBars - INTRO < 0) return;
    for (int h = 0; h < 2; h++) {
        double st = CHART_CP[src * 2 + h] - 69 + oct;
        pluck(at(bar) + h * 2 * BEAT, st, 2 * BEAT, gain, pan);
    }
}
static void chord_pad(int bar) {
    int b = song_bar(bar), r = CHART_ROOT[b];
    double sts[3] = { 48 + r - 69, 48 + r + (CHART_MINOR[b] ? 3 : 4) - 69, 48 + r + 7 - 69 };
    pad(at(bar), sts, 3, BAR, 0.55, 0.4, 0, 0.5, 0.12, 0.35);
}

// the tape: one gridded stem onto a bus, its first downbeat on bar INTRO
static void place_stem(const char *dir, const char *name, int bus, double pan, double gain,
                       double rvb, int breakOnly) {
    char p[1024]; snprintf(p, sizeof p, "%s/%s.grid.wav", dir, name);
    long n; int sr;
    float *s = load_wav_mono(p, &n, &sr);
    if (!s) { fprintf(stderr, "! no stem %s\n", p); exit(1); }
    if (sr != SR) { fprintf(stderr, "! %s is %d Hz, engine is %d\n", p, sr, SR); exit(1); }
    long off = lround((at(INTRO) - CHART_FIRST_DOWNBEAT) * SR);
    Spatial sp = spatial(pan * 1.2);
    for (long i = 0; i < n; i++) {
        long j = off + i;
        if (j < 0 || j >= N) continue;
        int bar = (int)(j / (BAR * SR));
        // the band sits the break out; the voices carry it
        double g = gain;
        if (in_break(bar)) g *= breakOnly ? 1.0 : 0.0;
        else if (breakOnly < 0) g = 0;   // break-only material
        // 2 ms raised-cosine edges at the break's walls, so nothing clicks
        double wall = fmin(fabs(j - at(BRK) * SR), fabs(j - at(BRK + 8) * SR)) / (0.002 * SR);
        if (!breakOnly && wall < 1) g *= smoothstep(wall);
        if (g) emit(bus, j, s[i] * g, pan, &sp, 0.3, 0, rvb);
    }
    free(s);
}

// ═══ main ══════════════════════════════════════════════════════════════
int main(void) {
    const char *dir = getenv("STEMS");
    if (!dir) dir = "club";
    BEAT = 60.0 / BPM; BAR = 4 * BEAT;
    BRK = INTRO + (CHART_BARS / 2 / 8) * 8;
    TOTAL = INTRO + CHART_BARS + OUTRO;
    N = lround((at(TOTAL) + 4.0) * SR);
    drumsL = calloc(N, 4); drumsR = calloc(N, 4); musicL = calloc(N, 4); musicR = calloc(N, 4);
    voxL = calloc(N, 4); voxR = calloc(N, 4); bassL = calloc(N, 4); bassR = calloc(N, 4);
    sideV = calloc(N, 4); sideB = calloc(N, 4);
    dlySend = calloc(N, 4); rvbSend = calloc(N, 4);
    printf("# blå bånd club — %.2f BPM, %d bars (%d of tape), break at %d, %.1f s\n",
           BPM, TOTAL, CHART_BARS, BRK, at(TOTAL));

    // the tape
    static const struct { const char *n; int bus; double pan, gain, rvb; } T[] = {
        {"track_l", BUS_MUSIC, -0.7, 0.95, 0.00}, {"track_r", BUS_MUSIC, 0.7, 0.95, 0.00},
        {"inst1", BUS_MUSIC, -0.35, 0.85, 0.02}, {"inst2", BUS_MUSIC, 0.35, 0.85, 0.02},
        {"inst3", BUS_MUSIC, -0.15, 0.85, 0.02}, {"inst4", BUS_MUSIC, 0.15, 0.85, 0.02},
        {"inst5", BUS_MUSIC, -0.5, 0.85, 0.02}, {"inst6", BUS_MUSIC, 0.5, 0.85, 0.02},
        {"x_l", BUS_MUSIC, -0.9, 0.35, 0.05}, {"x_r", BUS_MUSIC, 0.9, 0.35, 0.05},
    };
    static const struct { const char *n; double pan, gain, rvb; } V[] = {
        {"vox1", 0.0, 1.10, 0.10}, {"vox3", 0.08, 1.00, 0.10}, {"vox2", -0.2, 0.60, 0.14},
        {"kor_l", -0.6, 0.80, 0.16}, {"kor_r", 0.6, 0.80, 0.16},
    };
    for (size_t k = 0; k < sizeof T / sizeof *T; k++) place_stem(dir, T[k].n, T[k].bus, T[k].pan, T[k].gain, T[k].rvb, 0);
    for (size_t k = 0; k < sizeof V / sizeof *V; k++) place_stem(dir, V[k].n, BUS_VOX, V[k].pan, V[k].gain, V[k].rvb, 1);

    // the club
    for (int bar = 0; bar < TOTAL; bar++) {
        floor_bar(bar);
        sub_bar(bar);
        if (in_break(bar)) { chord_pad(bar); line_bar(bar, 0, 0, 0.9, 0.0); }
        if (in_drop(bar)) { line_bar(bar, 0, 0, 0.75, 0.25); line_bar(bar, 2, -12, 0.75, -0.25); }
        if (bar >= INTRO + CHART_BARS) line_bar(bar, 0, 0, 0.8, 0.1);
    }

    // ── dub delay — dotted 8th, damped cross-feedback (v1's) ───────────
    {
        long D = lround(0.75 * BEAT * SR);
        double FB = 0.38;
        double damp = 1 - exp((-TAU * 2200) / SR);
        double hpRc = 1 / (TAU * 160), hpA = hpRc / (hpRc + 1.0 / SR);
        float *bL = calloc(N + D + 1, 4), *bR = calloc(N + D + 1, 4);
        double dL = 0, dR = 0, hpL = 0, hpR = 0, pL = 0, pR = 0;
        for (long i = 0; i < N; i++) {
            double tapL = i >= D ? bL[i - D] : 0;
            double tapR = i >= D ? bR[i - D] : 0;
            dL += damp * (tapR - dL);
            dR += damp * (tapL - dR);
            bL[i] = (float)(dlySend[i] + dR * FB);
            bR[i] = (float)(dL * FB);
            hpL = hpA * (hpL + bL[i] - pL); pL = bL[i];
            hpR = hpA * (hpR + bR[i] - pR); pR = bR[i];
            musicL[i] += (float)(hpL * 0.56);
            musicR[i] += (float)(hpR * 0.56);
        }
        free(bL); free(bR);
    }
    // ── the diffuse tail — decorrelated Schroeder pair (v3's) ──────────
    {
        static const double combMsL[4] = { 44.6, 47.9, 51.5, 54.2 };
        static const int combOffR[4] = { 23, 29, 31, 37 };
        double rt60 = 3.2, dampHz = 3400.0;
        double kDamp = 1 - exp((-TAU * dampHz) / SR);
        long pre = lround(0.040 * SR);
        float *retL = calloc(N, 4), *retR = calloc(N, 4);
        for (int side = 0; side < 2; side++) {
            float *ret = side ? retR : retL;
            for (int c = 0; c < 4; c++) {
                long D = lround(combMsL[c] * 0.001 * SR) + (side ? combOffR[c] : 0);
                double g = pow(10.0, -3.0 * (D / (double)SR) / rt60);
                float *buf = calloc(N + D + 1, 4);
                double lp = 0;
                for (long i = 0; i < N; i++) {
                    double in = (i >= pre) ? rvbSend[i - pre] : 0;
                    double tap = i >= D ? buf[i - D] : 0;
                    lp += kDamp * (tap - lp);
                    buf[i] = (float)(in + lp * g);
                    ret[i] += (float)(tap * 0.25);
                }
                free(buf);
            }
            // two series allpasses, g 0.7
            static const double apMs[2] = { 22.2, 9.0 };
            for (int a = 0; a < 2; a++) {
                long D = lround(apMs[a] * 0.001 * SR) + (side ? 5 : 0);
                float *buf = calloc(N + D + 1, 4);
                for (long i = 0; i < N; i++) {
                    double x = ret[i];
                    double tap = i >= D ? buf[i - D] : 0;
                    double v = x + 0.7 * tap;
                    buf[i] = (float)v;
                    ret[i] = (float)(tap - 0.7 * v);
                }
                free(buf);
            }
            // 180 Hz high-pass on the return
            double rc = 1 / (TAU * 180), ka = rc / (rc + 1.0 / SR);
            double h = 0, prev = 0;
            for (long i = 0; i < N; i++) {
                h = ka * (h + ret[i] - prev); prev = ret[i];
                ret[i] = (float)h;
            }
        }
        for (long i = 0; i < N; i++) { voxL[i] += retL[i] * 0.34f; voxR[i] += retR[i] * 0.34f; }
        free(retL); free(retR);
    }
    // ── the pump + the mix ─────────────────────────────────────────────
    float *envBed = duck_env(0.62, 0.005, 0.19);
    float *envVox = duck_env(0.34, 0.006, 0.20);
    // ── THE VOCAL CHAIN — @jeffrey: "we need to master / treat each
    // vocal separate right?". Right. Until now the vox bus got a static
    // gain and a sidechain duck and nothing else, and her line swings 23
    // dB across one sentence — "sitting" peaks at −6, "waiting" sits at
    // −29. A single fader cannot serve both: set it for the loud words
    // and the quiet ones fall under the floor; set it for the quiet ones
    // and she shouts. So the lead gets its own compressor, linked across
    // the pair so the image does not wander, ahead of the mix and ahead
    // of the master.
    {
        const double th = 0.10;      // ≈ −20 dBFS on this bus
        const double ratio = 3.0, mk = 2.1;
        const double aA = 1 - exp(-1.0 / (0.012 * SR));   // 12 ms
        const double aR = 1 - exp(-1.0 / (0.140 * SR));   // 140 ms
        // …and a scoop where PROXIMITY lives. A voice close to a mic is
        // thick between about 150 and 800 Hz; taking some of that out is
        // what makes it read as further away, and unlike a lowpass it
        // leaves the sibilant restore alone — the /s/ that took all day to
        // find stays exactly as loud as it was.
        const double kLo = 1 - exp((-TAU * 150.0) / SR);
        const double kHi = 1 - exp((-TAU * 800.0) / SR);
        // …further back again — @jeffrey, twice now: "i think the voice
        // should be deeper in the [m]ix". Each of the three levers moves
        // together, because only moving the fader makes a quiet close
        // voice rather than a distant one: 1.02 → 0.82 direct, 0.46 → 0.58
        // room, and the proximity scoop from a third to nearly half.
        const double chest = 0.44;
        double lo[2] = {0, 0}, hi[2] = {0, 0};
        double env = 0, gr = 1, worst = 1;
        for (long i = 0; i < N; i++) {
            double d = fmax(fabs((double)voxL[i]), fabs((double)voxR[i]));
            env += (d > env ? aA : aR) * (d - env);
            double want = env > th ? (th + (env - th) / ratio) / env : 1.0;
            gr += (want < gr ? aA : aR) * (want - gr);
            if (gr < worst) worst = gr;
            double l = voxL[i] * gr * mk, r = voxR[i] * gr * mk;
            lo[0] += kLo * (l - lo[0]); hi[0] += kHi * (l - hi[0]);
            lo[1] += kLo * (r - lo[1]); hi[1] += kHi * (r - hi[1]);
            voxL[i] = (float)(l - chest * (hi[0] - lo[0]));
            voxR[i] = (float)(r - chest * (hi[1] - lo[1]));
        }
        printf("  vox comp — max %.1f dB down\n", 20 * log10(worst));
    }
    float *L = calloc(N, 4), *R = calloc(N, 4);
    double kSide = 1 - exp((-TAU * 6000) / SR);
    double sV = 0, sB = 0;
    long fadeFrom = lround(at(TOTAL - 8) * SR);
    for (long i = 0; i < N; i++) {
        sV += kSide * (sideV[i] - sV);
        sB += kSide * (sideB[i] - sB);
        double bed = envBed[i], vx = envVox[i] * VOXG;
        double l = drumsL[i] + (musicL[i] + bassL[i] + sB) * bed + (voxL[i] + sV) * vx;
        double r = drumsR[i] + (musicR[i] + bassR[i] - sB) * bed + (voxR[i] - sV) * vx;
        double fo = i < fadeFrom ? 1.0 : fmax(0, 1 - (double)(i - fadeFrom) / (N - fadeFrom));
        L[i] = (float)(l * fo); R[i] = (float)(r * fo);
    }
    double peak = 0;
    for (long i = 0; i < N; i++) peak = fmax(peak, fmax(fabs((double)L[i]), fabs((double)R[i])));
    double trim = peak > 1e-9 ? 0.92 / peak : 1.0;
    printf("# pre-master peak %.6f · linear trim %.3f\n", peak, trim);
    for (long i = 0; i < N; i++) { L[i] = (float)(L[i] * trim); R[i] = (float)(R[i] * trim); }
    char outp[512];
    snprintf(outp, sizeof outp, "%s/out/blaa-club-full.wav", LANE);
    write_wav_f32_stereo(outp, L, R, N);
    printf("✓ %s — master with: bash %s/c/cut.sh\n", outp, LANE);
    return 0;
}
