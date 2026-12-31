// gunrunmicro score.txt score.txt.f32 stems-dir|- preview.wav|-
// bake.mjs writes a sample index, the song clock and its curves, then one bus
// at a time. Keeping the kit out of the way leaves room for the three halls.
#define _DEFAULT_SOURCE
#include "../../lib/c/ac_bake.h"
#include <time.h>

static const double SR = 48000;
static int N, release, story, hasVox;
static int frames;
static AcSmp ending;
static double bpm, step;
static const double *wheel;
#include "voices.h"
#include "effects.h"
#include "room.h"
#include "print.h"
#include "mix.h"

static char buf[4096], *t[64];
static int next(FILE *f) {
    if (!fgets(buf, sizeof buf, f)) return 0;
    int n = ac_split(buf, t, 64);
    if (!n || n == 64) ac_die("bad score line", NULL);
    return n;
}
static double num(int i) { return ac_num(t[i]); }
static int is(const char *s) { return !strcmp(s, t[0]); }
static void check(int ok) { if (!ok) ac_die("bad score near", t[0]); }
static void mark(const char *stage) {
    if (getenv("GUNDRUM_PROFILE")) fprintf(stderr, "  %.3fs  %s\n", (double)clock() / CLOCKS_PER_SEC, stage);
}

int main(int argc, char **argv) {
    ac_engine = "gunrunmicro";
    if (argc != 5) ac_die("usage", "gunrunmicro score bank stems-dir|- wav|-");
    FILE *score = fopen(argv[1], "r");
    if (!score) ac_die("cannot open", argv[1]);
    long samples;
    float *bank = ac_read_f32(argv[2], &samples);
    int wheelLength = 0, end = 0, drums = 1, first = 0, n;
    long pos = 0;
    double target = 0;
    Voice *v = NULL;
    float *dyn = NULL;
    while ((n = next(score))) {
        if (is("wheel")) {
            check(n == 2 && !pos && num(1) > 0 && num(1) <= samples / 2);
            wheel = (const double *)bank;
            wheelLength = num(1); pos = 2L * wheelLength;
        } else if (is("smp")) {
            check(n == 3 && !N && num(1) >= 0 && num(1) < AC_SMP_MAX && num(2) > 0 && num(2) <= samples - pos);
            ac_smp[(int)num(1)] = (AcSmp){bank + pos, num(2)};
            pos += num(2);
        } else if (is("song")) {
            check((n == 8 || n == 9) && !N && num(2) == SR && num(3) > 0 && num(1) >= num(4) && num(4) > 0);
            N = num(1); bpm = num(3); end = num(4); release = num(5); drive = num(6); target = num(7);
            story = n == 9 && num(8);
            step = 60 / bpm / 3;
            check((release == 0 || release == 1) && pos == samples && wheelLength == N + 1);
            kit = stereo(); roomSend = track(); farSend = stereo(); attacks = track();
        } else if (is("cut")) {
            check(n == 3 && release && !ending.d && num(1) >= end && num(1) <= N);
            frames = num(1);
            const AcSmp *shape = ac_smp_get(t[2]);
            check(shape->n > 0 && shape->n <= frames);
            // The bank goes away with the players. Keep the short fade
            // until the room and the last stem have been printed.
            ending = (AcSmp){ac_alloc(shape->n, sizeof(float)), shape->n};
            memcpy(ending.d, shape->d, shape->n * sizeof(float));
        } else if (is("dyn")) {
            check(n == 3 && ncurve < 256);
            curve[ncurve++] = (Point){num(1), num(2)};
        } else if (is("section")) {
            check(n == 4 && nsec < 64);
            sections[nsec++] = (Section){num(1), num(2), num(3)};
        } else if (is("beat")) {
            check(n == 4 && beats < 2048);
            beat[beats++] = (Beat){num(1), num(3), num(2)};
        } else if (is("sidechain")) {
            check(n == 3 && beats && !midDip && num(2) >= 0 && num(2) < N);
            const AcSmp *shape = ac_smp_get(t[1]);
            midDip = track();
            for (int i = 0; i < N; i++) midDip[i] = 1;
            for (int k = 0; k < beats; k++) {
                int on = beat[k].on - (int)num(2);
                double amount = unit(beat[k].vel);
                for (int i = on < 0 ? -on : 0; i < shape->n && on + i < N; i++)
                    midDip[on + i] = fmin(midDip[on + i], 1 - amount * shape->d[i]);
            }
        } else if (is("bus")) {
            check((n == 8 || n == 9) && N && nsec && ncurve && voiceCount < 48 && strlen(t[1]) < sizeof v->key && num(7) >= 0);
            finish(v, first);
            if (v) mark(v->key);
            if (v && !strcmp(v->key, "sub")) {
                timing();
                dyn = dynamics();
                driveKit(dyn);
                pump = duck(.4, .11, 0);
                mark("kit");
            }
            first = pulses;
            if (!strcmp(t[1], "sub")) drums = 0;
            if (!strcmp(t[1], "vox")) { check(release && !hasVox); hasVox = 1; }
            if (!strcmp(t[1], "mid") && !midDip) midDip = duck(.25, .12, 1);
            if (!strcmp(t[1], "boom")) { boomSend = stereo(); drop = track(); }
            v = &voices[voiceCount++];
            strcpy(v->key, t[1]);
            v->level = num(2); v->pan = num(3); v->dist = num(4);
            v->wet = num(5); v->far = num(6); v->pd = num(7);
            v->pole = n == 9 ? num(8) : exp(-AC_TAU * (18000 / (1 + v->dist / 2.5)) / SR);
            check(v->pole >= 0 && v->pole <= 1);
            v->bus = stereo(); v->drum = drums;
        } else if (!v) ac_die("event before bus", t[0]);
        else if (is("play")) {
            check(n == 8);
            play(v->bus, ac_smp_get(t[1]), num(2), num(3), num(4), num(5), num(6));
            if (drums && strcmp(v->key, "orn")) {
                check(pulses < 16384);
                pulseTime[pulses++] = num(7);
            }
        } else if (is("sub")) {
            check(n == 5);
            bass(v->bus, num(1), num(2), num(3), num(4));
        } else if (is("key")) {
            check(n == 9 && num(4) > 0);
            piano(v->bus, ac_smp_get(t[1]), num(2), num(3), num(4), num(5), num(6), num(7), num(8));
        } else if (is("ep")) {
            check(n == 5);
            epiano(v->bus, num(1), num(2), num(3), num(4));
            v->electric = 1;
        } else if (is("line") || is("phrase")) {
            int mid = is("phrase");
            check(n == 4 + mid && num(3) >= 1 && num(3) < 16384);
            int stop = num(2), count = num(3);
            double pan = num(1), gain = mid ? num(4) : 1;
            Note *notes = ac_alloc(count, sizeof(Note));
            for (int k = 0; k < count; k++) {
                check(next(score) == 5 && is(".") && num(1) >= 0);
                notes[k] = (Note){num(1), num(4), num(2), num(3)};
            }
            if (mid) phrase(v->bus, pan, stop, notes, count, gain, midDip);
            else line(v->bus, !strcmp(v->key, "pad"), pan, stop, notes, count);
            free(notes);
        } else if (is("bite")) {
            check(n == 6 && num(4) >= 0 && num(4) < 4 && num(5) >= 1);
            bite(v->bus, num(1), num(2), num(3), num(4), num(5));
        } else if (is("pop")) {
            check(n == 5);
            pop(v->bus, num(1), num(2), num(3), num(4));
        } else if (is("swell")) {
            check(n == 5);
            swell(v->bus, ac_smp_get(t[1]), num(2), num(3), num(4));
        } else if (is("boom")) {
            check(n >= 10 && !(n % 2) && drop);
            boom(v->bus, num(1), num(2), num(3), num(4), num(5), num(6), num(7), n - 8, t + 8);
        } else ac_die("unknown event", t[0]);
    }
    fclose(score);
    if (!dyn || !drop) ac_die("incomplete score", NULL);
    finish(v, first);
    free(bank);
    mark("voices");
    mix(strcmp(argv[3], "-") ? argv[3] : NULL, strcmp(argv[4], "-") ? argv[4] : NULL, end, target, dyn);
    free(ending.d);
    mark("print");
    return 0;
}
