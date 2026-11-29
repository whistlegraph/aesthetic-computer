// ac-material — put a material on audio that is already rendered.
//
// The same C the engines use on their buses (ac_material.h), as a post-process for
// a raw float file: a fixed material ("tape") or `open` keyframes over time.
//
//   ac-material <in.f32> <out.f32> [--channels 2] [--sr 48000]
//               [--material tape --amount 1] [--open keys.txt] [--t0 0]
//
// keys.txt holds one `<t> <closed>` per line (seconds, 0 open … 1 shut). --t0 is the
// time of the file's first frame on the keys' clock, so a slice keeps its track's keys.
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "ac_material.h"

static void die(const char *m, const char *x) { fprintf(stderr, "ac-material: %s %s\n", m, x ? x : ""); exit(1); }

int main(int argc, char **argv) {
    const char *in = NULL, *out = NULL, *material = NULL, *keysPath = NULL;
    int chs = 2; double sr = 48000, amount = 1, t0 = 0;
    for (int i = 1; i < argc; i++) {
        const char *a = argv[i];
        if (!strcmp(a, "--channels") && i + 1 < argc) chs = atoi(argv[++i]);
        else if (!strcmp(a, "--sr") && i + 1 < argc) sr = atof(argv[++i]);
        else if (!strcmp(a, "--material") && i + 1 < argc) material = argv[++i];
        else if (!strcmp(a, "--amount") && i + 1 < argc) amount = atof(argv[++i]);
        else if (!strcmp(a, "--open") && i + 1 < argc) keysPath = argv[++i];
        else if (!strcmp(a, "--t0") && i + 1 < argc) t0 = atof(argv[++i]);
        else if (!in) in = a; else if (!out) out = a; else die("unexpected", a);
    }
    if (!in || !out || (chs != 1 && chs != 2)) die("usage: ac-material <in.f32> <out.f32> [--channels 1|2] [--sr hz] [--material name --amount x] [--open keys.txt] [--t0 s]", NULL);

    FILE *f = fopen(in, "rb"); if (!f) die("cannot open", in);
    fseek(f, 0, SEEK_END); const long bytes = ftell(f); fseek(f, 0, SEEK_SET);
    const long n = bytes / (long)sizeof(float) / chs;
    float *buf = malloc((size_t)n * chs * sizeof(float)); if (!buf) die("out of memory", NULL);
    if (fread(buf, sizeof(float), (size_t)n * chs, f) != (size_t)n * chs) die("short read", in);
    fclose(f);

    if (keysPath) {
        AcOpenKey keys[256]; int nk = 0;
        FILE *k = fopen(keysPath, "r"); if (!k) die("cannot open", keysPath);
        while (nk < 256 && fscanf(k, "%lf %lf", &keys[nk].t, &keys[nk].closed) == 2) nk++;
        fclose(k);
        ac_material_open(buf, n, chs, sr, keys, nk, t0);
    }
    if (material) {
        if (chs != 2) die("a material needs stereo", material);
        if (ac_material_apply(buf, n, sr, material, amount)) die("unknown material", material);
    }

    FILE *o = fopen(out, "wb"); if (!o) die("cannot write", out);
    fwrite(buf, sizeof(float), (size_t)n * chs, o); fclose(o);
    fprintf(stderr, "ac-material: %ld frames%s%s\n", n, keysPath ? " · opened" : "", material ? " · material" : "");
    return 0;
}
