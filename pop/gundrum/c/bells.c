// One shell solve for all the notes that come from that shell.
// bells material geometry modes (midi seconds out.wav)...
#define _DEFAULT_SOURCE
#include "../../lib/c/ac_bake.h"
#include "../../bell/c/bell.h"
static const int SR = 48000;
#include "wave.h"

static BellModes shell, note;

static void solve(const char *material, const char *geometry, const char *cache) {
    BellGeometry g;
    BellMaterial m;
    if (bell_geometry_preset(&g, geometry) || bell_material_preset(&m, material))
        ac_die("unknown bell", geometry);
    // Keep the doubles from the solver. Rounding the partials changes the tail.
    FILE *in = fopen(cache, "rb");
    if (in) {
        int ok = fread(&shell, sizeof shell, 1, in) == 1;
        fclose(in);
        if (ok && shell.count > 0 && shell.count <= 32 && shell.strike_freq > 0) return;
    }
    if (bell_solve_modes(&g, &m, 8, 32, &shell) <= 0) ac_die("could not solve", geometry);
    FILE *out = fopen(cache, "wb");
    if (!out) ac_die("cannot create", cache);
    put(out, &shell, sizeof shell);
    if (fclose(out)) ac_die("incomplete modes", cache);
}

int main(int argc, char **argv) {
    ac_engine = "bells";
    if (argc < 7 || (argc - 4) % 3) ac_die("expected material geometry modes (midi seconds file)...", NULL);
    solve(argv[1], argv[2], argv[3]);
    for (int i = 4; i < argc; i += 3) {
        double midi = ac_num(argv[i]), dur = ac_num(argv[i + 1]);
        if (!(midi >= 0 && midi <= 127 && dur > 0 && dur <= 60)) ac_die("bad bell note", argv[i]);
        int n = (int)(dur * SR);
        float *l = ac_alloc(n, sizeof(float)), *r = ac_alloc(n, sizeof(float));
        note = shell;
        bell_retune(&note, ac_mtof(midi));
        if (bell_render(&note, .9, SR, dur, l, r, n) != n) ac_die("bad bell length", argv[i]);
        FILE *out = wave(argv[i + 2], n, 0);
        float block[8192];
        for (int j = 0; j < n; j += 4096) {
            int count = n - j < 4096 ? n - j : 4096;
            for (int k = 0; k < count; k++) {
                block[2 * k] = l[j + k];
                block[2 * k + 1] = r[j + k];
            }
            put(out, block, count * 2 * sizeof(float));
        }
        done(out);
        free(l); free(r);
    }
    return 0;
}
