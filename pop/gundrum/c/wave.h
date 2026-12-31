// WAVs here are little-endian. Writes are a block at a time.
static void put(FILE *f, const void *p, size_t n) {
    if (fwrite(p, 1, n, f) != n) ac_die("short write", NULL);
}
static FILE *wave(const char *path, int frames, int pcm) {
    FILE *f = fopen(path, "wb");
    if (!f) ac_die("cannot write", path);
    uint32_t stride = pcm ? 6 : 8, bytes = frames * stride, size = bytes + 36;
    uint32_t fmt[] = {16, (2u << 16) | (pcm ? 1 : 3), SR, SR * stride, (stride * 4 << 16) | stride};
    put(f, "RIFF", 4); put(f, &size, 4); put(f, "WAVEfmt ", 8);
    put(f, fmt, sizeof fmt); put(f, "data", 4); put(f, &bytes, 4);
    return f;
}
static void done(FILE *f) { if (fclose(f)) ac_die("incomplete WAV", NULL); }
