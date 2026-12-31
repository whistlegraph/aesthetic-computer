# grid.py — the WORLD side of the blå bånd club mix: Prutti's 16-track tape
# (sack 95d, det_blå_bånd take 04) gridded, harmonised and counterpointed,
# written out as c/blaa-chart.h for the C engine (c/blaaclub.c), the way
# loner/bin/halo3.py writes loner-chart.h for lonerremix.c.
#
# Run from the session folder (the extracted tape):
#   cd ~/scratch/prutti-95d && BPM=124 python3 <repo>/pop/blaabaand/bin/grid.py <repo>/pop/blaabaand/c
#
# 1. grid:   refine librosa beats to the nearest transient, find the bar phase,
#            warp all 16 stems onto a strict BPM grid with one rubberband timemap.
# 2. harmony: one triad per bar from the warped band's chroma.
# 3. counterpoint: a soprano line against the bar roots, solved by beam search
#            with costs taken from papers/composition-platter/bach digest 02
#            (steps 71%, repeats 15%, leaps >= 4th 7%; outer voices contrary 33%
#            vs similar 18%, parallel 5%; parallel perfects forbidden; soprano
#            p05-p95 E4-E5) and digest 06 (the line must also stand as a canon at
#            the lower octave two bars later: consonant with that later bar).
# 4. chart:  c/blaa-chart.h — BPM, the stems' first downbeat, bar chords and
#            the counterpoint, for the engine; gridded stems stay in club/.
import json, os, subprocess, sys
import numpy as np, soundfile as sf, librosa

BPM = float(os.environ.get("BPM", 124))
TAKE = "04"; SRC = "det_blå_bånd/Audio Files/"; W = "club/"; SR = 44100
NAMES = ["kor_l","kor_r","inst1","inst2","inst3","inst4","inst5","inst6",
         "track_l","track_r","vox1","vox2","vox3","x_l","x_r"]  # vox4 is empty
os.makedirs(W, exist_ok=True)
spb = 60.0 / BPM

def sh(*a): subprocess.run(a, check=True)

# --- 1. grid ---------------------------------------------------------------
for n in NAMES:
    if not os.path.exists(W + n + ".src.wav"):
        sh("ffmpeg", "-v", "error", "-y", "-i", SRC + n + "#" + TAKE + ".wav", "-ar", str(SR), "-c:a", "pcm_f32le", W + n + ".src.wav")
stems = {n: sf.read(W + n + ".src.wav", dtype="float32")[0] for n in NAMES}
L = min(len(v) for v in stems.values())
band = sum(stems[n][:L] for n in ["track_l","track_r","inst1","inst2","inst3","inst4","inst5","inst6"])
y = librosa.resample(band, orig_sr=SR, target_sr=22050)
hop = 128
env = librosa.onset.onset_strength(y=y, sr=22050, hop_length=hop)
_, beats = librosa.beat.beat_track(onset_envelope=env, sr=22050, hop_length=hop, units="frames")
fine = []
win = int(0.03 * 22050 / hop)
for b in beats:
    lo, hi = max(0, b - win), min(len(env), b + win + 1)
    fine.append(lo + int(np.argmax(env[lo:hi])))
bt = np.array(librosa.frames_to_time(fine, sr=22050, hop_length=hop))
bt = np.unique(bt)
# bar phase: the beat position with the most low-end onset energy is beat 1
low = librosa.onset.onset_strength(y=y, sr=22050, hop_length=hop, fmax=160, n_mels=32)
lowAt = low[np.clip(librosa.time_to_frames(bt, sr=22050, hop_length=hop), 0, len(low) - 1)]
phase = int(np.argmax([lowAt[p::4].mean() for p in range(4)]))
print("beats", len(bt), "src bpm", round(60 / np.median(np.diff(bt)), 2), "phase", phase)

# timemap: source beat k -> target beat k on the strict grid (target t = k*spb + t0)
t0 = bt[0] * spb / np.median(np.diff(bt))  # the pre-roll scales with the tempo change
tgt = t0 + np.arange(len(bt)) * spb
srcEnd = L / SR
tgtEnd = tgt[-1] + (srcEnd - bt[-1]) * spb / np.median(np.diff(bt))
with open(W + "timemap.txt", "w") as f:
    f.write("0 0\n")
    for s, t in zip(bt, tgt): f.write(f"{int(round(s * SR))} {int(round(t * SR))}\n")
ratio = tgtEnd / srcEnd
for n in NAMES:
    if not os.path.exists(W + n + ".grid.wav"):
        sh("rubberband", "-q", "-3", "--timemap", W + "timemap.txt", "-t", f"{ratio:.8f}", W + n + ".src.wav", W + n + ".grid.wav")
g = {n: sf.read(W + n + ".grid.wav", dtype="float32")[0] for n in NAMES}
G = min(len(v) for v in g.values())
g = {n: v[:G] for n, v in g.items()}
firstBar = tgt[phase]                     # time of the song's first downbeat in the warped stems
nBars = int((G / SR - firstBar) // (4 * spb))
print("warped", round(G / SR, 1), "s; song bars", nBars, "first downbeat", round(firstBar, 3))

# --- 2. harmony ------------------------------------------------------------
gband = sum(g[n] for n in ["track_l","track_r","inst1","inst2","inst3","inst4","inst5","inst6"])
chroma = librosa.feature.chroma_cqt(y=librosa.resample(gband, orig_sr=SR, target_sr=22050), sr=22050, hop_length=512)
cf = lambda t: int(t * 22050 / 512)
tri = []
for q in range(12):
    for kind, iv in (("", (0, 4, 7)), ("m", (0, 3, 7))):
        v = np.zeros(12); v[[(q + i) % 12 for i in iv]] = 1; v[q] += 0.5
        tri.append((q, kind, v))
bars = []
for b in range(nBars):
    s = firstBar + b * 4 * spb
    c = chroma[:, cf(s):cf(s + 4 * spb)].mean(axis=1)
    q, kind, _ = max(tri, key=lambda x: float(np.dot(x[2], c)))
    bars.append((q, kind))
NN = "C C# D D# E F F# G G# A A# B".split()
print("chords", " ".join(NN[q] + k for q, k in bars))

# --- 3. counterpoint ---------------------------------------------------------
GMIN = {7, 9, 10, 0, 2, 3, 5, 6}  # G natural/harmonic minor (F and F#)
def triad(q, k): return {q % 12, (q + (3 if k == "m" else 4)) % 12, (q + 7) % 12}
bassMidi = [36 + ((q - 0) % 12) if (36 + q % 12) <= 45 else 24 + q % 12 for q, k in bars]  # roots C2..A2
cand = [m for m in range(64, 77) if m % 12 in GMIN]           # E4..E5, in key
def motion(a1, a2, b1, b2):
    da, db = np.sign(a2 - a1), np.sign(b2 - b1)
    if da == 0 or db == 0: return "oblique"
    if da != db: return "contrary"
    return "parallel" if (a2 - b2) == (a1 - b1) else "similar"
def cost_step(prev, cur, bi, half):
    q, k = bars[bi]; ch = triad(q, k)
    c = 0.0
    strong = half == 0
    if strong and cur % 12 not in ch: c += 50            # downbeat: chord tone
    if not strong and cur % 12 not in ch:                # beat 3: passing tone only, by step
        c += 4 if prev is not None and abs(cur - prev) in (1, 2) else 30
    if prev is not None:
        d = abs(cur - prev)
        c += {0: -np.log(.15)}.get(d, -np.log(.71 / 2) if d <= 2 else (-np.log(.07) if d >= 5 else -np.log(.07)))
        if d > 9: c += 20
    if strong and bi > 0:
        bp, bc = bassMidi[bi - 1], bassMidi[bi]
        mo = motion(prev if prev is not None else cur, cur, bp, bc)
        c += {"contrary": -np.log(.33), "oblique": -np.log(.44), "similar": -np.log(.18), "parallel": -np.log(.05)}[mo]
        iv0, iv1 = (prev - bp) % 12, (cur - bc) % 12
        if mo == "parallel" and iv1 in (0, 7): c += 1000   # parallel perfects
    # canon at the lower octave, two bars later: must be a chord tone there too
    if strong and bi + 2 < len(bars) and (cur - 12) % 12 not in triad(*bars[bi + 2]): c += 6
    return c
beam = [(0.0, [])]
for bi in range(len(bars)):
    for half in (0, 1):
        nb = []
        for sc, line in beam:
            prev = line[-1] if line else None
            for m in cand: nb.append((sc + cost_step(prev, m, bi, half), line + [m]))
        nb.sort(key=lambda x: x[0]); beam = nb[:64]
line = beam[0][1]
steps = np.abs(np.diff(line))
print("counterpoint: steps", round(float(np.mean((steps > 0) & (steps <= 2))), 2), "repeats", round(float(np.mean(steps == 0)), 2), "leaps", round(float(np.mean(steps >= 5)), 2))


# --- 4. chart ------------------------------------------------------------------
cdir = sys.argv[1] if len(sys.argv) > 1 else "."
with open(os.path.join(cdir, "blaa-chart.h"), "w") as f:
    f.write("// blaa-chart.h — written by pop/blaabaand/bin/grid.py; do not edit.\n")
    f.write(f"// det_blå_bånd take {TAKE}: source {60 / np.median(np.diff(bt)):.2f} BPM, gridded to {BPM:g}.\n")
    f.write(f"#define CHART_BPM {BPM:.4f}\n#define CHART_SR {SR}\n")
    f.write(f"#define CHART_FIRST_DOWNBEAT {firstBar:.6f}  // s into the gridded stems\n")
    f.write(f"#define CHART_BARS {nBars}\n")
    f.write("// one triad per bar: root pitch class, 1 = minor\n")
    f.write("static const int CHART_ROOT[CHART_BARS] = {" + ",".join(str(q) for q, k in bars) + "};\n")
    f.write("static const int CHART_MINOR[CHART_BARS] = {" + ",".join("1" if k == "m" else "0" for q, k in bars) + "};\n")
    f.write("// the counterpoint: one MIDI note per half bar\n")
    f.write("static const int CHART_CP[CHART_BARS * 2] = {" + ",".join(str(int(m)) for m in line) + "};\n")
    f.write("static const char *CHART_STEMS[] = {" + ",".join('"' + n + '"' for n in NAMES) + "};\n")
    f.write(f"#define CHART_NSTEMS {len(NAMES)}\n")
print("chart written to", os.path.join(cdir, "blaa-chart.h"))
