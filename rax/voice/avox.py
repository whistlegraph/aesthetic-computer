#!/usr/bin/env python3
"""avox.py — the aesthetivox for a spoken line of rax (generate.mjs runs it).

One ElevenLabs take in, one clip on the game's key and beat out. The shape is
the TTS aesthetivox (pop: imab sing-hook / mary-lamb / aesthetina voice.py):
consonants are never stretched, the note lives on the vowel, WORLD REPLACES f0
with the absolute note, the take's own consonants are laid back over the
resynthesis, and a dark octave-up halo sits on the vowels.

  1 decode    the take, mono 44.1 k (the real ffmpeg, not the QoS shim)
  2 words     found in ElevenLabs' character timings; the clip is cut to them,
              its ends found by level
  3 analyse   WORLD: harvest + stonemask f0, cheaptrick envelope, d4c aperiodicity
  4 anchors   each word's attack (the steepest rise of its level): what lands on a beat
  5 time      between anchors the VOICED runs take one common ratio and the
              unvoiced runs go 1:1 (a silence over 0.14 s is cut to that), so the
              anchors fall on the grid counted from the stressed one, and the
              whole comes to its length in beats
  6 pitch     f0 becomes the word's note (40 ms glide), in the octave nearest
              where the take was spoken (`register`), with a little of the
              take's own inflection left on it (`inflect`)
  7 voice     WORLD synthesis; the take's unvoiced runs pasted back; the halo
  8 level     40 Hz high-pass, fades, -16 LUFS (BS.1770), a soft ceiling
  9 file      mp3 (mono, 64 k), read back to find where its sound starts
 10 measure   pyin against the notes, the anchors against the grid

usage: pop/.venv/bin/python rax/voice/avox.py batch.json   (→ JSON on stdout)
batch.json: [{ id, raw, alignment, say, notes, beats, stress, bpm, grid,
               inflect, halo, lufs, register, wav, mp3 }]
"""
import json, os, subprocess, sys, warnings
warnings.filterwarnings("ignore")
import numpy as np, soundfile as sf, pyworld as pw
from scipy.signal import butter, sosfiltfilt

FFMPEG = "/opt/homebrew/bin/ffmpeg" if os.path.exists("/opt/homebrew/bin/ffmpeg") else "ffmpeg"
FS, FP = 44100, 5.0
HOP = int(FS * FP / 1000)  # samples a frame (220.5 → WORLD rounds; we keep time in seconds)
SIL_CAP = 0.14   # s: a silence inside a line is cut to this
R_MIN, R_MAX = 0.55, 2.2  # how far a vowel may be squeezed or held
HEAD = 0.010     # s of quiet before the clip's first sound
THRESH = 0.05    # the level at which a clip "starts" (voice.mjs measures the same)

NOTE = dict(c=0, d=2, e=4, f=5, g=7, a=9, b=11)


def hz(name):
    n = name.strip().lower(); semi = NOTE[n[0]]; i = 1
    if n[i] in "#b": semi += 1 if n[i] == "#" else -1; i += 1
    return 440.0 * 2 ** ((12 * (int(n[i:]) + 1) + semi - 69) / 12)


def decode(path):
    raw = subprocess.run([FFMPEG, "-loglevel", "error", "-i", path, "-f", "f32le", "-ac", "1", "-ar", str(FS), "-"],
                         capture_output=True, check=True).stdout
    return np.frombuffer(raw, dtype=np.float32).astype(np.float64)


def level(x, n):
    """RMS a frame, n frames, lightly smoothed."""
    w = int(FS * 0.02)
    pad = np.concatenate([np.zeros(w // 2), x, np.zeros(w)])
    c = np.concatenate([[0], np.cumsum(pad ** 2)])
    i = (np.arange(n) * FS * FP / 1000).astype(int)
    e = np.sqrt(np.maximum(0, c[i + w] - c[i]) / w)
    return np.convolve(e, np.ones(3) / 3, mode="same")


def runs(mask):
    """[(start, end, value)] of a boolean array."""
    out, a = [], 0
    for i in range(1, len(mask) + 1):
        if i == len(mask) or mask[i] != mask[a]:
            out.append((a, i, bool(mask[a]))); a = i
    return out


def tidy(voiced):
    """Voicing for the time map: holes under 30 ms closed, blips under 25 ms dropped."""
    v = voiced.copy()
    for a, b, val in runs(v):
        if not val and b - a < 6 and a > 0 and b < len(v): v[a:b] = True
    for a, b, val in runs(v):
        if val and b - a < 5: v[a:b] = False
    return v


def words_in(al, say):
    chars = "".join(al["characters"]).lower()
    at = chars.find(say.lower())
    if at < 0: raise ValueError(f'"{say}" is not in the take\'s timings ("{chars}")')
    st, en = al["character_start_times_seconds"], al["character_end_times_seconds"]
    out, pos = [], 0
    for w in say.split(" "):
        out.append((st[at + pos], en[at + pos + len(w) - 1])); pos += len(w) + 1
    return out, (lambda sub: st[at + say.lower().index(sub.lower())])


def process(job):
    x = decode(job["raw"])
    al = json.load(open(job["alignment"]))
    say = job["say"]
    spans, char_time = words_in(al, say)
    beat = 60.0 / job.get("bpm", 120)
    grid = beat * job.get("grid", 0.25)

    # 2 — cut to the words, ends by level
    full = level(x, int(len(x) / FS * 1000 / FP))
    floor = max(full.max() * 10 ** (-38 / 20), 1e-4)
    fr = lambda s: int(round(s * 1000 / FP))
    a, b = max(0, fr(spans[0][0])), min(len(full), fr(spans[-1][1]))
    lo = max(0, a - 40)
    while a > lo and full[a - 1] > floor: a -= 1
    while a < b - 4 and full[a] < floor: a += 1
    hi = min(len(full), b + 90)
    while b < hi and full[b] > floor: b += 1
    while b > a + 4 and full[b - 1] < floor: b -= 1
    a = max(0, a - 6); b = min(len(full), b + 6)  # (30 ms either side: a quiet /t/ or /f/ starts under the floor)
    t0 = a * FP / 1000
    x = x[int(t0 * FS):int(b * FP / 1000 * FS)]

    # 3 — WORLD
    f0, t = pw.harvest(x, FS, f0_floor=65.0, f0_ceil=620.0, frame_period=FP)
    f0 = pw.stonemask(x, f0, t, FS)
    sp = pw.cheaptrick(x, f0, t, FS)
    ap = pw.d4c(x, f0, t, FS)
    n = len(f0)
    voiced = f0 > 0
    vt = tidy(voiced)
    env = level(x, n)

    # words as frame spans of the cut clip (each frame belongs to one word)
    starts = [min(n - 1, max(0, fr(s - t0))) for s, _ in spans]
    starts[0] = 0
    for i in range(1, len(starts)): starts[i] = max(starts[i], starts[i - 1] + 1)
    ends = starts[1:] + [n]
    word_of = np.zeros(n, dtype=int)
    for i, (s, e) in enumerate(zip(starts, ends)): word_of[s:e] = i

    # 4 — anchors: the steepest rise of level in the front of each word
    def attack(s, e):
        e = max(s + 3, min(e, s + max(8, int((e - s) * 0.6))))
        e = min(e, n - 3)
        if e <= s + 1: return s
        rise = [env[min(n - 1, i + 3)] - env[max(0, i - 1)] for i in range(s, e)]
        return s + int(np.argmax(rise)) + 1

    anchors = [attack(s, e) for s, e in zip(starts, ends)]
    stress_word = 0
    if job.get("stress"):
        sf_ = min(n - 1, max(0, fr(char_time(job["stress"]) - t0)))
        stress_word = int(word_of[sf_])
        anchors[stress_word] = attack(max(0, sf_ - 4), min(ends[stress_word], sf_ + 36))
    for i in range(1, len(anchors)): anchors[i] = max(anchors[i], anchors[i - 1] + 1)

    # 5 — the time map
    natural = n * FP / 1000
    if job.get("beats"):
        total = job["beats"] * beat
    else:  # its own length, to the nearest half beat, without pulling it far
        half = beat / 2
        total = max(half, round(natural / half) * half)
        if not 0.8 <= total / natural <= 1.35:
            total = max(half, (np.floor if total > natural else np.ceil)(natural / half) * half)
        if not 0.7 <= total / natural <= 1.5: total = natural
    scale = total / natural
    quiet = env < floor

    def seg_len(s, e):
        """(voiced frames, unvoiced frames as they will come out) of source frames s..e."""
        V = U = 0
        for ra, rb, val in runs(vt[s:e]):
            m = rb - ra
            if val: V += m
            else: U += min(m, fr(SIL_CAP)) if quiet[s + ra:s + rb].mean() > 0.7 else m
        return V, U

    # which anchors are held to the grid: walked out from the stressed word
    order = list(range(stress_word + 1, len(anchors)))
    kept = {stress_word: 0}
    prev_a, prev_g = anchors[stress_word], 0
    for w in order:
        g = int(round((anchors[w] - anchors[stress_word]) * FP / 1000 * scale / grid)) * fr(grid)
        V, U = seg_len(prev_a, anchors[w]); L = g - prev_g
        if L > 0 and V > 0 and R_MIN <= (L - U) / V <= R_MAX:
            kept[w] = g; prev_a, prev_g = anchors[w], g
    prev_a, prev_g = anchors[stress_word], 0
    for w in range(stress_word - 1, -1, -1):
        g = int(round((anchors[w] - anchors[stress_word]) * FP / 1000 * scale / grid)) * fr(grid)
        V, U = seg_len(anchors[w], prev_a); L = prev_g - g
        if L > 0 and V > 0 and R_MIN <= (L - U) / V <= R_MAX:
            kept[w] = g; prev_a, prev_g = anchors[w], g

    cuts = sorted(kept)  # words whose anchors bound the segments
    bounds = [0] + [anchors[w] for w in cuts] + [n]
    src, copy, ratios = [], [], []
    for k in range(len(bounds) - 1):
        s, e = bounds[k], bounds[k + 1]
        if e <= s: continue
        V, U = seg_len(s, e)
        if k == 0:                      # the way in: as spoken
            r = 1.0
        elif k == len(bounds) - 2:      # the way out: what is left of the length
            L = fr(total) - len(src)
            r = float(np.clip((L - U) / V, R_MIN, R_MAX)) if V else 1.0
        else:
            L = kept[cuts[k]] - kept[cuts[k - 1]]
            r = float(np.clip((L - U) / V, R_MIN, R_MAX)) if V else 1.0
        ratios.append(round(r, 3))
        want = V * r; done = 0.0; given = 0  # voiced frames out, rounded as a running sum
        for ra, rb, val in runs(vt[s:e]):
            ra += s; rb += s; m = rb - ra
            if val:
                done += m * r; k_out = max(1, int(round(done)) - given); given += k_out
                src.extend(np.linspace(ra, rb - 1, k_out)); copy.extend([False] * k_out)
            else:
                cap = fr(SIL_CAP)
                if m > cap and quiet[ra:rb].mean() > 0.7:
                    keep = list(range(ra, ra + cap // 2)) + list(range(rb - (cap - cap // 2), rb))
                else:
                    keep = list(range(ra, rb))
                src.extend(keep); copy.extend([True] * len(keep))
    src = np.array(src, dtype=float); copy = np.array(copy, dtype=bool)
    m = len(src)
    out_of = lambda f: int(np.searchsorted(src, f, side="left"))  # where a source frame comes out
    out_anchor = [out_of(a_) for a_ in anchors]

    # 6 — pitch: the word's note, glided, with a little of the take's inflection
    near = np.clip(np.round(src).astype(int), 0, n - 1)
    lo_i = np.clip(np.floor(src).astype(int), 0, n - 1); hi_i = np.clip(lo_i + 1, 0, n - 1)
    w_hi = (src - lo_i)[:, None]
    spo = np.ascontiguousarray(sp[lo_i] * (1 - w_hi) + sp[hi_i] * w_hi)
    apo = np.ascontiguousarray(ap[near])
    vo = voiced[near]
    notes = [hz(nm) for nm in job["notes"]]
    # (the register: the written notes moved whole octaves to sit nearest where the take was spoken,
    #  so a shouted line is not dragged an octave down. "written" keeps them where they are.)
    octave = 0
    if job.get("register", "near") == "near" and voiced.any():
        octave = int(np.clip(round(float(np.median(np.log2(f0[voiced])) - np.mean(np.log2(notes)))), -1, 2))
        notes = [f * 2.0 ** octave for f in notes]
    target = np.log2(np.array([notes[word_of[i]] for i in near]))
    k = 9
    target = np.convolve(np.concatenate([np.full(k // 2, target[0]), target, np.full(k // 2, target[-1])]), np.ones(k) / k, mode="valid")
    inflect = job.get("inflect", 0.15)
    dev = np.zeros(m)
    if inflect:
        for w in range(len(notes)):
            sel = voiced & (word_of == w)
            if sel.sum() < 3: continue
            med = np.median(np.log2(f0[sel]))
            d = np.where(f0 > 0, np.log2(np.maximum(f0, 1)) - med, 0.0)
            o = (word_of[near] == w) & vo
            dev[o] = np.clip(d[near][o], -4 / 12, 4 / 12)
        dev = np.convolve(dev, np.ones(5) / 5, mode="same")
    f0o = np.where(vo, 2 ** (target + inflect * dev), 0.0)

    # 7 — synthesis, the take's own consonants over it, the halo
    y = pw.synthesize(f0o, spo, apo, FS, FP)
    dry = y.copy()
    spf = FS * FP / 1000
    xf = int(FS * 0.002)
    for ra, rb, val in runs(copy):
        if not val or rb - ra < 2: continue
        # only a stretch that is one unbroken piece of the take, and truly unvoiced
        piece = src[ra:rb]
        brk = np.where(np.diff(piece) != 1)[0]
        for pa, pb in zip([0] + list(brk + 1), list(brk + 1) + [len(piece)]):
            if pb - pa < 2 or voiced[int(piece[pa]):int(piece[pb - 1]) + 1].any(): continue
            o0 = int((ra + pa) * spf); s0 = int(piece[pa] * spf); ln = int((pb - pa) * spf)
            ln = min(ln, len(y) - o0, len(x) - s0)
            if ln <= 2 * xf: continue
            win = np.ones(ln); win[:xf] = np.linspace(0, 1, xf); win[-xf:] = np.linspace(1, 0, xf)
            y[o0:o0 + ln] = y[o0:o0 + ln] * (1 - win) + x[s0:s0 + ln] * win
    if job.get("halo") is not None and vo.any():
        halo = pw.synthesize(np.where(vo, f0o * 2, 0.0), spo, np.ascontiguousarray(np.clip(apo, 0, 0.6)), FS, FP)
        gate = np.interp(np.arange(len(halo)) / spf, np.arange(m), np.convolve(vo.astype(float), np.ones(7) / 7, mode="same"))
        halo = sosfiltfilt(butter(4, 2600, "low", fs=FS, output="sos"), halo * gate)
        y = y + halo[:len(y)] * 10 ** (job["halo"] / 20)

    # 8 — level
    y = sosfiltfilt(butter(1, 40, "high", fs=FS, output="sos"), y)
    fi, fo = int(FS * 0.003), int(FS * 0.035)
    y[:fi] *= np.linspace(0, 1, fi); y[-fo:] *= np.linspace(1, 0, fo)
    import pyloudnorm as pyln
    meter = pyln.Meter(FS)
    probe = np.tile(y, int(np.ceil(1.2 * FS / len(y)))) if len(y) < 1.2 * FS else y
    loud = meter.integrated_loudness(probe)
    tile = lambda s: np.tile(s, int(np.ceil(1.2 * FS / len(s)))) if len(s) < 1.2 * FS else s
    now = loud
    for _ in range(3):  # (the ceiling takes a little off a peaky line: brought back up, and under the ceiling again)
        y = 0.92 * np.tanh(y * 10 ** ((job.get("lufs", -16) - now) / 20) / 0.92)
        now = meter.integrated_loudness(tile(y))
    y = np.concatenate([np.zeros(int(HEAD * FS)), y])

    # 9 — file
    os.makedirs(os.path.dirname(job["wav"]), exist_ok=True)
    os.makedirs(os.path.dirname(job["mp3"]), exist_ok=True)
    sf.write(job["wav"], y, FS, subtype="PCM_16")
    subprocess.run([FFMPEG, "-loglevel", "error", "-y", "-i", job["wav"], "-ac", "1", "-ar", str(FS), "-c:a", "libmp3lame", "-b:a", "64k",
                    "-map_metadata", "-1", "-id3v2_version", "0", "-write_xing", "1", job["mp3"]], check=True)
    z = decode(job["mp3"])
    first = lambda s: float(np.argmax(np.abs(s) > THRESH)) / FS if (np.abs(s) > THRESH).any() else 0.0
    head_wav, head = first(y), first(z)
    shift = head - head_wav
    at = lambda frame: round(HEAD + frame * FP / 1000 + shift, 4)

    # 10 — measured from outside: pyin on the dry voice against the notes; anchors against the grid
    import librosa
    pf, pv, _ = librosa.pyin(dry, fmin=60, fmax=900, sr=FS, frame_length=2048, hop_length=HOP)
    pf = pf[:m] if len(pf) >= m else np.concatenate([pf, np.full(m - len(pf), np.nan)])
    cents = []
    for w, note in enumerate(notes):
        sel = (word_of[near] == w) & vo & ~np.isnan(pf)
        idx = np.where(sel)[0]
        idx = idx[len(idx) // 5:] if len(idx) > 10 else idx  # (past the glide into the note)
        cents.append(round(float(np.median(1200 * np.log2(pf[idx] / note))), 1) if len(idx) > 2 else None)
    stress_out = out_anchor[stress_word]
    offgrid = [round(((out_anchor[w] - stress_out) * FP / 1000 / grid - round((out_anchor[w] - stress_out) * FP / 1000 / grid)) * grid * 1000) for w in range(len(anchors))]
    return {
        "id": job["id"],
        "dur": round(len(z) / FS, 4),
        "head": round(head, 4),
        "stress": at(stress_out),
        "words": [[w, at(out_anchor[i])] for i, w in enumerate(say.split(" "))],
        "measure": {
            "natural": round(natural, 3), "target": round(float(total), 3), "made": round(m * FP / 1000, 3),
            "ratios": ratios, "held": sorted(kept), "offgrid_ms": offgrid, "cents": cents,
            "octave": octave, "voiced": round(float(vo.mean()), 2), "lufs_in": round(float(loud), 1), "lufs": round(float(now), 1), "peak": round(float(np.abs(z).max()), 3),
            "source_hz": round(float(np.median(f0[voiced])), 1) if voiced.any() else None,
            "bytes": os.path.getsize(job["mp3"]),
        },
    }


if __name__ == "__main__":
    out = []
    for job in json.load(open(sys.argv[1])):
        try:
            out.append(process(job))
        except Exception as e:  # one bad take does not lose the batch
            out.append({"id": job["id"], "error": f"{type(e).__name__}: {e}"})
        print(f"  avox {job['id']}", file=sys.stderr)
    json.dump(out, sys.stdout)
