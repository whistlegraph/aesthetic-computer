#!/usr/bin/env python3
"""aesthetina — jeffrey's whole vocal part, from the phoneme library.

Every event is one library syllable on one note (or a slide into it). Bare
vowels skip to the steady part; syllables with a consonant keep it raw and
unpitched as a pickup, so the vowel lands on the grid. The vowel stretches to
hold the note (frame interpolation) and WORLD replaces f0 with the note,
sliding from the previous one. See ../ARRANGEMENT.md § Voice.

The score itself lives in voices/<arrangement>.py (helpers in voices/common.py);
meta (bars, bpm, swing) in arrangements/<arrangement>.json.
Writes out/vocal-<arrangement>.wav (country: vocal-stem.wav) on render.mjs's timeline.
usage: pop/.venv/bin/python pop/aesthetina/bin/voice.py [--arr=country]
"""
import json, subprocess, sys
from pathlib import Path
import numpy as np, soundfile as sf, pyworld as pw
from scipy.signal import resample_poly

HERE = Path(__file__).resolve().parent
OUT = HERE.parent / "out"
LIB = Path(__file__).resolve().parents[3] / "aesthetic-computer-vault/voice/jeffrey-phonemes/syllables"
FS, FP = 22050, 5.0
ARR = next((a[6:] for a in sys.argv if a.startswith("--arr=")), "country")
META = json.load(open(HERE.parent / "arrangements" / f"{ARR}.json"))
BPM, BARS, SWING = META.get("bpm", 128), META["bars"], META.get("swing", 0.62)
BEAT = 60 / BPM; BAR = BEAT * 4; S16 = BEAT / 4
LEN_S = BARS * BAR + 3
VOWELS = {"ah", "eh", "ee", "oh", "oo", "ay", "uh", "aw", "ow", "ai", "oy", "ih", "er"}

# notepat's map, as MIDI (disks/notepat.mjs NOTE_TO_KEYBOARD_KEY)
KEY = dict(z=58, x=59, c=60, v=61, d=62, s=63, e=64, f=65, w=66, g=67, r=68, a=69, q=70, b=71,
           h=72, t=73, i=74, y=75, j=76, k=77, u=78, l=79, o=80, m=81, p=82, n=83)
FR = lambda sec: int(round(sec * 1000 / FP))
# lyric syllables whose closing consonant should stay crisp (seconds kept at spoken speed)
CODA = {"will": 0.14, "please": 0.24, "hand": 0.14, "that": 0.1, "kum": 0.1, "want": 0.14, "need": 0.12, "get": 0.1, "there": 0.12,
        "pass": 0.2, "bul": 0.12, "char": 0.12, "jing": 0.14, "chub": 0.07}

_clips = {}


def clip(name, style=None, voice=None):
    key = (name, style, voice)
    if key in _clips: return _clips[key]
    src = LIB if not style else LIB.parent / f"syllables-{style}"
    if not style and not (src / f"{name}.mp3").exists(): src = LIB.parent / "words"  # lyric syllables
    if voice: src = LIB.parents[1] / f"{voice}-phonemes" / "words"  # another singer (prutti: draft-only until he approves)
    raw = subprocess.run(["ffmpeg", "-loglevel", "error", "-i", str(src / f"{name}.mp3"), "-f", "f32le", "-ac", "1", "-ar", str(FS), "-"],
                         capture_output=True, check=True).stdout
    x = np.frombuffer(raw, dtype=np.float32).astype(np.float64)
    f0, t = pw.harvest(x, FS, f0_floor=60, f0_ceil=300 if not style else 600, frame_period=FP)
    f0 = pw.stonemask(x, f0, t, FS)
    sp = pw.cheaptrick(x, f0, t, FS); ap = pw.d4c(x, f0, t, FS)
    v = np.where(f0 > 0)[0]
    first, last = (int(v[0]), int(v[-1])) if len(v) else (0, len(f0) - 1)
    e = np.log(sp.sum(1) + 1e-12)
    if name in CODA: last = len(f0) - 1  # a word keeps its whole ending (the z of please)
    else:
        while last > first + 10 and e[last] < e[first:last].max() - 5: last -= 1
    _clips[key] = dict(sp=sp, ap=ap, voiced=f0 > 0, first=first, last=last)
    return _clips[key]


def interp(arr, a, b, n):
    src = np.linspace(a, b - 1, n)
    lo = np.floor(src).astype(int); hi = np.minimum(lo + 1, b - 1); w = (src - lo)[:, None]
    return arr[lo] * (1 - w) + arr[hi] * w


def sing(name, midi, hold, slide_from=None, toot=True, halo=0.2, vib=0.12, rel=0.22, path=None, decay=None, floor=0.2, style=None, voice=None):
    """returns (pickup seconds before the vowel, samples)."""
    c = clip(name, style, voice)
    if name in VOWELS:
        a = min(c["first"] + 14, c["last"] - 8)
        sp0, ap0, voiced0, v0 = c["sp"][a:c["last"] + 1], c["ap"][a:c["last"] + 1], None, 0
        keep = 0
    else:
        sp0, ap0 = c["sp"][:c["last"] + 1], c["ap"][:c["last"] + 1]
        v0 = c["first"]; keep = min(len(sp0) - 2, v0 + 8)
    # a word's closing consonant (CODA seconds) keeps its spoken speed and ends the note;
    # only the vowel between onset and coda stretches
    nc = min(FR(CODA.get(name, 0)), max(0, len(sp0) - keep - 4))
    end = len(sp0) - nc
    n_nuc = max(4, FR(hold) - nc if nc else FR(hold + rel))  # an open vowel keeps sounding through its release
    nuc_sp = np.exp(interp(np.log(sp0 + 1e-16), keep, end, n_nuc))
    nuc_ap = np.clip(interp(ap0, keep, end, n_nuc) + 0.08, 0, 1)
    sp = np.maximum(np.vstack([sp0[:keep], nuc_sp, sp0[end:]]), 1e-12)
    ap = np.vstack([ap0[:keep], nuc_ap, ap0[end:]])
    n = len(sp)
    voiced = np.arange(n) >= v0
    if name not in VOWELS: voiced[:keep] |= c["voiced"][:keep]
    if nc: voiced[n - nc:] = c["voiced"][end:end + nc]
    k = (np.arange(n) - v0) * FP / 1000
    start = slide_from if slide_from is not None else midi - 0.5
    g = 0.07 * (1 + abs(midi - start) / 12)
    x = np.clip(k / g, 0, 1); m = start + (midi - start) * (1 - (1 - x) ** 3)
    if path:  # arpeggiate inside the held vowel: glide 45 ms into each (t, midi)
        ts = np.array([p[0] for p in path]); ms = np.array([p[1] for p in path], float)
        idx = np.clip(np.searchsorted(ts, k, side="right") - 1, 0, len(ts) - 1)
        prev = np.where(idx > 0, ms[np.maximum(idx - 1, 0)], ms[0] - 0.5)
        x = np.clip((k - ts[idx]) / 0.045, 0, 1)
        m = prev + (ms[idx] - prev) * (1 - (1 - x) ** 3)
    m = m + vib * np.clip((k - 0.15) / 0.2, 0, 1) * np.sin(2 * np.pi * 5.2 * k)
    f0 = np.where(voiced, 440 * 2 ** ((m - 69) / 12), 0.0)
    sp, ap = np.ascontiguousarray(sp), np.ascontiguousarray(ap)
    y = pw.synthesize(f0, sp, ap, FS, FP)
    if halo:
        sp_h = np.where(voiced[:, None], sp, sp * 1e-4)
        y = y + halo * pw.synthesize(f0 * 2, np.ascontiguousarray(sp_h), np.ascontiguousarray(np.clip(ap + 0.15, 0, 1)), FS, FP)[: len(y)]
    s = np.arange(len(y)) / FS; tail = (keep + n_nuc + nc) * FP / 1000 if nc else (keep + FR(hold)) * FP / 1000
    env = np.where(s < tail, 1, np.exp(-(s - tail) / (rel / 3)))
    if decay:  # pluck: decay from the vowel onset, re-struck at each arpeggio note
        sv = np.maximum(0, s - v0 * FP / 1000)
        if path:
            ts = np.array([p[0] for p in path]); sv = sv - ts[np.clip(np.searchsorted(ts, sv, side="right") - 1, 0, len(ts) - 1)]
        env = env * (floor + (1 - floor) * np.exp(-sv / decay))
    if name in VOWELS:
        env *= np.minimum(1, s / 0.018) ** 1.5
        if toot: env *= 1 + 0.25 * np.exp(-s / 0.05)
    y *= env
    assert np.isfinite(y).all(), name
    return v0 * FP / 1000, y / (np.abs(y).max() + 1e-9)



# ── sung phrases: a whole spoken line stretched onto its notes (the aesthetivox run law) ──
# phrases.mjs renders the line with character timings → syllable spans. Each syllable's
# note lands on its vowel onset (first voiced frame). Between two vowel onsets the
# source holds the syllable's voiced run, then the next syllable's unvoiced onset:
# unvoiced runs keep their spoken length, voiced runs share one stretch ratio so the
# span fills the note's slot. One continuous WORLD synthesis per line, f0 replaced by
# the notes (monotone 40 ms glides), octave halo on voiced frames only.
_phr = {}
VOX = META.get("vox", {})  # {breath, consonants, glide}: how far the voice is from the recording
PFS = 44100  # phrases are analysed and sung at full rate: the consonants and the air stay


def phrase_analysis(voice, slug, *, pcm=None):
    """Analyze one take. Fleet callers may supply decoded mono samples at PFS."""
    key = (voice, slug)
    if key in _phr: return _phr[key]
    d = LIB.parents[1] / f"{voice}-phonemes" / "phrases"
    meta = json.load(open(d / f"{slug}.json"))
    if pcm is None:
        raw = subprocess.run(["ffmpeg", "-loglevel", "error", "-i", str(d / f"{slug}.mp3"), "-f", "f32le", "-ac", "1", "-ar", str(PFS), "-"],
                             capture_output=True, check=True).stdout
        pcm = np.frombuffer(raw, dtype=np.float32)
    x = np.ascontiguousarray(pcm, dtype=np.float64)
    # pitch is found on a 16 k copy (harvest at full rate is ten times slower) and refined on the original
    f0, _ = pw.harvest(resample_poly(x, 160, 441), 16000, f0_floor=60, f0_ceil=320, frame_period=FP)
    nfr = int(len(x) / PFS * 1000 / FP) + 1
    f0 = np.r_[f0, np.zeros(max(0, nfr - len(f0)))][:nfr]; t = np.arange(nfr) * FP / 1000
    f0 = pw.stonemask(x, f0, t, PFS)
    sp = pw.cheaptrick(x, f0, t, PFS); ap = pw.d4c(x, f0, t, PFS)
    v = f0 > 0
    # the speaker's own pitch, in semitones, carried across unvoiced frames: sing_phrase keeps
    # part of its movement around each note so the line stays a person and not a held tone
    idx = np.where(v)[0]
    st0 = np.interp(np.arange(len(f0)), idx, 12 * np.log2(f0[idx])) if len(idx) else np.zeros(len(f0))
    st0 = np.convolve(np.pad(st0, 6, mode="edge"), np.hanning(13) / np.hanning(13).sum(), mode="valid")  # the movement, not the jitter
    i = 0  # close voicing holes shorter than 30 ms
    while i < len(v):
        if not v[i]:
            j = i
            while j < len(v) and not v[j]: j += 1
            if 0 < i and j < len(v) and (j - i) * FP < 30: v[i:j] = True
            i = j
        else: i += 1
    # how fast the mouth is moving at each frame: the change in the (log) envelope from the frame
    # before. Steady vowel is near 0; a plosive release, a glide or a consonant transition is high.
    ls = np.log(sp[:, ::8] + 1e-12); flux = np.r_[0, np.abs(np.diff(ls, axis=0)).mean(1)]
    flux = np.convolve(flux, np.ones(3) / 3, mode="same"); flux /= np.median(flux[v]) + 1e-9 if v.any() else 1
    _phr[key] = dict(x=x, flux=flux, sp=sp, ap=ap, v=v, st=st0, syl=[(FR(a), FR(b)) for a, b in meta["syllables"]], n=len(f0))
    return _phr[key]


def sing_phrase(voice, slug, starts, midis, end_hold, halo=0.0, vib=0.1, nat=0.55, seed=0):
    """starts: note times (s, relative to the first); returns (pre-roll s, samples at PFS).
    nat: how much of the speaker's own pitch movement inside each syllable survives (0 = held tones)."""
    rng = np.random.default_rng(seed)
    A = phrase_analysis(voice, slug); v = A["v"]; n = A["n"]; syl = A["syl"]
    on = []
    for a, b in syl:  # vowel onset = first voiced frame in the syllable
        k = next((f for f in range(a, min(b + 1, n)) if v[f]), a)
        on.append(min(k, n - 1))
    last_end = min(n, syl[-1][1] + 6)
    while last_end > on[-1] + 4 and not v[last_end - 1] and last_end - syl[-1][1] > 0: last_end -= 1
    last_end = min(n, max(last_end, syl[-1][1]) + 4)  # keep the final coda (the s of "please")
    pos, f0 = [], []
    pre = list(range(max(0, syl[0][0] - 2), on[0]))  # first syllable's unvoiced onset, raw
    pos += pre; f0 += [0.0] * len(pre)
    slots = [starts[i + 1] - starts[i] for i in range(len(starts) - 1)] + [end_hold]
    prev_m = midis[0] - 0.4
    for i, L in enumerate(slots):
        a, b = on[i], (on[i + 1] if i + 1 < len(on) else last_end)
        frames = list(range(a, max(a + 1, b)))
        T = max(2, FR(L))
        U = sum(1 for f in frames if not v[f]); V = len(frames) - U
        r = (T - U) / V if V else 1.0
        if V == 0 or r < 0.35:  # too tight (or a whisper): scale the whole span uniformly
            seg = list(np.linspace(a, b - 1, T))
        else:
            # each source frame gets a length in output frames. Unvoiced frames (plosive bursts,
            # fricatives) keep exactly 1: spoken speed. Voiced frames share what is left, and when
            # the note is longer than the speech the extra goes to the steady vowel, not to the
            # transitions into and out of the consonants: weight falls with spectral flux.
            fr = np.array(frames); vo = v[fr]
            d = np.ones(len(fr))
            if r >= 1: wgt = 1 / (1 + A["flux"][fr[vo]] ** 2 * 3); d[vo] = 1 + (T - U - V) * wgt / wgt.sum()
            else: d[vo] = r
            edges = np.r_[0, np.cumsum(d)]  # sums to T: the span lands exactly on its slot
            seg = list(np.interp(np.arange(T) + 0.5, edges, np.r_[fr, fr[-1] + 1] - 0.0).clip(a, max(a, b - 1)))
        run = midis[i] if isinstance(midis[i], tuple) else ((0.0, midis[i]),)  # a run: ((seconds in, note), …) on one syllable
        off = rng.normal(0, 0.03)  # nobody lands dead centre
        m = run[0][1] + off; t0 = 0.0; rk = 0
        vf = [f for f in frames if v[f]]
        ctr = float(np.median(A["st"][vf])) if vf else 0.0
        gl = VOX.get("glide", 0.085); glide = gl + 0.016 * abs(m - prev_m)  # legato: each note is slid into, a wider leap takes longer
        for q, src in enumerate(seg):
            tq = q * FP / 1000
            if rk + 1 < len(run) and tq >= run[rk + 1][0]:
                rk += 1; prev_m, m, t0 = m, run[rk][1] + off, run[rk][0]; glide = 0.045 + 0.006 * abs(m - prev_m)
            x = min(1, (tq - t0) / glide); mm = prev_m + (m - prev_m) * (x * x * (3 - 2 * x))  # eased at both ends
            mm += nat * float(np.clip(A["st"][min(int(src), n - 1)] - ctr, -2.5, 2.5))
            mm += vib * min(1, max(0, (tq - 0.28) / 0.25)) * np.sin(2 * np.pi * 5.2 * tq)
            pos.append(src); f0.append(440 * 2 ** ((mm - 69) / 12) if v[min(int(src), n - 1)] else 0.0)
        prev_m = m
    pos = np.clip(np.array(pos, float), 0, n - 1.001)
    lo = np.floor(pos).astype(int); hi = np.minimum(lo + 1, n - 1); w = (pos - lo)[:, None]
    sp = np.exp(np.log(A["sp"][lo] + 1e-16) * (1 - w) + np.log(A["sp"][hi] + 1e-16) * w)
    ap = A["ap"][lo] * (1 - w) + A["ap"][hi] * w
    # smooth the envelope in time across the voiced frames (15 ms): the stretch's frame-to-frame
    # roughness goes, the vowels' own motion stays; consonant frames are left as they are
    f0 = np.array(f0); ls = np.log(sp + 1e-16); sm = ls.copy(); sm[1:-1] = (ls[:-2] + ls[1:-1] + ls[2:]) / 3
    sp = np.exp(np.where((f0 > 0)[:, None], sm, ls))
    sp = np.ascontiguousarray(np.maximum(sp, 1e-12)); ap = np.clip(ap, 0, 1)
    # meta "vox".breath: how much of the source's breath noise the sung (voiced) frames keep
    ap = np.ascontiguousarray(np.where((f0 > 0)[:, None], np.maximum(ap * VOX.get("breath", 1.0), 1e-4), ap))
    y = pw.synthesize(f0, sp, ap, PFS, FP)
    if halo:
        sph = np.where((f0 > 0)[:, None], sp, sp * 1e-4)
        y = y + halo * pw.synthesize(f0 * 2, np.ascontiguousarray(sph), np.ascontiguousarray(np.clip(ap + 0.15, 0, 1)), PFS, FP)[: len(y)]
    # the consonants themselves: wherever the unvoiced source runs at spoken speed, the
    # recording itself is laid in over the resynthesis, so bursts and sibilants keep their edge
    hop = int(PFS * FP / 1000); xr = A["x"]; q = 0; P = len(pos)
    while q < P:
        if f0[q] == 0 and not v[int(pos[q])]:
            e = q
            while e + 1 < P and f0[e + 1] == 0 and abs(pos[e + 1] - pos[e] - 1) < 0.02: e += 1
            if e - q >= 3:
                o0, s0, L = q * hop, int(round(pos[q] * hop)), (e - q + 1) * hop
                L = min(L, len(y) - o0, len(xr) - s0)
                if L > 2 * hop:
                    w = np.ones(L); w[:hop] = np.linspace(0, 1, hop); w[-hop:] = np.linspace(1, 0, hop)
                    y[o0:o0 + L] = y[o0:o0 + L] * (1 - w) + VOX.get("consonants", 0.8) * xr[s0:s0 + L] * w  # a little under: crisp, not spitting
            q = e + 1
        else: q += 1
    tail = int(0.08 * PFS); y[-tail:] *= np.linspace(1, 0, tail)
    assert np.isfinite(y).all(), slug
    return len(pre) * FP / 1000, y / (np.abs(y).max() + 1e-9)


phrases = []  # (starts (abs), voice, slug, midis, end_hold, gain, bus, pan, reveal)


def phrase_ev(starts, voice, slug, midis, end_hold, gain=1.0, bus="lyric", pan=0.0, reveal=None):
    """reveal: sing only the first n notes of the line (the rest is still to come)."""
    phrases.append((starts, voice, slug, midis, end_hold, gain, bus, pan, reveal))


# ── the score ──────────────────────────────────────────────────────────────


def sw(s):
    beat = s // 4; f = s - beat * 4; split = 2 + (2 / 3) * SWING
    return beat * 4 + (f * split / 2 if f < 2 else split + (f - 2) * (4 - split) / 2)


at = lambda bar, s16=0: bar * BAR + sw(s16) * S16
events = []  # (vowel time, name, midi, hold, slide_from, gain, bus, opts)


def ev(t, name, midi, hold, slide=None, gain=1.0, bus="dry", **o):
    events.append((t, name, midi, hold, slide, gain, bus, o))



# the score: shared helpers, then this arrangement's placements
for _f in ("common", ARR):
    exec(open(HERE.parent / "voices" / f"{_f}.py").read(), globals())


def delay(x, d_sec, fb, taps, lp=0.35):
    out = x.copy(); d = int(d_sec * FS); y = x
    for _ in range(taps):
        y = np.concatenate([np.zeros(d), y[:-d]]) * fb
        y = np.convolve(y, np.ones(int(1 / lp * 3)) / int(1 / lp * 3), mode="same")  # darker each repeat
        out += y
    return out


def main():
    n = int(LEN_S * FS) + FS
    bus = {k: np.zeros((n, 2)) for k in ("dry", "toot", "chord", "choir", "lyric")}
    cache = {}
    for t, nm, m, h, sl, g, b, o in events:
        o = dict(o); cents = o.pop("cents", 0); pan = o.pop("pan", 0.0)
        key = (nm, m, round(h, 3), sl, cents, tuple(sorted(o.items())))
        if key not in cache: cache[key] = sing(nm, m + cents / 100, h, sl, **o)
        pick, y = cache[key]
        i = int(round((t - pick) * FS)); y = y[: n - i]
        lr = np.array([np.cos((pan + 1) * np.pi / 4), np.sin((pan + 1) * np.pi / 4)]) * np.sqrt(2)
        bus[b][i: i + len(y)] += 0.4 * g * y[:, None] * lr
    lyric_hi = np.zeros((2 * n, 2))  # sung phrases, at PFS
    for k, (starts, voice, slug, midis, end_hold, g, b, pan, reveal) in enumerate(phrases):
        rel = [t - starts[0] for t in starts]
        key = ("phrase", voice, slug, tuple(np.round(rel, 4)), tuple(midis), round(end_hold, 3))
        if key not in cache: cache[key] = sing_phrase(voice, slug, rel, midis, end_hold, seed=k, nat=META.get("nat", 0.55))
        pick, y = cache[key]
        if reveal and reveal < len(rel):  # stop before the next word's onset
            cut = int((pick + rel[reveal] - 0.07) * PFS); fade = int(0.05 * PFS)
            y = y[:cut].copy(); y[-fade:] *= np.linspace(1, 0, fade)
        i = int(round((starts[0] - pick) * PFS)); y = y[: 2 * n - i]
        lr = np.array([np.cos((pan + 1) * np.pi / 4), np.sin((pan + 1) * np.pi / 4)]) * np.sqrt(2)
        ang = META.get("angel", {}).get(voice)
        if ang:
            # meta "angel": {voice: {...}} — that voice lighter and in a hall of its own (@jeffrey 2026-11-20, of
            # Prutti: "a little too loud not angelic enough needs some more reverb"). Less chest (a high-pass
            # at `chest` Hz), more air (a shelf of `air` dB from 6 kHz), a quiet double an octave up on the
            # other side (`halo`), and a bright hall: `rt` seconds, `pre` seconds of pre-delay so the words
            # stay in front, nothing under 500 Hz in the return, the send rising through the line so the
            # tail blooms at its end.
            from scipy.signal import butter, sosfilt, fftconvolve
            f = lambda kind, hz, order=2: butter(order, hz, kind, fs=PFS, output="sos")
            y = sosfilt(f("highpass", ang.get("chest", 220)), y)
            y = y + (10 ** (ang.get("air", 4) / 20) - 1) * sosfilt(f("highpass", 6000, 1), y)
            dry = np.zeros((len(y), 2)); dry += y[:, None] * lr
            if ang.get("halo"):
                hkey = ("phrase", voice, slug, tuple(np.round(rel, 4)), tuple(tuple((q, n + 12) for q, n in m) if isinstance(m, tuple) else m + 12 for m in midis), round(end_hold, 3))
                if hkey not in cache: cache[hkey] = sing_phrase(voice, slug, rel, [tuple((q, n + 12) for q, n in m) if isinstance(m, tuple) else m + 12 for m in midis], end_hold, seed=k, nat=META.get("nat", 0.55))
                hp, hy = cache[hkey]; off = int(round((pick - hp) * PFS)); hy = sosfilt(f("highpass", 400), hy)
                a, b2 = max(0, off), max(0, -off); m2 = min(len(y) - a, len(hy) - b2)
                if m2 > 0: dry[a: a + m2] += ang["halo"] * hy[b2: b2 + m2, None] * lr[::-1]
            rt, pre = ang.get("rt", 2.8), ang.get("pre", 0.07); rng = np.random.default_rng(7)
            nir = int(rt * 1.2 * PFS); tt = np.arange(nir) / PFS
            ir = rng.standard_normal((nir, 2)) * np.exp(-6.91 * tt / rt)[:, None]
            ir = sosfilt(f("highpass", 500), ir, axis=0); ir = np.r_[np.zeros((int(pre * PFS), 2)), ir]; ir /= np.sqrt((ir ** 2).sum(0)).mean()
            send = y * np.linspace(0.55, 1.0, len(y))
            wet = np.stack([fftconvolve(send, ir[:, c]) for c in (0, 1)], 1) * ang.get("send", 0.3)
            out = np.zeros((len(wet), 2)); out[: len(dry)] += dry; out += wet; out = out[: 2 * n - i]
            lyric_hi[i: i + len(out)] += 0.4 * g * out
            continue
        lyric_hi[i: i + len(y)] += 0.4 * g * y[:, None] * lr
    missing = set()
    for t, nm, style, g, pan, b in accents:
        y = raw_clip(nm, style)
        if y is None: missing.add(f"{style}/{nm}"); continue
        lr = np.array([np.cos((pan + 1) * np.pi / 4), np.sin((pan + 1) * np.pi / 4)]) * np.sqrt(2)
        i = int(round(t * FS)); y = y[: n - i]
        bus[b][i: i + len(y)] += 0.4 * g * y[:, None] * lr
    if missing: print("accents not rendered yet:", " ".join(sorted(missing)))
    st = lambda f, x: np.stack([f(x[:, 0]), f(x[:, 1])], 1)
    small = META.get("room") == "bedroom"  # a small room: one or two short echoes, not a dub tail
    toot = st(lambda c: delay(c, 0.93 * BEAT, 0.14 if small else 0.28, 1 if small else 3), bus["toot"])
    chord = st(lambda c: delay(c, 0.75 * BEAT, 0.1 if small else 0.2, 1 if small else 2), bus["chord"])
    choir = st(lambda c: delay(c, 1.5 * BEAT, 0.15 if small else 0.3, 2 if small else 3), bus["choir"])
    total = bus["dry"] + toot + chord  # the lyric bus (…-lyric.wav, dry) and the choir (…-choir.wav) are their own stems
    out = resample_poly(total, 2, 1, axis=0)
    OUT.mkdir(exist_ok=True)
    STEM = OUT / ("vocal-stem.wav" if ARR == "country" else f"vocal-{ARR}.wav")
    sf.write(STEM, out.astype(np.float32), 44100)
    sf.write(STEM.with_name(STEM.stem + "-lyric.wav"), (resample_poly(bus["lyric"], 2, 1, axis=0) + lyric_hi).astype(np.float32), 44100)
    sf.write(STEM.with_name(STEM.stem + "-choir.wav"), resample_poly(0.55 * choir, 2, 1, axis=0).astype(np.float32), 44100)
    # the lyric plan, for bin/recog.py: where each sung line starts and what it should say
    plan = [dict(t=round(st[0], 3), voice=v, slug=sl, reveal=rv) for st, v, sl, _m, _h, g, *_, rv in phrases if g >= 1]  # leads, not harmonies
    json.dump(sorted(plan, key=lambda p: p["t"]), open(STEM.with_name(STEM.stem + "-lyrics.json"), "w"), indent=1)
    json.dump({"events": len(events), "unique": len(cache)}, open(STEM.with_suffix(".json"), "w"))
    print(STEM, len(events), "events,", len(phrases), "sung phrases,", len(cache), "unique renders")


if __name__ == "__main__":
    sys.exit(main())

