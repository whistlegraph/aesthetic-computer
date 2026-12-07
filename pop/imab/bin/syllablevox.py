#!/usr/bin/env python3
"""syllablevox.py — a spoken line, syllable by syllable, voxed and placed on the beat.

    syllablevox.py in.wav out.wav [--bpm 124] [--grid 0.5] [--seed 1] [--root 60]
                                  [--jumps 0,2,4,-3,5,7,-5] [--keep 0.4]

@jeffrey 2026-12-04, on Pruttivox in imab: "vox up prutti's voice a bit, pitch it around,
so it's not just straight up eleven labs output, but we adjust / place each syllable a
bit, and grok the utterances". So:

  GROK    the line's loudness, smoothed, falls between syllables; each dip is a
          boundary (no syllable shorter than 70 ms). Silence between words stays a gap.
  PLACE   each syllable starts on the next grid step (in beats) after where the last one
          ended, so his rhythm becomes the song's; a syllable longer than its slot is
          squeezed (never under 0.6×), a short one keeps its own length.
  VOX     each syllable's middle pitch snaps to the major-pentatonic note nearest it, then
          jumps by an interval from --jumps (seeded, a different one each syllable); its
          own speech wiggle is kept at --keep of its size. Formants are left alone (WORLD
          resynthesis), so it is still his voice, sung-spoken.
"""
import argparse

import numpy as np
import pyworld
import soundfile as sf
from scipy.signal import resample_poly

p = argparse.ArgumentParser()
p.add_argument("inp"); p.add_argument("out")
p.add_argument("--bpm", type=float, default=124)
p.add_argument("--grid", type=float, default=0.5)
p.add_argument("--seed", type=int, default=1)
p.add_argument("--root", type=int, default=60)
p.add_argument("--jumps", default="0,2,4,-3,5,7,-5,0")
p.add_argument("--keep", type=float, default=0.4)
p.add_argument("--swing", type=float, default=0)   # the off grid steps wait this much of a step (the song's swing)
p.add_argument("--shift", type=float, default=0)   # semitones on top of everything (an octave down: -12)
# FOR A HIGH, LEGATO VOICE (@jeffrey 2026-12-06, of Fia read up into the little girl: "lets
# make sure her voxxed syllables are correctly start and end timed … and we dont lose any
# words"). Her child voice runs to ~900 Hz, over the 700 Hz ceiling, so the tracker halved
# it (octave errors, vowels garbled, "Prutti" lost); and she sings legato, so the 4 dB dips
# found two syllables in "and around and around we go". None of these change his lines.
p.add_argument("--ceil", type=float, default=700)  # the pitch tracker's ceiling, Hz (a child: 1100)
p.add_argument("--dip", type=float, default=4)     # how far (dB) the loudness must dip to split a syllable
p.add_argument("--bounds", default="")             # word starts (s) from Whisper: a split at the nearest dip to each
p.add_argument("--onset", action="store_true")     # land each syllable's rise (half its peak), not its first breath, on the grid;
                                                   # the output then starts 60 ms before its first grid step (place it 60 ms early)
p.add_argument("--top", type=int, default=999)     # a note above this (MIDI) is sung an octave down (a child: 81, A5)
# THE EDGES (@jeffrey 2026-12-06, of Fia's voxed lines: "there is a little bit of pops in
# them"): the pause between two placed syllables was digital silence (-160 dB), so each one was
# cut out of nothing and back into it. With --fades a syllable fades in over 10 ms and out over
# 20 ms where it meets a pause, the pause holds the take's own room tone, and two sung notes
# that touch glide into each other over 10 ms.
p.add_argument("--fades", action="store_true")
# IN THE RHYTHM (@jeffrey 2026-12-06, of Fia's voxed lines: "needs to be more excited / in
# the rhythm"): with --tight her short pauses (under 200 ms) close up, and each syllable is
# stretched or squeezed (0.5-2x) to fill exactly one or two grid steps, so the line runs as
# a steady flow on the grid instead of waiting for the next free step after each word
p.add_argument("--tight", action="store_true")
# A WRITTEN FLOW (@jeffrey 2026-12-06: "did we nicely percussion time the syllables of these
# adlibs … maybe they can even be better now"). On the grid was not yet musical: the stressed
# syllables fell where the flow put them, the notes were random jumps, and Prutti and Fia sang
# "and around and around we go" at once in two rhythms. So a line can be written out:
# --sylls cuts the take only at its syllable starts (each trimmed to where it sounds),
# --slots gives each syllable its grid step and --midis its note, and --hold the last one's
# length in steps. If the take does not cut into as many syllables as the rhythm has, it
# prints what it found and stops (exit 3), rather than sing the wrong words on the beats.
p.add_argument("--sylls", default="")              # syllable starts (s) in the take, after the first
p.add_argument("--slots", default="")              # each syllable's grid step (the first is the line's start)
p.add_argument("--midis", default="")              # each syllable's note (MIDI)
p.add_argument("--hold", type=float, default=0)    # the last syllable's length in grid steps (0: its own)
p.add_argument("--show", action="store_true")      # print the syllables cut (s)
# (written notes turned her "we go" into "me too" — a syllable pulled far from where she sang
# it loses its consonants. --pcs instead moves each syllable to the chord tone nearest her own
# pitch: her own sing-song, in the bar's chord.)
p.add_argument("--pcs", default="")                # each syllable's chord, as pitch classes: "7.11.2|0.4.7|…"
p.add_argument("--low", type=int, default=0)       # a note under this (MIDI) is sung an octave up (his creak at G2 buzzed: 52, E3)
# AN ARPEGGIO (@jeffrey 2026-12-06: "can we arpeggiate one of her yaaaays or aarrrouund"):
# --arp "k:0,-1,-2,…" breaks syllable k (from 0) into grid steps from its attack, each step
# on the next tone of its chord (steps through its --pcs chord from its own note; semitones
# without --pcs), each re-attacked with a short dip so it is sung, not slid
p.add_argument("--arp", default="")
a = p.parse_args()
BOUNDS = [float(v) for v in a.bounds.split(",") if v.strip()]
SYLLS = [float(v) for v in a.sylls.split(",") if v.strip()]
SLOTS = [float(v) for v in a.slots.split(",") if v.strip()]
MIDIS = [float(v) for v in a.midis.split(",") if v.strip()]
PCS = [[int(v) for v in g.split(".") if v.strip()] for g in a.pcs.split("|") if g.strip()]
ARP = (int(a.arp.split(":")[0]), [int(v) for v in a.arp.split(":")[1].split(",")]) if a.arp else None
def tone_step(m, k, pcs):   # k chord tones above (or below) m, along pcs; k semitones without them
    if not pcs:
        return m + k
    x = m
    for _ in range(abs(k)):
        x += 1 if k > 0 else -1
        while x % 12 not in pcs:
            x += 1 if k > 0 else -1
    return x

y, rate = sf.read(a.inp)
if y.ndim > 1:
    y = y.mean(axis=1)
sr = 24000
x = resample_poly(y, sr, rate).astype(np.float64)
fp = 5.0
f0, t = pyworld.harvest(x, sr, f0_floor=70, f0_ceil=a.ceil, frame_period=fp)
f0 = pyworld.stonemask(x, f0, t, sr)
sp = pyworld.cheaptrick(x, f0, t, sr)
ap = pyworld.d4c(x, f0, t, sr)
N = len(f0)

# GROK: frame loudness, smoothed over 40 ms
hop = int(sr * fp / 1000)
xp = np.pad(x, (0, (N + 1) * hop))
rms = np.array([np.sqrt(np.mean(xp[i * hop:(i + 1) * hop] ** 2) + 1e-12) for i in range(N)])
db = 20 * np.log10(rms + 1e-9)
k = 8
sm = np.convolve(np.pad(db, k, mode="edge"), np.ones(2 * k + 1) / (2 * k + 1), "valid")
floor = np.max(sm) - 38
on = sm > floor
segs, i = [], 0
while i < N:
    if not on[i]:
        i += 1; continue
    j = i
    while j < N and on[j]:
        j += 1
    # split this sounding run at dips of --dip dB under the peaks either side, and at the
    # quietest point within 80 ms of each word start (if it dips there at all, 1 dB)
    cuts = []
    for m in range(i + 14, j - 14):
        w = sm[m - 14:m + 15]
        if sm[m] == w.min() and min(sm[m - 14:m].max(), sm[m + 1:m + 15].max()) - sm[m] > a.dip:
            cuts.append(m)
    for b in BOUNDS:
        c = int(round(b * 1000 / fp)); lo, hi = max(i + 14, c - 16), min(j - 14, c + 17)
        if hi <= lo:
            continue
        m = lo + int(np.argmin(sm[lo:hi]))
        if min(sm[max(i, m - 14):m].max(), sm[m + 1:min(j, m + 15)].max()) - sm[m] > 1.0:
            cuts.append(m)
    start = i
    for m in sorted(set(cuts)):
        if m - start >= 14:
            segs.append((start, m)); start = m
    if j - start >= 6:
        segs.append((start, j))
    i = j

if SYLLS:   # the written cut: from the first sound to the last, at each syllable start (the quietest point within 40 ms)
    sounding = np.nonzero(on)[0]
    B = [int(sounding[0])]
    for v in SYLLS:
        c = int(round(v * 1000 / fp)); lo, hi = max(B[-1] + 6, c - 8), min(int(sounding[-1]) - 6, c + 9)
        if hi > lo:
            B.append(lo + int(np.argmin(sm[lo:hi])))
    B.append(int(sounding[-1]) + 1)
    segs = []
    for b0, b1 in zip(B, B[1:]):   # each trimmed to where it sounds (a closure before it is a rest, not part of it)
        w = np.nonzero(on[b0:b1])[0]
        if len(w):
            segs.append((b0 + int(w[0]), b0 + int(w[-1]) + 1))
if a.show:
    print("syllables:", " ".join(f"{s0 * fp / 1000:.2f}-{s1 * fp / 1000:.2f}" for s0, s1 in segs))
if SLOTS and len(SLOTS) != len(segs):
    print(f"syllablevox: the take cut into {len(segs)} syllables, the rhythm has {len(SLOTS)}")
    raise SystemExit(3)
if PCS and len(PCS) != len(segs):
    print(f"syllablevox: the take cut into {len(segs)} syllables, the chords are for {len(PCS)}")
    raise SystemExit(3)
if MIDIS and len(MIDIS) != len(segs):
    print(f"syllablevox: the take cut into {len(segs)} syllables, the melody has {len(MIDIS)}")
    raise SystemExit(3)

# PLACE + VOX
beat = 60 / a.bpm
step = a.grid * beat / (fp / 1000)                 # grid step in frames
rng = np.random.default_rng(a.seed)
jumps = [int(v) for v in a.jumps.split(",")]
PENTA = [0, 2, 4, 7, 9]
def snap(m):
    best = None
    for o in range(-3, 4):
        for pc in PENTA:
            c = a.root + 12 * o + pc
            if best is None or abs(c - m) < abs(best - m):
                best = c
    return best

out_f0, out_sp, out_ap = [], [], []
placed = []   # [start s, length s, midi] per sung syllable, written beside the output
# with --onset each syllable leads its grid step by its own rise: from where it starts to
# 20 ms past its steepest 20 ms climb in loudness (its attack; the beat a listener hears in a
# sung syllable sits just after it), at most 60 ms
PRE = 12 if a.onset else 0
def attack(s0, s1):
    d = db[s0 + 4:min(s1, s0 + 24)] - db[s0:min(s1, s0 + 24) - 4]
    return min(12, (int(np.argmax(d)) if len(d) else 0) + 4)
rise = [attack(s0, s1) if a.onset else 0 for s0, s1 in segs]
cursor = float(PRE)
prev_end_src = segs[0][0] if segs else 0
silence_sp = sp[np.argmin(db)]
if a.fades:   # the room between her words: the median of the frames under the floor (or the quietest tenth)
    quiet = sp[~on] if (~on).sum() >= 4 else sp[db <= np.percentile(db, 10)]
    silence_sp = np.median(quiet, axis=0)
spans = []    # (first, last+1) output frame of each syllable
abrupt = []   # whether it starts within 20 dB of its peak (a take cut hard at its first sound)
note = a.root
for n, (s0, s1) in enumerate(segs):
    gap_src = s0 - prev_end_src                     # the silence he left before it
    if a.tight and gap_src < 200 / fp:
        gap_src = 0
    want = cursor - PRE + max(0, gap_src) + rise[n]
    slot0 = np.ceil(want / step - 1e-6) * step if n else 0.0   # the first syllable is the line's start
    if SLOTS:
        slot0 = (SLOTS[n] - SLOTS[0]) * step
    if a.swing and int(round(slot0 / step)) % 2 == 1:
        slot0 += a.swing * step
    begin = int(round(PRE + slot0 - rise[n]))
    if SLOTS and len(out_f0) > begin:               # the one before ran long: it ends where this one starts
        del out_f0[begin:], out_sp[begin:], out_ap[begin:]
        spans[-1] = (spans[-1][0], min(spans[-1][1], begin))
    while len(out_f0) < begin:
        out_f0.append(0.0); out_sp.append(silence_sp); out_ap.append(np.ones(sp.shape[1]))
    nxt = segs[n + 1][0] if n + 1 < len(segs) else None
    length = s1 - s0
    target = length
    if SLOTS and nxt is not None:
        target = int(np.clip((SLOTS[n + 1] - SLOTS[n]) * step + rise[n] - rise[n + 1], 0.4 * length, 2.0 * length))
    elif SLOTS and a.hold:
        target = int(np.clip(a.hold * step + rise[n], 0.5 * length, 2.0 * length))
    elif nxt is not None and a.tight:
        k = min(2, max(1, int(round(length / step))))
        target = int(np.clip(k * step + rise[n] - rise[n + 1], 0.5 * length, 2.0 * length))
    elif nxt is not None:
        rn = rise[n + 1]
        room = (np.ceil((len(out_f0) - PRE + length + rn) / step) * step) + PRE - rn - len(out_f0)
        target = int(max(0.6 * length, min(length, room)))
    src = np.linspace(s0, s1 - 1, max(1, int(target))).round().astype(int)
    voiced = f0[s0:s1][f0[s0:s1] > 0]
    if len(voiced):
        mid = 69 + 12 * np.log2(np.median(voiced) / 440)
        note = snap(mid) + jumps[(n + rng.integers(0, len(jumps))) % len(jumps)] + a.shift
        while note > a.top:
            note -= 12
        if MIDIS:
            note = MIDIS[n] + a.shift
        elif PCS:
            note = min((x for x in range(int(mid) - 12, int(mid) + 13) if x % 12 in PCS[n]), key=lambda x: (abs(x - mid), -x)) + a.shift
        while a.low and note < a.low:
            note += 12
    spans.append((len(out_f0), len(out_f0) + len(src))); abrupt.append(bool(db[s0] > db[s0:s1].max() - 20))
    arp = ARP is not None and ARP[0] == n and len(voiced)
    for jj, q in enumerate(src):
        f = f0[q]
        if f > 0 and len(voiced):
            m = 69 + 12 * np.log2(f / 440)
            nt = note
            if arp:
                nt = tone_step(note, ARP[1][int(max(0, jj - rise[n]) / step) % len(ARP[1])], PCS[n] if PCS else None)
            f = 440 * 2 ** ((nt + (0.15 if arp else a.keep) * (m - mid) - 69) / 12)   # (an arpeggio keeps little of her wobble: at 0.6 its steps sang a semitone off)
        dip = arp and jj > rise[n] and int((jj + 1 - rise[n]) / step) != int((jj - rise[n]) / step)   # the frame before each new step
        out_f0.append(f); out_sp.append(sp[q] * (0.3 if dip else 1)); out_ap.append(ap[q])
    cursor = len(out_f0)
    prev_end_src = s1
    if len(voiced):
        placed.append([round((PRE + slot0) * fp / 1000, 4), round(len(src) * fp / 1000, 4), int(note)])

if a.fades:
    def blend(i, g):   # frame i at gain g over the room (power spectra mix by g squared)
        out_sp[i] = g * g * np.asarray(out_sp[i]) + (1 - g * g) * silence_sp
    for k, (b0, b1) in enumerate(spans):
        after_pause = k == 0 or spans[k - 1][1] < b0
        before_pause = k == len(spans) - 1 or spans[k + 1][0] > b1
        if after_pause:   # (over 30 ms if it starts abruptly: a soft start keeps its own, a "y" glide)
            fi = 6 if abrupt[k] else 2
            for i in range(min(fi, b1 - b0)):
                blend(b0 + i, (0.5 - 0.5 * np.cos(np.pi * (i + 1) / (fi + 1))))
        elif out_f0[b0 - 1] > 0 and out_f0[b0] > 0:   # touching notes: a 10 ms glide from the last one
            prev = out_f0[b0 - 1]
            for i in range(min(2, b1 - b0)):
                if out_f0[b0 + i] > 0:
                    u = (i + 1) / 3; out_f0[b0 + i] = prev ** (1 - u) * out_f0[b0 + i] ** u
        if before_pause:
            for i in range(min(4, b1 - b0)):
                blend(b1 - 1 - i, (0.5 - 0.5 * np.cos(np.pi * (i + 1) / 5)))
F0 = np.array(out_f0, dtype=np.float64)
SP = np.ascontiguousarray(np.array(out_sp, dtype=np.float64))
AP = np.ascontiguousarray(np.array(out_ap, dtype=np.float64))
z = pyworld.synthesize(F0, SP, AP, sr, frame_period=fp)
z = resample_poly(z, rate, sr)
z *= 0.9 / max(1e-9, np.max(np.abs(z)))
sf.write(a.out, z.astype(np.float32), rate, subtype="FLOAT")
import json as _json
open(a.out + ".notes.json", "w").write(_json.dumps(placed))
print(f"syllablevox: {len(segs)} syllables, {len(x) / sr:.2f} s → {len(z) / rate:.2f} s")
