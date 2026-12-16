"""Factory cookie cutter personality. Four readings, 50 bars, one clock."""
import argparse
from functools import lru_cache
import json
import math
import re
import subprocess

import numpy as np
import soundfile as sf
from scipy import ndimage, signal

from factory_drawing import draw
from factory_score import BAR, BEAT, CHART, LANE, OUT, VOICINGS, candidates, hz
from factory_voices import BANK, PRE, SR, fade, filt

BARS = 50
LENGTH = round(BARS * BAR * SR)
PASSES = [4, 16, 28, 36]
TITLE = "factory cookie cutter personality"
STEM = "factory-pop-v4"
KIT = LANE.parent / "imab/samples"
db = lambda n: 10 ** (n / 20)
clock = lambda t: np.arange(round(t * SR)) / SR
frame = lambda b: round(b * BEAT * SR)


def peak(x):
    return x / max(1e-8, np.max(np.abs(x)))


def sample(path):
    x, rate = sf.read(path)
    if rate != SR or x.ndim != 1:
        raise ValueError(f"expected 48 kHz mono: {path}")
    return x


def speed(y, ratio):
    return np.interp(np.arange(0, len(y)-1, ratio), np.arange(len(y)), y)


def election():
    record = json.loads((OUT / "beds/elected.json").read_text())
    expected = next(b for b in candidates() if b["id"] == "02")
    if any(record.get(k) != v for k, v in expected.items()):
        raise ValueError("re-elect 02 after checking the new chart")
    return [h["name"] for h in record["chords"]]


def changes():
    cycle = election()
    return (["Dm9", "Bbmaj7", "Gm9", "A7sus"] + cycle
            + ["Gm9", "C9", "F/A", "A7sus"] + cycle
            + ["Bbmaj7", "C9", "Dm7", "A7"] + cycle * 2
            + ["Gm9", "C6/9", "Dm9", "Bbmaj7", "Dm9", "Dm9"])


@lru_cache(None)
def tone(kind, midi, beats):
    """Three short answers to the voice, plus a bass and a felt keyboard."""
    t = clock(beats * BEAT + .035)
    p = math.tau * hz(midi) * t
    if kind == "bass":
        # Very little of the octave below on low G. The third harmonic
        # marks the same syncopation as the sub on small loudspeakers.
        p += .25 * (1 - np.exp(-90*t))
        y = (np.sin(p) + .43*np.sin(2*p) + .28*np.sin(3*p) + .13*np.sin(4*p)
             + .12*np.sin(5*p) + .18*np.sin(7*p)*np.exp(-25*t))
        y = np.tanh(1.45*y) * (.78 + .22*np.exp(-5*t))
        return fade(peak(y), .005, .052)
    if kind == "keys":
        y = np.sin(p + 1.32*np.exp(-10*t)*np.sin(2.006*p))
        y += .47 * np.sin(p*1.0019) + .22*np.sin(2*p)*np.exp(-3*t)
        y += (.1*np.sin(3.005*p) + .11*np.sin(5.014*p)) * np.exp(-8*t)
        return fade(peak(y)*np.exp(-1.92*t), .005, min(.26, beats*.24))
    if kind == "blue":
        y = np.sin(p + .55*np.sin(3*p)*np.exp(-20*t)) + .14*np.sin(4.03*p)
        return fade(peak(y)*np.exp(-8*t), .002, .06)
    if kind == "green":
        y = np.sin(p) + .52*np.sin(2.005*p) + .33*np.sin(3.03*p)*np.exp(-16*t)
        return fade(peak(y)*np.exp(-5*t), .007, .09)
    if kind == "violet":
        # AC's D5 xylophone, retuned to the performance's D.
        x = speed(sample(KIT / "kit/xylo-D5.wav"), hz(midi)/587.3295)
        return fade(peak(x[:len(t)]), .001, .05)
    if kind == "bow":
        y = sum(np.sin(p*r + i) + .31*np.sin(p*r*2 + i) + .15*np.sin(p*3*r)
                for i,r in enumerate((.9974, .9991, 1.001, 1.0028)))
        return fade(peak(y), .12, .23)
    raise KeyError(kind)


def machine():
    # The die and belt from v3. The click in the red-marker tutorial
    # plays the contact point of the die, then separates from it.
    t = clock(.44)
    w = math.tau * t
    thud = np.sin(hz(33)*w + 4.4*(1-np.exp(-85*t)))*np.exp(-11*t)
    ring = sum((.16/i)*np.sin(hz(50)*r*w)*np.exp(-(14+9*i)*t)
               for i,r in enumerate((1, 2.76, 5.4), 1))
    tap = peak(sample(BANK / "tap.wav"))
    stamp = thud + ring
    stamp[:len(tap)] += .33*tap
    kit = {n: peak(sample(KIT / ("real/"+n+".wav")))
           for n in ("kick", "clap", "snare", "hat-closed", "hat-open", "shaker")}
    kit.update(tap=tap, stamp=fade(peak(stamp), .0004, .03))
    return kit


class Mix:
    def __init__(self):
        self.chords = changes()
        if len(self.chords) != BARS:
            raise ValueError("score length")
        self.parts = {name: np.zeros((LENGTH, 2), dtype=np.float32)
                      for name in ("lead", "choir", "drums", "bass", "keys", "pens", "space")}
        self.voices = {p.stem: sample(p) for p in BANK.glob("*.wav")}
        self.kit = machine()
        self.duck = np.ones(LENGTH, dtype=np.float32)
        self.cues = []

    def add(self, part, b, x, gain, pan=0):
        a = frame(b)
        z = min(a + len(x), LENGTH)
        if not (0 <= a < z and -1 <= pan <= 1):
            raise ValueError((part, b, pan))
        angle = (pan + 1) * math.pi/4
        self.parts[part][a:z, 0] += x[:z-a] * (gain * math.cos(angle))
        self.parts[part][a:z, 1] += x[:z-a] * (gain * math.sin(angle))

    def note(self, kind, b, m, dur, gain, pan=0):
        part = kind if kind in ("keys", "bass") else "keys" if kind == "bow" else "pens"
        self.add(part, b, tone(kind, m, dur), gain, pan)

    def read(self, name, bar, gain, pan=0, start=None, stop=None, lag=0):
        """All complete readings share the same pickup, including the doubles."""
        y = self.voices[name]
        offset = PRE / BEAT
        lo = 0 if start is None else frame(start + offset)
        hi = len(y) if stop is None else frame(stop + offset)
        lead = pan == 0
        part = "lead" if lead else "choir"
        clip = fade(y[lo:hi], .012, .04)
        if not lead:
            # Keep consonants in the centre when several mouths meet.
            clip = filt(clip, [165, 3950], "bandpass")
        at = 4 * bar - offset + (lo/SR + lag)/BEAT
        self.add(part, at, clip, gain, pan)
        self.cues.append(dict(take=name, fromBeat=round(at, 4), toBeat=round(at+len(clip)/SR/BEAT, 4),
                              sourceStart=lo, part=part, pan=pan))

    def voices_in(self):
        def cut(name, at, gain, pan=0):
            x = self.voices[name]
            self.add("lead", at, x, gain, pan)
            self.cues.append(dict(take=name, fromBeat=at,
                                  toBeat=round(at+len(x)/SR/BEAT, 4),
                                  sourceStart=0, part="lead", pan=pan))

        cut("here", .28, .90)
        cut("count", 12-.30, .91)
        self.read("trio", 4, 1.13)
        cut("score", 48+.47, .88)
        self.read("nib", 16, 1.26)
        self.read("nib-third", 16, .29, -.76, 19.55, 31.88, .018)
        # This performance takes over four seconds to reach "personality".
        # Let it take three bars, with one more bar for the die to jam.
        self.read("lift", 24, 1.09)
        self.read("second", 28, 1.21)
        self.read("trio", 28, .49, -.86, lag=.009)
        self.read("trio-third", 28, .43, .88, lag=.017)
        # One nib, then three pens on "we". Enter just after the /z/
        # of the group's "personalities" to preserve the solo singular.
        self.read("nib", 36, 1.27, stop=7.91)
        self.read("trio", 36, 1.25, start=7.875)
        self.read("second", 36, .53, .92, 7.91, lag=.009)
        self.read("high", 36, .39, -.90, 10.12, 17.77, .012)
        self.read("nib-third", 36, .42, -.91, 19.62, lag=.016)
        self.read("high", 36, .32, -.73, 19.58, lag=.012)
        cut("birds", 177, .83)
        cut("tweet", 193.82, .64, -.33)
        # Let the field recording answer the word by itself.
        cut("chirp", 197.10, .24, .27)

    def kit_at(self, b, name, volume, pan=0, ratio=1):
        x = self.kit[name]
        self.add("drums", b, x if ratio == 1 else speed(x, ratio), volume, pan)

    def kick(self, b, amp):
        self.kit_at(b, "stamp", .76*amp)
        self.kit_at(b, "kick", .31*amp)
        t = clock(.35)
        env = np.exp(-t/.087) * (1-np.exp(-t/.0018))
        a = frame(b)
        self.duck[a:a+len(t)] = np.minimum(self.duck[a:a+len(t)], 1-.71*amp*env)

    def carve(self, start, end, depth=1, names=("drums", "keys", "pens", "bass")):
        # A short ramp on either side of every hard stop.
        a, z = frame(start), frame(end)
        env = 1 - depth * fade(np.ones(z-a), .021, .024)
        for name in names:
            self.parts[name][a:z] *= env[:, None]

    def floor(self):
        # Sixteenth steps. The hand shapes a break across the talk, while
        # the original kick keeps the four underneath the two late readings.
        breaks = [[0, 7, 10], [0, 3, 9, 14], [0, 6, 10, 11], [0, 3, 7, 10]]
        for bar in range(2, 46):
            b = bar*4
            soft = bar in (2, 3, 12, 16, 17, 24, 36, 37, 44, 45)
            talking = 12 <= bar < 16
            hard = 28 <= bar < 44 and not soft
            if talking or 24 <= bar < 28:
                kicks = breaks[bar % 4]
            elif bar in (16, 17, 36, 37):
                kicks = [0, 6, 11] if bar % 2 == 0 else [0, 7, 10]
            elif bar in (2, 3, 44, 45):
                kicks = [0, 8] if bar % 2 == 0 else []
            else:
                kicks = [0, 4, 8, 12]
            weight = .58 if soft else (.78 if talking else (1 if hard else .89))
            for k in kicks:
                self.kick(b + k/4, weight * (.74 if k%4 else 1))
            if bar < 4 or bar >= 44:
                continue
            for k in ([8] if soft else [4, 12]):
                p = b + k/4 + .014
                self.kit_at(p, "snare", .34*weight, -.05, .92)
                self.kit_at(p+.022, "clap", .21*weight, .19)
                self.kit_at(p-.011, "tap", .14*weight, -.35)
                if hard or talking:
                    self.kit_at(p-.018, "clap", .263*weight, -.88, 1.18)
                    self.kit_at(p+.047, "snare", .228*weight, .96, .78)
            if talking or hard:
                for k in ([3, 9, 15] if bar % 2 else [6, 11]):
                    self.kit_at(b+k/4+.022, "snare", .079*weight, .24, 1.21)
            if not soft:
                for i in range(4):
                    p = b+i+.49
                    opened = i == 3 or (hard and i == 1)
                    self.kit_at(p, "hat-open" if opened else "hat-closed",
                                (.151 if opened else .214)*weight, .45*(-1)**i)
                    if bar >= 8:
                        self.kit_at(p+.29, "shaker", .065*weight, -.46*(-1)**i, 1.45)
            # One sweep across the page. The belt slips on the turns.
            for k in ([0, 6, 10, 14] if soft else range(1,16,2)):
                p = b+k/4 + (.022 if k % 2 and bar >= 12 else 0)
                self.kit_at(p, "tap", (.081 if k%4==1 else .053)*weight,
                            (k/10-.78)*(-1)**(bar//2), [.91, 1.16, 1.35][k%3])
            if bar in (7, 11, 15, 23, 27, 31, 35, 39, 43):
                for k in range(5):
                    self.kit_at(b+3+k/8, "tap", .11+.016*k, (k-2)*.35, 1+.15*k)

    def band(self):
        for bar, chord in enumerate(self.chords):
            if bar == 49:
                break
            b = bar*4
            root, *keys = VOICINGS[chord]
            nxt = VOICINGS[self.chords[bar+1]][0]
            # From the A in F/A, move up a minor third to the C.
            fifth = 3 if chord == "F/A" else 7
            coda = bar >= 44
            opening = bar < 4
            thin = bar in (2, 3, 12, 16, 17, 24, 36, 37, 44, 45)
            breakbeat = 12 <= bar < 16 or 24 <= bar < 28
            wide = 28 <= bar < 44 and not thin
            energy = .58 if thin else 1.07 if wide else .91
            if coda or opening:
                energy *= .68
            if bar in (0, 3, 36, 47, 48):
                low = []
            elif thin or coda or bar == 1:
                low = [(0, 0, 1.76, 1), (2.51, 12, .45, .81)]
            elif breakbeat:
                low = [(0, 0, 1.23, 1), (1.76, 12, .44, .76), (2.5, 0, 1.10, .94)]
            else:
                low = [(0, 0, .82, 1), (1.46, 12, .34, .86), (2, 0, .96, .99)]
                if bar % 2:
                    low += [(1, fifth, .29, .72), (3.25, fifth, .20, .76),
                            (3.55, nxt-root, .36, .82)]
                else:
                    low += [(.98, 0, .22, .54), (3.47, fifth, .42, .84)]
            for pos, delta, dur, w in low:
                self.note("bass", b+pos, root+delta, dur, energy*.345*w)

            # Broken thirds, with clipped replies on the off-beats. For the
            # first fountain pen line play only half of each new chord.
            if coda:
                comp = [(0, 3.82, 1)] if bar in (44, 46, 48) else [(.5, 2.66, .85)]
            elif opening or thin:
                comp = [(0, 2.15, 1), (2.52, 1.28, .88)]
            elif breakbeat:
                comp = [(0, 1.2, 1), (1.72, .47, .95), (2.52, 1.0, .85)]
            elif bar % 2:
                comp = [(0, .91, .84), (1.48, .52, 1), (2.21, .35, .8), (3.46, .45, 1)]
            else:
                comp = [(0, 1.33, 1), (1.76, .41, .81), (2.48, .67, .94), (3.24, .34, .77)]
            for k, (at, d, w) in enumerate(comp):
                hand = keys if k == 0 else keys[1:] + [keys[0] + 12]
                if bar in (16, 36, 37):
                    hand = hand[k::2]
                for i, m in enumerate(hand):
                    delay = (.09 if coda else .023 if thin or opening else .009) * i
                    self.note("keys", b+at+delay, m, d,
                              .121*w*energy*(1.12 if i == 0 else 1), (i-1.5)*.28)
            if (8 <= bar < 12 or 20 <= bar < 27 or wide or 44 <= bar < 47):
                for i, m in enumerate((keys[0]+12, keys[2], keys[3]+12)):
                    self.note("bow", b+.013*i, m, 4.18, (.056 if wide else .037)*energy,
                              (-.75, .11, .69)[i])

    def pens(self):
        # The first seven marks and their landing pitch come from the
        # archived chart. Three hands pass them around a fixed point.
        motif = [n["st"] for n in CHART["notes"][:8]]
        def circle(b, notes, step, level, start=0, reverse=False, octave=0):
            for i, st in enumerate(notes):
                hand = (start + (-i if reverse else i)) % 3
                kind, pan = (("green", -.83), ("blue", .05), ("violet", .82))[hand]
                self.note(kind, b + step*i, 62 + st + octave, step*1.48,
                          level*(.88 if i%2 else 1.05), pan)
        circle(2, motif, .50, .225)
        circle(6.75, motif[2:6], .25, .15, 2, True)
        circle(9.5, [3, 7, 12], .50, .22, 1)
        # Count in. A single contact against each number.
        for i in range(4):
            self.kit_at(12+i+.016, "tap", .22, -.25+.16*i, 1.15+i*.12)
        for i, bar in enumerate(PASSES):
            b = 4*bar
            if i != 1:
                circle(b+5.48, motif[4:], .5, [.139, 0, .186, .129][i], i, True)
            if i == 2:
                circle(b, motif, .5, .102)
            if i in (0, 2, 3):
                circle(b+12.05, [10, 7, 5], .5, .105, 1, True)
            # The group inhales here. The little instrument finishes the
            # word "in" before the hand starts to turn on "spinning".
            circle(b+17.48, [3, 7, 10, 12], .49, .228 if i != 1 else .149, 2)
            if i == 1:
                circle(b+23, [0, 7], .5, .124)
            else:
                circle(b+22.5, [0, 2, 5], .5, .153, i, True)
                circle(b+25, [7, 12, 14], .5, .134, 1)
            if i in (0, 1):
                circle(b+30.5, [3, 0], .5, .171, 2, True, 12)
            else:
                circle(b+29.96, [3, 0, 7, 12, 10, 8], .25, .213, 2, True)
        circle(55, [0, 5, 7], .25, .114)
        circle(61.25, motif, .25, .19, 1, True)
        circle(103.75, [0, 7, 10, 12], .5, .132)
        # The last small circle gradually runs out of hands.
        circle(180.5, motif[:3], .5, .11)
        circle(187.5, motif[3:7], .5, .156, 2, True)
        circle(191.5, [8, 7, 3], .5, .181, 1)
        self.note("blue", 193, 74, 1.8, .165, -.12)

    def redraw(self):
        voices = list(draw(self.voices["trio"], self.chords[4:12]))
        for index, bar in enumerate(PASSES):
            for pen, wave in voices:
                if index == 1:
                    continue
                beat = np.arange(len(wave)) / (SR*BEAT)
                if index == 0:
                    gain = np.interp(beat, [0, 16, 18, 23, 25, 27],
                                     [0, 0, .047, .054, .06, 0])
                elif index == 2:
                    gain = np.interp(beat, [0, 7, 12, 16, 20, 24, 29, 31],
                                     [.11, .079, .052, .094, .14, .126, .15, .087])
                else:
                    start = {"blue": 8, "green": 10, "violet": 12}[pen]
                    gain = np.interp(beat, [0, start-.1, start+.5, 16, 20, 23, 24, 31],
                                     [0, 0, .084, .14, .112, .168, 0, 0])
                a = frame(bar*4)
                self.parts["pens"][a:a+len(wave)] += wave*gain[:, None]
                if index == 3:
                    # Let each hand finish its bird after the singers.
                    wait = {"green": 2.25, "blue": 2.75, "violet": 3.25}[pen]
                    start = a + frame(26+wait)
                    end = min(len(wave), frame(29.25))
                    call = fade(wave[frame(26):end], .12, .38)
                    self.parts["pens"][start:start+len(call)] += .147*call

    def spin(self):
        # The last "spinning away" sends the three taps around in a circle.
        # Three taps per beat, then just the air, then one last stamp.
        for i in range(24):
            beat = 160 + i/3
            pan = .94 * np.sin(i*np.pi/6)
            speedup = .92 + i/29
            self.kit_at(beat, "tap", .16+i*.004, pan, speedup)
            self.kit_at(beat+.023, "hat-closed", .116, -pan, speedup)
            if i % 3 == 0:
                self.kit_at(beat, "clap", .12+i*.006, -pan, 1.54-i*.031)
        self.carve(167.91, 172.93, names=("drums", "bass", "keys", "pens"))
        self.kick(173, .98)
        self.note("bass", 173, 34, 1.63, .333)
        for i, midi in enumerate(VOICINGS["Bbmaj7"][1:]):
            self.note("keys", 173+.032*i, midi, 2.36, .129, (i-1.5)*.57)

    def splice(self):
        # Play the same piece of the belt at progressively smaller lengths.
        # Only the players get caught. The lead continues in real time.
        def skip(b, steps):
            a = frame(b)
            for part in ("drums", "bass", "keys", "pens"):
                x = self.parts[part]
                loop = x[a:a+frame(max(steps))].copy()
                p = a
                for dur in steps:
                    n = frame(dur)
                    x[p:p+n] = fade(loop[:n], .002, .009)
                    p += n

        self.carve(15.38, 16)
        self.carve(46.9, 48)
        self.carve(63.12, 64)
        self.carve(74.40, 76.47)
        skip(108, [.5, .5, .5, .25, .25] + [.125]*4)
        self.carve(110.50, 112)
        skip(122, [.25, .25, .125, .125, .125, .125])
        self.carve(123, 124.5)
        self.carve(143.42, 150, names=("drums", "bass", "pens"))
        self.carve(143.42, 148, .71, names=("keys",))
        self.carve(150, 152, names=("bass",))
        self.carve(173.9, 176, names=("bass", "drums", "keys"))
        # The original lesson has its own regular pulse. Hand it the time.
        self.carve(178.00, 184, names=("drums", "bass"))

    def room(self, band_only=False):
        p = self.parts
        # Very short diffuse room on the performers. For a few sustained
        # syllables, answer across the page three sixteenths later.
        bus = "band_room" if band_only else "space"
        if band_only:
            p[bus] = np.zeros_like(p["space"])
        wet = p[bus]
        vocal = 0 if band_only else .217*p["lead"] + .42*p["choir"]
        send = (vocal + .275*p["keys"]
                + .31*p["pens"] + .055*p["drums"]).mean(axis=1)
        send[frame(196):] = 0
        rng = np.random.default_rng(6925546)
        t = clock(1.23)
        for channel in (0, 1):
            ir = rng.normal(size=len(t)) * np.exp(-5.1*t)
            ir[:round(SR*.027)] = 0
            ir /= np.linalg.norm(ir)
            ir = filt(ir, [230, 6500], "bandpass")
            wet[:, channel] += signal.oaconvolve(send, ir.astype("float32"))[:LENGTH]
        for bar in ([] if band_only else PASSES):
            for beat, length in [(6.6, 1.1), (11.54, .96), (16.04, 1.51), (29, 2.41)]:
                a = frame(bar*4+beat)
                x = p["lead"][a:a+frame(length)].mean(axis=1)
                x = fade(filt(x, [300, 3550], "bandpass"), .045, .098)
                for j in range(1, 4):
                    self.add("space", bar*4+beat+j*.75, x, .20*.54**(j-1), .71*(-1)**j)
        self.carve(74.40, 76.42, .91, (bus,))
        self.carve(110.62, 112, .83, (bus,))
        wet[frame(194):] = fade(wet[frame(194):], 0, 2.92)

    def balance(self):
        p = self.parts
        lead = p["lead"]
        # Let the back row yield to the initial /k/ in the February 5 take.
        self.carve(113.35, 113.59, .66, ("choir", "keys", "pens"))
        a, z = frame(113.38), frame(113.55)
        lead[a:z] += .62*fade(filt(lead[a:z], 1950), .015, .017)
        # Control the fundamental of the phone recordings without flattening
        # the syllable attacks. Carve into the accompaniment under speech.
        lead[:] = .81 * np.tanh(lead/.73)
        lead[:] = filt(lead, 84)
        word = np.sqrt(ndimage.uniform_filter1d(lead.mean(axis=1)**2, round(.074*SR)).clip(0))
        word = ndimage.uniform_filter1d(np.clip(word/.135, 0, 1), round(.06*SR))
        for name, pump, hole in (("bass", 1, .08), ("keys", .75, .16),
                                 ("pens", .38, .19), ("choir", .15, .08),
                                 ("space", .3, .16), ("band_room", .3, .16)):
            p[name] *= ((1-pump*(1-self.duck)) * (1-hole*word))[:, None]
        p["drums"][:] = .726 * np.tanh(p["drums"]/.625)
        p["bass"][:] = filt(p["bass"], 31)
        p["keys"][:] = 1.28 * filt(p["keys"], 115)
        # High pass the side channel only. The floor stays in the middle.
        for name, x in p.items():
            side = .5*(x[:, 0]-x[:, 1])
            if np.any(side):
                width = {"keys": 1.68, "pens": 1.58, "choir": 1.56,
                         "drums": 1.31, "space": 1.55, "band_room": 1.55}.get(name, 1)
                correction = width*filt(side, 155) - side
                x[:, 0] += correction
                x[:, 1] -= correction
            x[:] = fade(x, .006, .19)
            if not np.isfinite(x).all() or not np.any(x):
                raise ValueError(f"bad bus: {name}")

    def print_mix(self):
        self.voices_in()
        self.floor()
        self.band()
        self.pens()
        self.redraw()
        self.splice()
        self.spin()
        self.room()
        self.room(band_only=True)
        self.balance()
        band = self.parts.pop("band_room")
        path = OUT / "stems"
        path.mkdir(parents=True, exist_ok=True)
        mix = np.zeros_like(self.parts["lead"])
        for name, x in self.parts.items():
            print(name, "peak %.2f rms %.2f" % (np.max(abs(x)), np.sqrt(np.mean(x*x))))
            sf.write(path / (name+".wav"), x, SR, subtype="FLOAT")
            mix += x
        sf.write(OUT / "premaster.wav", mix, SR, subtype="FLOAT")
        # Print two time-aligned parts with their own return. Leave headroom
        # for recombining in a DAW. 2 * (voices + band) restores the premix.
        for part in ("keys", "bass", "drums", "pens"):
            band += self.parts[part]
        for name, x in (("band", band), ("voices", mix-band)):
            if np.max(abs(x)) >= 2:
                raise ValueError(f"stem would clip: {name}")
            sf.write(OUT / (name+".flac"), .5*x, SR, subtype="PCM_24")
        cues = dict(title=TITLE, rate=SR, seconds=LENGTH/SR, bpm=60/BEAT, passes=PASSES,
                    bars=[dict(n=i, start=round(i*BAR, 3), chord=c)
                          for i, c in enumerate(self.chords)], cuts=self.cues)
        (OUT / "score.json").write_text(json.dumps(cues, indent=2) + "\n")


def ffmpeg(*args):
    subprocess.run(["ffmpeg", "-v", "error", "-y", *map(str, args)], check=True)


def lyrics():
    """The line clock follows the sung pickup. Spoken cues are in source time."""
    lines = [(.168, "Here's a factory."), (1.16, ""),
             (7.02, "A one, two, ready, and"),
             (29.37, "So this is a single whistlegraph piece"),
             (32.91, "And it has a score"),
             (34.03, "And it can be performed the same way every time."),
             (36.48, ""), (24*BAR-PRE, "Factory cookie cutter personality"),
             (64.59, ""), (106.20, "I hear a bird, a bird, a bird, a bird"),
             (114.26, ""), (116.30, "Tweet, tweet"), (117.54, "")]
    for n in PASSES:
        t = n*BAR
        ending = "personalities" if n in (4, 28) else "personality"
        lines.extend([(t-PRE, "Factory cookie cutter "+ending),
                      (t+7.91*BEAT, "We must break free from the states that we're in"),
                      (t+19.58*BEAT, "Spinning away"),
                      (t+23.91*BEAT, "I hear a bird")])
    result = [f"[ti:{TITLE}]", "[ar:Whistlegraph Dot Org]"]
    for at, line in sorted(lines):
        m, cs = divmod(round(at*100), 6000)
        result.append(f"[{m:02d}:{cs/100:05.2f}]{line}")
    return "\n".join(result) + "\n"


def measure(path):
    r = subprocess.run(["ffmpeg", "-hide_banner", "-nostats", "-i", str(path),
                        "-af", "ebur128=peak=true:framelog=quiet", "-f", "null", "-"],
                       check=True, capture_output=True, text=True)
    s = r.stderr.rsplit("Integrated loudness:", 1)[-1]
    stats = {key: float(re.search(key + r":\s*([-\d.]+)", s)[1]) for key in ("I", "LRA", "Peak")}
    print(path.name, stats, flush=True)
    return stats


def master(target=-10.6):
    premix = OUT / "premaster.wav"
    ceiling = db(-2.58)
    wav = OUT.parent / (STEM+".wav")
    mp3 = wav.with_suffix(".mp3")
    gain = target - measure(premix)["I"] + .56
    # Keep the gain constant. Do all the non-linear work at four times
    # the session rate and measure again on the way back down.
    steps = [f"volume={gain:.3f}dB", "aresample=192000", "asoftclip=type=tanh:threshold=0.95",
             f"alimiter=limit={ceiling:.7f}:attack=5:release=85:level=disabled:latency=1",
             "aresample=48000", f"atrim=end_sample={LENGTH}"]
    print("master", ",".join(steps), flush=True)
    metadata = ["-metadata", f"title={TITLE}", "-metadata", "artist=Whistlegraph Dot Org"]
    ffmpeg("-i", premix, "-af", ",".join(steps), "-c:a", "pcm_s24le", *metadata, wav)
    if sf.info(wav).frames != LENGTH:
        raise ValueError(f"master duration: {sf.info(wav).frames}")
    measure(wav)
    ffmpeg("-i", wav, "-c:a", "libmp3lame", "-b:a", "320k", *metadata, mp3)
    ffmpeg("-i", wav, "-c:a", "aac", "-b:a", "256k", OUT / "decode-test.m4a")
    wav.with_suffix(".lrc").write_text(lyrics(), encoding="utf-8")


if __name__ == "__main__":
    cli = argparse.ArgumentParser(description=__doc__)
    cli.add_argument("--remaster", action="store_true", help="reuse the last premaster")
    args = cli.parse_args()
    if not args.remaster:
        Mix().print_mix()
    master()
