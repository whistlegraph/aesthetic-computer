"""Transcription of three moving pens in Whistlegraph post 6925546179275099397.

Each row is one of the trio's score pins (seconds on the film). Read the tips
on a 260 px wide frame, relative to the red dot, x right and y down. Approximate
to a few pixels. Leave out the count, duplicate holds and hands out of frame.
"""
import numpy as np
from scipy import signal

from factory_score import BEAT, VOICINGS, hz
from factory_voices import BEATS, PINS, PRE, SR, fade

#  time     green       blue      violet
TRACK = [
    (2.86,   (9,-27),   (-30,29),  (43,17)),
    (3.22,   (8,-45),   (-28,49),  (51,6)),
    (3.54,   (-16,-32), (-29,45),  (47,-7)),
    (4.14,   (-2,-27),  (-14,47),  (41,8)),
    (4.42,   (-15,-19), (-22,36),  (33,-5)),
    (4.81,   (-17,-32), (-13,52),  (48,-8)),
    (5.08,   (-28,-24), (-2,53),   (41,-23)),
    (5.39,   (-18,-16), (0,44),    (31,-6)),
    (7.12,   (-31,-23), (4,51),    (40,-24)),
    (7.87,   (-29,-27), (-4,59),   (54,-14)),
    (8.55,   (-39,-4),  (6,51),    (38,-26)),
    (9.16,   (-32,-22), (14,48),   (34,-40)),
    (9.85,   (-30,-17), (2,38),    (31,-15)),
    (10.24,  (-30,-13), (7,40),    (30,-20)),
    (10.57,  (-30,-19), (5,47),    (31,-18)),
    (11.14,  (-34,-49), (1,66),    (64,-33)),
    (11.47,  (-53,-61), (7,80),    (71,-48)),
    (11.84,  (-46,-39), (7,67),    (61,-42)),
    (12.36,  (-50,-52), (4,75),    (63,-45)),
    (12.96,  (21,-42),  (-36,70),  (88,5)),
    (13.19,  (22,-56),  (-42,70),  (79,-3)),
    (13.86,  (-10,-56), (-35,70),  (80,-15)),
    (14.29,  (-49,-32), (17,59),   (42,-38)),
    (15.31,  (-38,-79), (-16,80),  (95,-29)),
    (16.06,  None,      (12,79),   (78,-53)),
    (17.27,  (-47,16),  (13,26),   (16,-12)),
    (17.83,  (-29,12),  (25,32),   (16,-23)),
    (19.04,  None,      None,      (47,-32)),
]
PENS = ("green", "blue", "violet")


def paths():
    pins = PINS["trio"]
    for i, pen in enumerate(PENS):
        rows = [(BEATS[pins.index(row[0])], *row[i+1]) for row in TRACK if row[i+1]]
        yield pen, np.array(rows).T


def vowel(x):
    """Use the actual unison 'I' as an organ stop, retaining the first ten partials."""
    start = round((24.34 * BEAT + PRE)*SR)
    sound = x[start:start+round(.27*SR)]
    freq, power = signal.periodogram(sound, SR, "hann", nfft=65536)
    partials = [np.sqrt(power[abs(freq-n*hz(50)) < 38].sum()) for n in range(1, 11)]
    return partials / np.linalg.norm(partials)


def stroke(keys, contour, ticks, beats, amp, bend, end):
    """The height of the tip chooses a chord tone. Slide across long strokes."""
    t = np.arange(round(end*BEAT*SR)) / SR
    # Piecewise transitions. The longer the visible move, the longer
    # the slide. Cross into a new harmony cleanly at the next bar line.
    times, degrees = [], []
    for i, beat in enumerate(beats):
        notes = keys[min(7, int(beat//4))]
        s = np.argmin(abs(notes - contour[i]))
        if times and degrees[-1] != notes[s]:
            glide = min(.27, .42*(beat-beats[i-1]), .034+.015*abs(degrees[-1]-notes[s]))
            times.append(beat-glide)
            degrees.append(degrees[-1])
        times.append(beat)
        degrees.append(notes[s])
    semis = np.interp(t, np.array(times)*BEAT, degrees)
    semis += .114 * np.sin(2*np.pi*(4.7+bend)*t) + .08*bend
    phase = (2*np.pi/SR)*np.cumsum(hz(semis))
    y = sum(g*np.sin((i+1)*phase+.41*i) for i,g in enumerate(amp))
    envelope = np.interp(t/BEAT, beats, ticks)
    return fade(.83*y*envelope, .123, .25)


def draw(voice, names):
    """Return stereo players. The red dot stays at the center of the drum."""
    amp = vowel(voice)
    for i, (pen, (bt, x, y)) in enumerate(paths()):
        # Give each its own register and brightness, just as in the opening.
        partials = amp * np.geomspace(1., (.66, .35, .88)[i], len(amp))
        keys = [np.array(VOICINGS[n][1:]) + 12*(i != 1) for n in names]
        register = [71, 58, 74][i]
        contour = register + (np.median(y)-y)*.18
        # Shade long travel, accent a change of direction.
        dist = np.sqrt(np.diff(x)**2 + np.diff(y)**2)
        ticks = np.clip(.57+np.r_[0, dist]/64, .54, 1.14)
        end = bt[-1] + .23
        bow = stroke(keys, contour, ticks, bt, partials, i-1, end)
        at = np.arange(len(bow))/(BEAT*SR)
        pan = np.interp(at, bt, np.clip(x/53, -.96, .96))
        a = (pan+1)*np.pi/4
        yield pen, (bow[:, None]*np.column_stack((np.cos(a), np.sin(a)))).astype("float32")
