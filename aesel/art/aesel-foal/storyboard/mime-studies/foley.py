"""An 18-second stereo cue sheet for the Foal button, jump, hoofbeats and landings."""
import array
import math
import random
import struct
import sys
import wave

rate = 44100
length = 18
channels = [array.array('f', [0]) * (rate * length) for _ in range(2)]
randomizer = random.Random(75)

def strike(at, duration, hz, end, decay, volume, noise=0, pan=0):
    start = round(at * rate)
    phase = 0
    last = 0
    for i in range(round(duration * rate)):
        t = i / rate
        phase += 2 * math.pi * (hz + (end - hz) * t / duration) / rate
        # A short contact transient followed by the resonant wood or spring.
        hiss = randomizer.uniform(-1, 1)
        sample = volume * min(1, i / 40) * math.exp(-t / decay) * (
            math.sin(phase) + noise * (hiss - last))
        last = hiss
        channels[0][start + i] += sample * math.sqrt((1-pan)/2)
        channels[1][start + i] += sample * math.sqrt((1+pan)/2)

strike(5.72, .07, 930, 260, .018, .38, .23, -.25)
strike(5.81, .24, 260, 1030, .085, .45, .04)
strike(6.26, .16, 310, 94, .041, .44, .11)
for n in range(7):
    at, pan = 6.74 + .37*n, -.80 + .25*n
    strike(at, .13, 296, 103, .033, .40-.016*n, .38, pan)
    strike(at + .11, .095, 235, 120, .026, .31-.013*n, .28, pan)
for at, pan in [(9.88, -.45), (13.17, .45)]:
    strike(at, .14, 472, 198, .030, .24, .37, pan)
raw = bytearray()
for l, r in zip(*channels):
    raw.extend(struct.pack('<hh', int(32767*math.tanh(l)), int(32767*math.tanh(r))))
with wave.open(sys.argv[1], 'wb') as wav:
    wav.setparams((2,2,rate,0,'NONE',''))
    wav.writeframes(raw)
