"""Render the D-minor invention for Jeffrey's four lines and three sine voices."""
from pathlib import Path
import json
import subprocess
import sys
import tempfile

import numpy as np
import pyloudnorm
import soundfile as sf
from scipy.signal import butter, sosfilt

LANE = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(LANE.parent / "aesthetina/bin"))
from voice import LIB, PFS as RATE, phrase_analysis, sing_phrase

BEAT = 60 / 96
PRE = .24
BAR = 3
soft = "--soft" in sys.argv
out = LANE / "out/sine-invention"
out.mkdir(exist_ok=True)
length = round((PRE + 40 * BAR * BEAT + 1.1) * RATE)
bed = np.zeros((length, 2), np.float32)
lead = np.zeros(length, np.float32)

# Each bar specifies the actual bass and the two inner chord tones above it.
# D minor -> A minor -> F-major sequence -> dominant pedal -> Picardy third.
theme_chords = [(38,53,57), (46,53,62), (43,58,64), (45,55,61),
                (41,57,62), (43,58,62), (40,55,58), (45,55,61)]
answer_chords = [(bass-5, low-5, high-5) for bass,low,high in theme_chords]
episode = [(41,57,60),(40,55,60),(38,53,57),(37,55,57),
           (43,58,62),(41,57,62),(40,55,58),(45,55,61)]
coda = [(46,53,62),(43,58,62),(41,57,62),(40,55,58),
        (45,53,62),(45,55,61),(38,54,57),(38,54,57)]
changes = theme_chords + answer_chords + episode + theme_chords + coda

def sine(start, beats, midi, gain, pan, *, pluck=False):
    seconds = beats * BEAT
    t = np.arange(round(seconds*RATE))/RATE
    attack = .012 if pluck else .038
    release = min(.095, seconds*.35)
    env = np.sin(np.pi/2*np.minimum(1,t/attack))**2
    env *= np.sin(np.pi/2*np.clip((seconds-t)/release,0,1))**2
    env *= .42 + .58*np.exp(-t/(.17 if pluck else .75))
    note = gain * env * np.sin(2*np.pi*440*2**((midi-69)/12)*t)
    i = round((PRE+start*BEAT)*RATE)
    bed[i:i+len(t)] += note[:,None]*[np.cos((1+pan)*np.pi/4),np.sin((1+pan)*np.pi/4)]

# Line positions are vowel onsets, in quarter notes from the first syllable.
words = ("pill","bricker","butter","quicker")
long_rhythm = [(0,.75,1,1.5,3), (0,.75,1.5,3), (0,.75,1.5,3), (0,1.5)]
subject = [(62,65,64,69,65),(67,65,64,61),(65,64,62,67),(67,64)]
takes = [("deadpan","curious","plain","excited"),
         ("plain","sad","sad","tired")]
if soft:
    takes = [("sad","tired","plain","tired"), ("tired","sad","sad","tired")]

def load_takes():
    """Decode the little phrase bank together on a fleet worker."""
    directory = LIB.parent / "phrases"
    slugs = list(dict.fromkeys(f"{word}-{mood}" for palette in takes for word,mood in zip(words,palette)))
    slots = []
    inputs, ff_inputs, filters = [], [], []
    for i,slug in enumerate(slugs):
        end = json.loads((directory/f"{slug}.json").read_text())["syllables"][-1][1]
        slots.append(int(np.ceil(end+1)))
        inputs.extend(["--input",f"v{i}={directory}/{slug}.mp3"])
        ff_inputs.extend(["-i",f"@input:v{i}"])
        filters.append(f"[{i}:a]aresample={RATE},aformat=channel_layouts=mono,apad,atrim=duration={slots[-1]},asetpts=PTS-STARTPTS[a{i}]")
    filters.append("".join(f"[a{i}]" for i in range(len(slugs)))+f"concat=n={len(slugs)}:v=0:a=1[all]")
    with tempfile.TemporaryDirectory() as tmp:
        bank = Path(tmp)/"phrases.wav"
        subprocess.run(["ac-render",*inputs,"--output",str(bank),"--duration",str(sum(slots)),
                        "--",*ff_inputs,"-filter_complex",";".join(filters),"-map","[all]",
                        "-c:a","pcm_f32le","@output"],check=True)
        pcm,rate = sf.read(bank)
    assert rate == RATE and len(pcm) == RATE*sum(slots)
    start = 0
    for slug,slot in zip(slugs,slots):
        stop = start+slot*RATE
        phrase_analysis("jeffrey",slug,pcm=pcm[start:stop])
        start=stop

load_takes()
def sing(bar, line, notes, rhythm, hold, mood, gain=1., offset=0):
    key = f"{words[line]}-{mood}"
    pre, y = sing_phrase("jeffrey", key, np.asarray(rhythm)*BEAT, notes, hold*BEAT,
                         halo=.018 if soft else .045, nat=.28 if soft else .19,
                         vib=.075 if soft else .09, seed=bar+1)
    y = sosfilt(butter(2,85,fs=RATE,btype="highpass",output="sos"), y)
    if soft:
        # Ease the bright edges of the same performance without losing its diction.
        body = sosfilt(butter(1,2500,fs=RATE,output="sos"), y)
        y = .67*y + .33*body
    rms = np.sqrt(np.mean(y*y))
    y *= gain * min(.23/(rms+1e-9), 2.4)
    i = round((PRE+(bar*BAR+offset)*BEAT-pre)*RATE)
    cut = max(-i,0)
    lead[max(0,i):i+len(y)] += y[cut:]

# Countermelody: the sine treble takes the foreground in the holes between words.
replies = [(69,67,65,64),(65,67,69,70),(70,69,67,65),(64,62,61,57),
           (69,67,65,64),(67,69,70,67),(70,69,67,65),(64,62,61,57)]
for bar,(bass,inner,upper) in enumerate(changes):
    t = bar*BAR
    last = bar==39
    sine(t,3.05 if last else 1.92,bass,.30,0)
    if not last:
        sine(t+2,.95,bass+12,.13,-.12)
    for pitch,pan,level in [(inner,-.46,.108),(upper,.46,.094)]:
        sine(t+.035,2.90,pitch,level,pan)
    if bar<16 or 24<=bar<32:
        shift = -5 if 8<=bar<16 else 0
        reply = replies[bar%8]
        # On the return the counter enters a beat earlier.
        offsets = (.5,1,1.5,2) if bar>=24 else (1,1.5,2,2.5)
        if bar%2 or bar>=24:
            for at,n in zip(offsets,reply):
                sine(t+at,.50,n+shift,.159 if bar%2 else .091,.38,pluck=True)
    elif bar<24:
        # Moving eighth notes in contrary motion through the descending bass.
        for j,n in enumerate((inner,upper,inner+12,upper,inner+12,upper)):
            sine(t+j*.5,.46,n,.115,-.3,pluck=True)
    elif bar in (33,35,37):
        for j,n in enumerate(({33:(70,69,67,65),35:(67,65,64,62),37:(64,62,61,57)})[bar]):
            sine(t+1+j*.5,.48,n,.115,.35,pluck=True)

for section, shift in [(0,0),(8,-5),(24,0)]:
    for line,notes in enumerate(subject):
        bar=section+line*2
        sing(bar,line,[p+shift for p in notes],long_rhythm[line],1.55,
             takes[(section//8)%2][line])
    # The lower instrument answers the first sung entry with its five-note figure.
    for at, length_beats, n in zip(long_rhythm[0],(.72,.24,.48,1.45,1.32),subject[0]):
        sine((section+2)*BAR+at,length_beats,n-7+shift,.175,-.45,pluck=True)

short = [(0,.5,.75,1,2),(0,.5,1,2),(0,.5,1.5,2),(0,1)]
sequence = [(65,69,67,72,69),(67,65,64,60),(65,64,62,57),(64,61),
            (67,70,69,74,70),(69,67,65,62),(67,65,64,58),(64,61)]
for j, notes in enumerate(sequence):
    k = j%4
    sing(16+j,k,notes,short[k],.77,takes[j//4][k],.97)

closing = [(65,70,69,74,70),(67,65,64,62),(65,64,62,61),(61,62)]
for k,notes in enumerate(closing):
    # The leading tone on "quick-" resolves on "-er" as the major third enters.
    bar = (32,34,36,37)[k]
    rhythm = short[k] if k==2 else long_rhythm[k]
    if k==3: rhythm=(0,1)
    sing(bar,k,notes,rhythm,3.1 if k==3 else (0.8 if k==2 else 1.45),
         takes[0][k],offset=2 if k==3 else 0)

# A small stereo room for the soloist. The oscillators keep their clean attacks.
mix = bed.copy()
for ch, taps in enumerate([[(.029,.09),(.082,.049),(.196,.055)],
                           [(.037,.085),(.106,.055),(.229,.045)]]):
    mix[:,ch] += lead*(.65 if soft else .87)
    for delay, gain in taps:
        d = round(delay*RATE)
        mix[d:,ch] += lead[:-d]*gain
# Soft peak control and one static trim. No oscillator is distorted in isolation.
mix = np.tanh(1.30*mix)
meter = pyloudnorm.Meter(RATE)
gain = min(10**((-13-meter.integrated_loudness(mix))/20),
           .85/np.max(np.abs(mix)))
mix *= gain
assert np.isfinite(mix).all()
path = out/("not-a-bricker-sine-invention-soft.wav" if soft else "not-a-bricker-sine-invention.wav")
sf.write(path,mix,RATE,subtype="PCM_24")
print(path, f"{len(mix)/RATE:.2f} seconds, {meter.integrated_loudness(mix):.2f} LUFS")
