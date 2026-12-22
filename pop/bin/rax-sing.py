"""AesthetiVox for Slab. Render a set of aligned Jeffrey takes in one process.

rax-sing.py output-directory take-stem ...   (each has .mp3, .json and .score)
rax-sing.py output-directory --guest-names syllable-directory   (notes on stdin)
A take holds several lines. The syllables follow ElevenLabs' letter times.
Keep the consonants, lengthen the vowel nuclei in WORLD, and sing the last
vowel across a turn. Each clip has 360 ms of room for the next to sing over.
"""
import json
import os
from pathlib import Path
import re
import sys

import numpy as np
import pyworld as pw
from scipy.signal import butter, fftconvolve, resample_poly, sosfilt
import soundfile as sf

FS = 24000
STEP = .005
TAIL = .36
# A major, counted from A3. The name hands off on the third. Deaths
# borrow the relative minor. The whistle follows the lead two octaves up.
SCALE = [0, 2, 4, 5, 7, 9, 11]
# repeating pickup, last stressed note, closing notes on the same vowel
TUNES = {
    'pickup': ([0], 0, []),
    'name':   ([0, 1, 0, 4], 2, [1]),
    'rise':   ([0, 2, 1, 2, 4, 2], 4, [5, 4]),
    'walk':   ([1, 2, 4, 2], 1, [2, 0]),
    'lift':   ([1, 2, 0, 2, 1], 4, [2, 4]),
    'drop':   ([4, 2, 1, 2], 0, [-1, 0]),
    'throw':  ([2, 4, 5, 2], 4, [1, 0]),
    'fall':   ([2, 1, 0], 1, [0, -2]),
    'link':   ([2, 1, 0], 1, [2]),
    'bounce': ([2, 0, 2, 4, 1], 2, [4, 2]),
    'win':    ([0, 2, 4, 2, 4], 5, [4, 7]),
}

def midi(degree):
    return 57 + 12 * (degree // 7) + SCALE[degree % 7]

def pitch(n):
    return 440 * 2 ** ((n-69)/12)

def sing(x, syllables, start, tune, *, open_vowel=False):
    # Analyse the whole phrase so adjacent syllables share a continuous
    # spectrum. Retiming only the voiced frames leaves attacks and S's clear.
    f, t = pw.dio(x, FS, frame_period=5, f0_floor=65, f0_ceil=460)
    f = pw.stonemask(x, f, t, FS)
    if np.count_nonzero(f) < 10:
        f, t = pw.harvest(x, FS, frame_period=5, f0_floor=65, f0_ceil=460)
    sp = pw.cheaptrick(x, f, t, FS)
    ap = pw.d4c(x, f, t, FS)
    power = sp.sum(axis=1)
    voiced = (f > 0) & (power > power.max() * 1e-4)
    if voiced.sum() < 3:
        raise ValueError('No vowel in ' + ' '.join(s['text'] for s in syllables))
    if open_vowel:
        # The isolated samples often have a breath or a second glottal
        # attack after the vowel. End on its strongest continuous run.
        frames = np.flatnonzero(voiced)
        runs = np.split(frames, np.flatnonzero(np.diff(frames) > 9) + 1)
        nucleus = max(runs, key=lambda run: power[run].sum())
        stop = min(len(t), nucleus[-1]+4)
        t, sp, ap, power, voiced = (a[:stop] for a in (t, sp, ap, power, voiced))
    edges = [0] + [round(((a['to']+b['from'])/2-start)/STEP)
                   for a,b in zip(syllables,syllables[1:])] + [len(t)]
    motif, end, turn = TUNES[tune]
    # The last voiced syllable owns the cadence, even when the alignment
    # placed a final unvoiced consonant in its own box.
    nuclei = []
    for lo,hi in zip(edges,edges[1:]):
        on = np.flatnonzero(voiced[lo:hi]) + lo
        if len(on) >= 3:
            nuclei.append((lo,hi,on))
    if not nuclei:
        nuclei = [(0,len(t),np.flatnonzero(voiced))]
    stretch = np.ones(len(t))
    # Shorten gaps *inside* a phrase, never a consonant that carries a word.
    stretch[power < power.max()*1e-5] = .45
    targets = []
    for i, (lo,hi,on) in enumerate(nuclei):
        last = i == len(nuclei)-1
        note = end if last else motif[i % len(motif)]
        beats = [note] + (turn if last else [])
        seconds = .175
        if last and tune != 'pickup':
            seconds = .38 if tune in ('name','link') else .72 if tune == 'win' else .62
        # Anchor the hold at the loudest part of a voiced run, so the final
        # consonant releases naturally even on a note spanning three pitches.
        peak = on[np.argmax(power[on])]
        weight = np.exp(-.5*((on-peak)/10)**2)
        extra = max(0, seconds/STEP-len(on))
        stretch[on] += np.minimum(9, extra * weight / weight.sum())
        if open_vowel and not extra:
            stretch[on] = seconds / (STEP * len(on))
        targets.append((on, beats))
    clock = np.cumsum(stretch) - stretch
    u = np.arange(0, clock[-1])
    source = np.interp(u, clock, np.arange(len(t)))
    ix = np.rint(source).astype(int)
    active = voiced[ix]
    # Turn on the vowel, not the unvoiced tail. Portamento between gestures.
    times, lead, third = [], [], []
    for on, notes in targets:
        for j, note in enumerate(notes):
            k = np.searchsorted(clock[on], clock[on[0]] + (clock[on[-1]]-clock[on[0]]) * j / len(notes))
            at = clock[on[k]]
            times += [at-4, at+4]
            lead += [lead[-1] if lead else midi(note)-.6, midi(note)]
            third += [third[-1] if third else midi(note+2), midi(note+2)]
    sec = u * STEP
    vibrato = .27 * np.sin(2*np.pi*5.3*sec) * np.minimum(1, sec/.20)
    melody = pitch(np.interp(u, times, lead) + vibrato)
    harmony = pitch(np.interp(u, times, third) - vibrato*.7)
    # Interpolate the spectral envelope during holds rather than repeating a frame.
    lower = np.floor(source).astype(int)
    frac = (source-lower)[:,None]
    spec = sp[lower]*(1-frac) + sp[lower+1]*frac
    noise = ap[ix].copy()
    noise[active,:60] = np.minimum(noise[active,:60], .18)
    y = pw.synthesize(melody*active, spec, noise, FS, 5)
    dt = np.arange(len(y))/FS
    chord = pw.synthesize(harmony*active, spec * active[:,None] + 1e-16, noise, FS, 5)
    gain = .34 if tune == 'win' else .15 if tune in ('name','link','pickup') else .25
    chord_in = np.clip((dt-clock[targets[-1][0][0]]*STEP+.06)/.12,0,1)
    y += gain * chord * (.25+.75*chord_in)
    # The original Rax whistle moves with the singer's breath.
    env = np.sqrt(np.maximum(0,fftconvolve(y*y, np.ones(960)/960, mode='same')))
    hz = np.interp(dt, sec, melody)
    y += .42 * env * np.sin(2*np.pi*np.cumsum(4*hz)/FS)
    return y

def room(y):
    y = sosfilt(butter(2, 70, 'high', fs=FS, output='sos'), y)
    active = np.flatnonzero(abs(y) > .012*np.max(abs(y)))
    y = y[max(0,active[0]-360):active[-1]+600]
    ramp = min(180,len(y)//4)
    y[:ramp] *= np.linspace(0,1,ramp)
    y[-ramp:] *= np.linspace(1,0,ramp)
    tail = round(TAIL*FS)
    ir = np.random.default_rng(7).normal(size=tail) * np.exp(-np.arange(tail)/(.095*FS))
    ir = sosfilt(butter(2, 4700, 'low', fs=FS, output='sos'), ir)
    wet = fftconvolve(y,ir) / np.linalg.norm(ir)
    y = np.pad(y,(0,tail)) + .25*np.pad(wet,(0,1))
    rms = np.sqrt(np.mean(y[:-tail]**2))
    return .9*np.tanh(y*.145/max(rms,1e-6))

def write(directory, key, audio):
    assert re.fullmatch('[a-z0-9-]+',key)
    dest = directory/(key+'.wav')
    assert np.isfinite(audio).all() and .43 < len(audio)/FS < 12
    tmp = dest.with_suffix('.%s.tmp' % os.getpid())
    sf.write(tmp,audio,FS,format='WAV',subtype='PCM_16')
    tmp.replace(dest)
    print(key, round(len(audio)/FS,2), flush=True)

def guest_names(directory, library, notes):
    for note in notes:
        sample = note['sample']
        assert re.fullmatch('[a-z]+', sample)
        take, rate = sf.read(library/(sample+'.mp3'))
        if take.ndim > 1:
            take = take.mean(axis=1)
        # Keep the consonant at the start of a short isolated recording.
        clip = np.pad(resample_poly(take,FS,rate), round(.04*FS))
        audio = room(sing(clip,[{'text':sample}],0,note['tune'],open_vowel=True))
        write(directory,note['key'],audio)

def render(directory, stem):
    lines = json.loads(Path(stem+'.score').read_text())
    spans = json.loads(Path(stem+'.json').read_text())['syllables']
    take, rate = sf.read(stem+'.mp3')
    if take.ndim > 1:
        take = take.mean(axis=1)
    take = resample_poly(take,FS,rate)
    first = 0
    for line in lines:
        parts = re.split('[ /]+',line['lyric'])
        end = first+len(parts)
        group = spans[first:end]
        assert [s['text'] for s in group] == parts
        lo = 0 if not first else (spans[first-1]['to']+group[0]['from'])/2
        hi = len(take)/FS if end == len(spans) else (group[-1]['to']+spans[end]['from'])/2
        lo = max(lo,group[0]['from']-.095)
        hi = min(hi,group[-1]['to']+.16)
        clip = np.ascontiguousarray(take[round(lo*FS):round(hi*FS)])
        audio = room(sing(clip,group,lo,line['tune']))
        write(directory,line['key'],audio)
        first = end
    assert first == len(spans)

if __name__ == '__main__':
    directory = Path(sys.argv[1])
    directory.mkdir(parents=True,exist_ok=True)
    if sys.argv[2:3] == ['--guest-names']:
        guest_names(directory, Path(sys.argv[3]), json.load(sys.stdin))
    else:
        for stem in sys.argv[2:]:
            render(directory,stem)
