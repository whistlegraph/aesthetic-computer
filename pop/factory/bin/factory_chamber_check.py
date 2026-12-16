"""Export editable notes, verify the melody and stems, make the listening comparison."""
import csv
import hashlib
import json
import subprocess

import mido
import numpy as np
import soundfile as sf

from factory_chamber import (FIRST, GRID, N, MELODY, OFFS, PASSES, Q, SR, TRIO, WORDS, STEM,
                             OUT, ARCHIVE, CHECKS, SECTIONS, ffmpeg, read, fade)
from factory_reprise import SOURCE

PROGRAM = {"violin":40,"viola":41,"cello":42,"pizz":45,"harp":46,
           "clarinet":71,"flute":73,"glock":9}
PPQ = 1500  # 400 ms preroll is 820 ticks exactly at 82 BPM.


def tick(b):
    return round((FIRST/Q+b)*PPQ)


def addtrack(file, name, events):
    tr = file.add_track(name)
    prev = 0
    for t,priority,evt in sorted(events,key=lambda item:item[:2]):
        tr.append(evt.copy(time=t-prev))
        prev = t


def save_notes(notes):
    midi = mido.MidiFile(type=1,ticks_per_beat=PPQ)
    meta = [(0,0,mido.MetaMessage("time_signature",numerator=4,denominator=4)),
            (0,1,mido.MetaMessage("set_tempo",tempo=mido.bpm2tempo(82))),
            (0,2,mido.MetaMessage("key_signature",key="Dm"))]
    for bar,caption in [(0,"Trio"),(8,"Ballad"),(10,"Solo"),(18,"Instruments"),
                        (24,"Return"),(32,"A bird")]:
        meta.append((tick(bar*4),3,mido.MetaMessage("marker",text=caption)))
    addtrack(midi,"Factory - 82 BPM",meta)
    for channel,(family,program) in enumerate(PROGRAM.items()):
        events = [(0,0,mido.Message("program_change",channel=channel,program=program))]
        next_onset = {}
        for note in reversed(sorted((n for n in notes if n["instrument"]==family),
                                    key=lambda n:n["beat"]+n["offset"]/Q)):
            pitch = note["midi"]
            a = tick(note["beat"]+note["offset"]/Q)
            end = a+round(PPQ*note["dur"])
            z = min(end,next_onset.get(pitch,end))
            if z==a:
                continue
            next_onset[pitch] = a
            vol = int(np.clip(round(98*np.sqrt(note["gain"]/.58)),27,120))
            events.extend([(a,2,mido.Message("note_on",channel=channel,note=pitch,velocity=vol)),
                           (z,1,mido.Message("note_off",channel=channel,note=pitch,velocity=0))])
        addtrack(midi,family,events)
    path = OUT/"chamber.mid"
    midi.save(path)
    tracks = mido.MidiFile(path).tracks
    assert len(tracks)==1+len(PROGRAM)
    total = sum(evt.type=="note_on" for track in tracks for evt in track)
    assert total==len(notes),(total,len(notes))
    # A separate guide starts right on beat 1. It can be moved in the DAW
    # without moving any of the ensemble parts or the vocal preroll.
    guide = mido.MidiFile(type=0,ticks_per_beat=PPQ)
    single = meta[:3]+[(0,3,mido.Message("program_change",channel=0,program=71))]
    for word,beat,last,n in zip(WORDS,GRID,OFFS,MELODY):
        a = round(beat*PPQ)
        single.extend([(a,4,mido.MetaMessage("lyrics",text=word)),
                       (a,5,mido.Message("note_on",note=int(n)+12,velocity=88)),
                       (round(last*PPQ),3,mido.Message("note_off",note=int(n)+12,velocity=0))])
    addtrack(guide,"Factory - sung line",single)
    guide.save(OUT/"factory-line.mid")
    notes = [x.note for x in mido.MidiFile(OUT/"factory-line.mid") if x.type=="note_on"]
    assert notes==list(MELODY+12)
    return total


def checks():
    parts = json.loads((OUT/"score.json").read_text())["parts"]
    n = save_notes(parts)
    # Each reading doubles the original contour on instruments in one
    # of the two upper octaves. Check onsets before bow-attack offsets.
    counts = []
    for bar in PASSES:
        correct = [any(part["feature"] and abs(part["beat"]-4*bar-b)<.001
                       and part["midi"]-m in (12,24) for part in parts)
                   for b,m in zip(GRID,MELODY)]
        counts.append(sum(bool(c) for c in correct))
    assert counts==[30]*3
    x = sf.read(OUT/"premaster.wav")[0]
    files = list((OUT/"stems").glob("*.flac"))
    assert len(files)==11
    for f in files:
        info = sf.info(f)
        assert (info.channels,info.samplerate,info.subtype,info.frames)==(2,SR,"PCM_24",N)
        x -= sf.read(f)[0]
    error = float(np.max(abs(x)))
    assert error<1.1e-6
    sources = [OUT.parent/(STEM+".wav"), OUT.parent/(STEM+".mp3"),CHECKS/"decode-test.m4a",
               OUT/"orchestra.wav",OUT/"orchestra.mp3",OUT/"miniature.mp3"]
    for p in (sources[0],sources[3]):
        info = sf.info(p)
        assert (info.channels,info.samplerate,info.subtype,info.frames)==(2,SR,"PCM_24",N)
    data = subprocess.check_output(["node", "pop/bin/master-audit.mjs",*map(str,sources)],text=True)
    (OUT/"audit.tsv").write_text(data)
    stats = list(csv.DictReader(data.splitlines(),delimiter="\t"))
    assert len(stats)==6
    for row in stats:
        assert float(row["dBTP"])<=-2 and float(row["phone_loss"])>=-5 and float(row["mono_loss"])>=-1.5,row
    return dict(stem_error=error,syllables_doubled=counts,instrument_notes=n,
                frames=N,rate=SR,title_degrees=[int(m) for m in MELODY[:3]])


def compare():
    # The opening line in 2021, then the same line with and without the group.
    src = read(ARCHIVE/(SOURCE+".wav"))[round(2.73*SR):round(7.228*SR)]
    slices = [np.column_stack([src,src])]
    for path in [OUT/"orchestra.wav",OUT.parent/(STEM+".wav")]:
        slices.append(read(path)[round((FIRST-.176)*SR):round((FIRST+8*Q-.12)*SR)])
    reel = []
    for x in slices:
        if reel:
            reel.append(np.zeros((round(SR*.485),2)))
        gain = min(.142/np.std(x),.85/np.max(abs(x)))
        reel.append(fade(x,.009,.068)*gain)
    sf.write(CHECKS/"line.wav",np.vstack(reel),SR,subtype="PCM_24")
    ffmpeg("-i",CHECKS/"line.wav","-b:a","192k","-metadata","title=Factory - melody comparison",
           "-metadata","artist=Whistlegraph Dot Org",OUT/"line.mp3")


if __name__=="__main__":
    report = checks()
    compare()
    print(report,flush=True)
    (OUT/"proof.json").write_text(json.dumps(report,indent=2)+"\n")
