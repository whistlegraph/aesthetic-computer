"""Write a sixteenth-note rehearsal score and bar-by-bar arrangement from performance events."""
import csv
import math
import xml.etree.ElementTree as ET

import numpy as np
from scipy.signal import find_peaks


def element(parent, tag, value=None, **attrs):
    node = ET.SubElement(parent, tag, attrs)
    if value is not None:
        node.text = str(value)
    return node


def write_note(measure, pitch, units, chord, before, after):
    note = element(measure, "note")
    if chord:
        element(note, "chord")
    if pitch is None:
        element(note, "rest")
    else:
        step, sharp = ("C0 C1 D0 D1 E0 F0 F1 G0 G1 A0 A1 B0".split())[pitch % 12]
        pos = element(note, "pitch")
        element(pos, "step", step)
        if sharp == "1":
            element(pos, "alter", 1)
        element(pos, "octave", pitch // 12 - 1)
    element(note, "duration", units)
    ties = (["stop"] if before else []) + (["start"] if after else [])
    for direction in ties:
        element(note, "tie", type=direction)
    element(note, "voice", 1)
    element(note, "type", {16: "whole", 8: "half", 4: "quarter", 2: "eighth", 1: "16th"}[units])
    if ties:
        markings = element(note, "notations")
        for direction in ties:
            element(markings, "tied", type=direction)


def score_exports(folder, score, times, ticks, ppq, meter, first_downbeat):
    beats = score["beats_s"]
    if not 0 <= first_downbeat < len(beats):
        raise ValueError("First downbeat index must refer to a supplied or detected beat.")
    steps = 4 * ticks / ppq
    origin = np.interp(beats[first_downbeat], times, steps)
    steps = steps - origin
    beginning = min(0, math.floor(steps[0] + 1e-7))
    end = max(1, math.ceil(np.interp(score["seconds"], times, steps)))
    width = 4 * meter
    boundaries = sorted({beginning, *range(0, end, width), end})
    xml = ET.Element("score-partwise", version="4.0")
    part_list = element(xml, "part-list")
    counts = np.zeros((len(boundaries) - 1, len(score["tracks"])), dtype=int)
    chroma = np.zeros((len(counts), 12))
    bar_times = np.clip(np.interp(boundaries, steps, times), 0, score["seconds"])
    for i, track in enumerate(score["tracks"]):
        part_id = f"P{i+1}"
        element(element(part_list, "score-part", id=part_id), "part-name", track["name"])
        part = element(xml, "part", id=part_id)
        # Event IDs preserve repeated attacks even when consecutive notes share a pitch.
        cells = [{} for _ in range(end - beginning)]
        for index, (a, b, pitch, weight) in enumerate(track["notes"]):
            bar = max(0, np.searchsorted(bar_times, a, side="right") - 1)
            while bar < len(chroma) and bar_times[bar] < b:
                overlap = min(b, bar_times[bar + 1]) - max(a, bar_times[bar])
                chroma[bar, pitch % 12] += max(0, overlap) * weight
                bar += 1
            left, right = np.rint(np.interp([a, b], times, steps)).astype(int)
            for slot in range(max(beginning, left), min(end, max(left + 1, right))):
                cells[slot - beginning][pitch] = index
        for m, (left, right) in enumerate(zip(boundaries, boundaries[1:])):
            number = m if beginning < 0 else m + 1
            measure = element(part, "measure", number=str(number))
            if right - left != width:
                measure.set("implicit", "yes")
            if m == 0:
                attr = element(measure, "attributes")
                element(attr, "divisions", 4)
                sig = element(attr, "time")
                element(sig, "beats", meter)
                element(sig, "beat-type", 4)
                clef = element(attr, "clef")
                low = bool(track["notes"]) and np.median([n[2] for n in track["notes"]]) < 55
                element(clef, "sign", "F" if low else "G")
                element(clef, "line", 4 if low else 2)
            slot = left
            while slot < right:
                current = cells[slot - beginning]
                limit = slot + 1
                while limit < right and cells[limit - beginning] == current:
                    limit += 1
                while slot < limit:
                    units = next(u for u in (16, 8, 4, 2, 1) if u <= limit - slot)
                    prev = cells[slot - beginning - 1] if slot > beginning else {}
                    nxt = cells[slot + units - beginning] if slot + units < end else {}
                    for n, pitch in enumerate(sorted(current) or [None]):
                        tied_in = pitch is not None and prev.get(pitch) == current[pitch]
                        tied_out = pitch is not None and nxt.get(pitch) == current[pitch]
                        write_note(measure, pitch, units, n > 0, tied_in, tied_out)
                    slot += units
            counts[m, i] = len({idx for cell in cells[left-beginning:right-beginning] for idx in cell.values()})
    ET.ElementTree(xml).write(folder / "score.musicxml", encoding="utf-8", xml_declaration=True)
    with (folder / "arrangement.tsv").open("w", newline="") as f:
        writer = csv.writer(f, delimiter="\t")
        names = "C C# D Eb E F F# G Ab A Bb B".split()
        triads = [(names[root] + suffix, [(root + interval) % 12 for interval in intervals])
                  for root in range(12) for suffix, intervals in [("", (0, 4, 7)), ("m", (0, 3, 7))]]
        writer.writerow(["bar", "start_s", "end_s", "triad_candidate", "triad_pitch_share", *[p["name"] for p in score["tracks"]]])
        for m, (a, b) in enumerate(zip(boundaries, boundaries[1:])):
            start, stop = np.interp([a, b], steps, times)
            triad, tones = max(triads, key=lambda item: chroma[m, item[1]].sum())
            total = chroma[m].sum()
            share = float(chroma[m, tones].sum() / total) if total else 0.0
            writer.writerow([m if beginning < 0 else m+1, round(start, 4),
                             round(min(stop, score["seconds"]), 4), triad if total else "", round(share, 3), *counts[m]])
    # Contrast surrounding four-bar windows. Keep the labels descriptive until a listener names the form.
    levels = []
    for a, b in zip(bar_times, bar_times[1:]):
        row = []
        for track in score["tracks"]:
            region = track["rms_1s"][int(a):math.ceil(b)]
            row.append(20 * np.log10(max(1e-6, np.mean(region) if region else 0)))
        levels.append(row)
    values = np.asarray(levels)
    normalized = (values - values.mean(axis=0)) / np.maximum(4, values.std(axis=0))
    delta = np.zeros_like(normalized)
    for i in range(4, len(levels) - 3):
        delta[i] = normalized[i:i+4].mean(0) - normalized[i-4:i].mean(0)
    novelty = np.linalg.norm(delta, axis=1)
    peaks, _ = find_peaks(novelty, distance=6, prominence=max(0.1, np.percentile(novelty, 55) * 0.5))
    with (folder / "section-cues.tsv").open("w", newline="") as f:
        writer = csv.writer(f, delimiter="\t")
        writer.writerow(["bar", "start_s", "largest_level_changes"])
        for i in peaks:
            order = np.argsort(np.abs(delta[i]))[::-1][:3]
            names = [score["tracks"][j]["name"] + (" up" if delta[i, j] > 0 else " down") for j in order]
            writer.writerow([i if beginning < 0 else i+1, round(bar_times[i], 4), ", ".join(names)])
