"""Three harmonizations of the 25-entry Factory chart."""
import json
import math
from pathlib import Path

LANE = Path(__file__).resolve().parents[1]
OUT = LANE / "out/v4"
POEM = "f-whole-poem"
META = json.loads((LANE / "vox3/.manifest.json").read_text())[POEM]
CHART = json.loads((LANE / "vox3/.chart.json").read_text())[POEM]
D = META["tonic"]
BEAT = 60 / META["bpm"]
BAR = BEAT * 4
TUNING = 69 + 12 * math.log2(D / 440) - 50

# Bass, then the keys from the left hand up. Leave a hole for the low voice.
VOICINGS = {
    "Dm7": (38, 53, 57, 60, 62),
    "Dm9": (38, 53, 57, 60, 64),
    "Bbmaj7": (34, 53, 57, 62, 65),
    "Gm9": (31, 53, 57, 58, 62),
    "C9": (36, 52, 55, 58, 62),
    "C6/9": (36, 52, 55, 57, 62),
    "F/A": (33, 53, 57, 60, 65),
    "F6": (41, 53, 57, 60, 62),
    "Am7": (33, 52, 55, 60, 64),
    "Bb6": (34, 53, 55, 58, 62),
    "A7sus": (33, 52, 55, 57, 62),
    "A7": (33, 52, 55, 57, 61),
}

BEDS = {
    "01": ("Press", "Dm7 Dm7 Dm7 Dm7 Bbmaj7 Bbmaj7 C9 C9"),
    "02": ("Three pens", "Dm7 Bbmaj7 F/A C9 Gm9 C6/9 Dm9 Bbmaj7"),
    "03": ("One pen", "Gm9 Gm9 Am7 Bbmaj7 F6 C6/9 F/A Bb6"),
}


def hz(midi):
    return D * 2 ** ((midi - 50) / 12)


def candidates():
    result = []
    for key, (title, progression) in BEDS.items():
        chords = []
        for i, name in enumerate(progression.split()):
            bass, *keys = VOICINGS[name]
            chords.append(dict(name=name, at=i * BAR, duration=BAR - .08,
                               bass=bass + TUNING, notes=[n + TUNING for n in keys]))
        notes = [dict(start=n["beat"] * BEAT, dur=n["dur"] * BEAT * .92,
                      midi=62 + n["st"] + TUNING) for n in CHART["notes"]]
        result.append(dict(id=key, name=title, chords=chords, notes=notes,
                           duration=BAR * 8 + .5, bpm=META["bpm"], rhythm="fact",
                           source="https://whistlegraph.org/post/6925546179275099397"))
    return result


if __name__ == "__main__":
    OUT.mkdir(parents=True, exist_ok=True)
    (OUT / "candidates.json").write_text(json.dumps(candidates(), indent=2) + "\n")
