"""Two settings of the new Factory line at three beats to Charlie's four."""
import json
from factory_choir import BAR, BEAT, OUT, LINES, RHYTHM, SOURCES

KEYS = {
    "D9": (38, 50,57,64,66,69), "Gmaj9": (31, 50,55,59,66,69),
    "Bm9": (35, 54,57,62,66,73), "A11": (33, 52,55,59,62,69),
    "D/F#": (30, 50,57,62,64,69), "Em9": (40, 52,55,59,62,66),
    "A13": (33, 52,55,59,61,66), "D6": (38, 50,54,59,62,69),
    "A/C#": (37, 52,57,61,64,69), "G6/B": (35, 50,55,59,64,67),
    "D/A": (33, 50,54,57,64,69), "G/D": (38, 50,55,59,62,67),
}
SETTINGS = [
    ("Sky", "D9 Gmaj9 Bm9 A11 D/F# Gmaj9 Em9 A13 Bm9 Gmaj9 Em9 D6"),
    ("Steps", "D9 G/D G6/B A13 D9 Gmaj9 Em9 A/C# Bm9 G6/B A11 D9"),
]


def choices():
    film, pitches, turns = LINES["lead"]
    points = sorted([*zip(RHYTHM, pitches), *turns])
    notes = [dict(start=a*BEAT, dur=(b-a)*BEAT*.93, midi=m)
             for (a,m),(b,_) in zip(points,points[1:]+[(35.67,0)])]
    res = []
    for n,(name,changes) in enumerate(SETTINGS,1):
        chords = [dict(name=key, at=i*BAR, duration=BAR-.035, bass=KEYS[key][0],
                       notes=list(KEYS[key][1:])) for i,key in enumerate(changes.split())]
        res.append(dict(id=f"{n:02d}", name=name, chords=chords, notes=notes,
                        duration=BAR*12+.32, bpm=60/BEAT, rhythm="3 against 4",
                        source="https://whistlegraph.org/post/"+SOURCES[film][0]))
    return res


def progression():
    record = json.loads((OUT/"beds/elected.json").read_text())
    chosen = next(s for s in choices() if s["id"]==record["id"])
    if any(record.get(k)!=v for k,v in chosen.items()):
        raise ValueError("Check election after changing the harmony or melody")
    return [c["name"] for c in chosen["chords"]]


if __name__ == "__main__":
    OUT.mkdir(exist_ok=True, parents=True)
    (OUT/"settings.json").write_text(json.dumps(choices(), indent=2)+"\n")
