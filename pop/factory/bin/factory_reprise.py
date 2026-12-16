"""Return to the Feb 4, 2021 Factory melody. Two Music 2 Whistlegraph 2 settings."""
import json

import numpy as np

from factory_score import LANE

OUT = LANE/"out/v6"
CHECKS = OUT/"checks"
TITLE = "factory cookie cutter personality"
SOURCE = "6925546179275099397"
WORDS = ("fac toe ree cook ie cut ter per so na li ties we must break free "
         "from the states that we're in spin ning a way I hear a bird").split()
# Uncropped trio film, seconds. The upper and lower voices separate on
# "li-ties" and "spinning". Keep the upper turn and the low landing.
TRIO = np.array([2.86,3.22,3.54,4.14,4.42,4.81,5.08,5.39,5.73,6.01,6.32,6.63,
                 7.27,7.87,8.55,9.16,9.85,10.24,10.57,11.14,11.47,11.84,
                 13.19,13.86,14.29,14.72,15.31,16.06,17.27,17.83])
# Relative to the first downbeat. "Ree" crosses a beat. "We" gets its
# own downbeat. Reserve the space after "in" for the inhalation.
GRID = np.array([0,.56,1.105,2.46,2.96,3.49,3.94,4.46,5,5.51,6.04,6.59,
                 8,9.01,10.12,11.12,12.31,12.92,13.49,14.49,15.02,15.62,
                 18,19.08,19.79,20.51,21.55,22.77,24.79,25.74])
MELODY = np.array([50,49,50,50,48,46,48,50,50,50,55,54,
                   48,45,50,50,46,48,46,45,43,41,
                   52,46,48,50,45,50,46,46])
END = 28.04
OFFS = np.minimum(np.r_[GRID[1:],END]-.038,
                  GRID+np.array([.40,.40,1.25,.315,.32,.37,.395,.43,.43,.44,.34,1.12,
                                 .89,.65,.72,.84,.50,.39,.51,.44,.42,1.12,
                                 .82,.58,.55,.93,1.02,1.47,.61,2.38]))

# Bass then upper parts, in sounding pitch. The F sharp passing through
# "ties" turns the open D into a dominant for the next phrase.
CHORDS = {
    "Bbmaj9": (34,53,57,60,62), "Dm/A": (33,50,53,57,62),
    "Gm9": (31,50,53,57,58), "D7/F#": (30,50,57,60,66),
    "Cadd9": (36,48,55,62,64), "Fmaj9": (29,48,55,57,64),
    "F/A": (33,48,53,57,65), "C7": (36,48,55,58,64),
    "Dm9": (38,53,57,60,64), "Bb/D": (38,53,58,62,65),
    "A7": (33,52,55,61,64), "Gsus2": (31,50,55,57,62),
    "Gm6": (31,50,55,58,64), "D/F#": (30,50,54,57,62),
    "Dm": (38,50,53,57,62), "Bb6": (34,50,55,58,65),
    "Am7": (33,48,55,57,64), "Csus2": (36,48,55,60,62),
}
SETTINGS = {
    "16": ("Ballad",82,"Bbmaj9 Dm/A Gm9 D7/F# Bbmaj9 Dm/A Gm9 Fmaj9 Fmaj9 C7 Bbmaj9 Dm/A Gm9 Bb6 Gsus2 A7"),
    "09": ("Mini piano",85,"Dm Bbmaj9 Cadd9 D/F# Cadd9 Dm Gm9 Dm/A Dm C7 Bb6 Dm/A Bbmaj9 Gm9 Cadd9 Dm"),
}


def candidates():
    assert len(WORDS)==len(TRIO)==len(GRID)==len(MELODY)==len(OFFS)
    assert np.all(OFFS>GRID)
    result = []
    for key,(name,bpm,changes) in SETTINGS.items():
        q = 60/bpm
        notes = [dict(start=at*q,dur=(off-at)*q,midi=int(m)+12)
                 for at,off,m in zip(GRID,OFFS,MELODY)]
        chords = [dict(at=2*i*q, name=h, bass=CHORDS[h][0],
                       notes=list(CHORDS[h][1:]),duration=q*1.94)
                  for i,h in enumerate(changes.split())]
        result.append(dict(id=key,name=name,bpm=bpm,duration=q*32+.28,
                           rhythm="Factory 2021",source="https://whistlegraph.org/post/"+SOURCE,
                           notes=notes,chords=chords))
    return result


def election():
    current = json.loads((OUT/"beds/elected.json").read_text())
    if not all(current[k]==v for k,v in candidates()[0].items()):
        raise ValueError("Review the settings before arranging the ballad")
    return [c["name"] for c in current["chords"]]


if __name__=="__main__":
    CHECKS.mkdir(exist_ok=True,parents=True)
    (OUT/"settings.json").write_text(json.dumps(candidates(),indent=2)+"\n")
