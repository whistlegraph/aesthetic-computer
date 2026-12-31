"""A piano roll of the score. Draw a whole page of notes in one call."""
import json
import sys

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.collections import PolyCollection
from matplotlib.colors import to_rgba

with open(sys.argv[1]) as score:
    song = json.load(score)

ink, grey, paper = "#201e1c", "#746f68", "#fcfbf7"
names = {
    "orn": "foley", "smg": "Rax arp" if "rax" in song["kit"].get("smg", {}).get("guns", [""])[0] else "rolls",
    "hi": "sine", "mid": "hook", "vox": "wrist voice", "S": "lead drum", "A": "middle", "T": "tenor",
    "sub": "bass", "hat": "shaker", "ghost": "touch", "keys": "piano", "pluck": "lid pluck",
}
pitch = {"keys": 3.4, "hi": 2.3, "mid": 2.6, "vox": 1.9, "bell": 2.3, "pad": 1.9,
         "smg": 2.3, "S": 2.1, "A": 1.7, "T": 1.7, "sub": 2.2, "pluck": 2.5}
hue = {"mid": "#105fb9", "hi": "#148260", "vox": "#ac1854", "keys": "#6248a7", "bell": "#b17102",
       "pad": "#9885c0", "sub": "#de4420", "smg": "#ac1854", "S": "#047b89",
       "A": "#118d9d", "kick": ink, "snare": ink, "boom": "#862548", "can": "#ba4f02", "pluck": "#cd5111"}
lanes = "stamp vox orn can drink bite crunch cry pop bell hi mid pad keys pluck smg S A T sub hat ghost snare kick boom".split()
notes = [dict(e, voice="can") if e["form"] == "can" else e for e in song["events"]]
voices = [v for v in dict.fromkeys(lanes + [e["voice"] for e in notes]) if any(e["voice"] == v for e in notes)]
base, top, rows, colors = {}, 0, [], []
for voice in reversed(voices):
    base[voice] = top
    height = pitch.get(voice, .83)
    top += height + .31
    part = [e for e in notes if e["voice"] == voice]
    lo, hi = min(e["midi"] for e in part), max(e["midi"] for e in part)
    for e in part:
        h = .31 if voice in pitch else .52
        y = base[voice] + (height - h) * ((e["midi"] - lo) / max(1, hi - lo) if voice in pitch else .5)
        x = e["time"]
        end = x + max(.07, e["len"] * 60 / song["bpm"] / 3 * .93)
        rows.append([(x, y), (end, y), (end, y + h), (x, y + h)])
        c = "#af164f" if e["form"] == "rax" else hue.get(voice, grey)
        colors.append(to_rgba(c, min(1, .23 + .77 * e["vel"] ** 1.5)))

total = song["seconds"]
starts = [(m["from"], m["title"].split(" · ")[-1]) for m in song["movements"]]
split = min((t for t, _ in starts[1:]), key=lambda t: abs(total / 2 - t))
fig, axes = plt.subplots(2, 1, figsize=(20, 14), dpi=110, facecolor=paper)
for ax, left, right in zip(axes, [0, split], [split, total]):
    ax.set_facecolor(paper)
    ax.vlines(song["barStarts"], 0, top, color="#e3e0d9", lw=.6, zorder=0)
    for t, label in starts:
        if left <= t < right:
            ax.axvline(t, color=grey, lw=1.2, zorder=1)
            ax.text(t + .22, top, label, fontsize=14, color=ink, va="bottom", weight="bold")
    ax.add_collection(PolyCollection(rows, facecolors=colors, edgecolors="none", zorder=2))
    ax.set_xlim(left, right)
    ax.set_ylim(-.3, top + 1.4)
    ax.set_yticks([base[v] + pitch.get(v, .83) / 2 for v in voices], [names.get(v, v) for v in voices], fontsize=11, color=ink)
    ticks = list(range(int(left + 9.999) // 10 * 10, int(right) + 1, 10))
    ax.set_xticks(ticks, [f"{t // 60}:{t % 60:02}" for t in ticks], fontsize=11, color=grey)
    ax.tick_params(length=0)
    for spine in ax.spines.values():
        spine.set_visible(False)
fig.tight_layout(h_pad=1.4)
fig.savefig(sys.argv[2], facecolor=paper)

