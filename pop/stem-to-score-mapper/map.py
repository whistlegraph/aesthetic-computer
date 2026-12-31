#!/usr/bin/env python3
"""Map time-aligned audio stems into an editable performance score."""
import argparse
import json
import tempfile
from pathlib import Path

import librosa
import mido
import numpy as np
import onnxruntime
import soundfile as sf
from basic_pitch import __file__ as package_file
from basic_pitch.inference import Model, predict
from notation import score_exports

RATE = 22050
HOP = 256
PPQ = 480


class NoteModel(Model):
    def __init__(self):
        options = onnxruntime.SessionOptions()
        options.intra_op_num_threads = 2
        options.inter_op_num_threads = 1
        model_file = Path(package_file).parent / "saved_models/icassp_2022/nmp.onnx"
        self.model_type = Model.MODEL_TYPES.ONNX
        self.model = onnxruntime.InferenceSession(str(model_file), options, providers=["CPUExecutionProvider"])


def analyze(path, model, floor_db):
    info = sf.info(path)
    duration = info.frames / info.samplerate
    if not info.frames:
        raise ValueError(f"Empty audio file: {path}")
    audio, _ = librosa.load(path, sr=RATE, mono=True)
    envelope = librosa.onset.onset_strength(y=audio, sr=RATE, hop_length=HOP)
    frames = librosa.onset.onset_detect(onset_envelope=envelope, sr=RATE, hop_length=HOP)
    floor = 10 ** (floor_db / 20)
    def audible(a, b):
        window = audio[max(0, int(a * RATE)):min(len(audio), int(b * RATE))]
        return len(window) and np.mean(window ** 2) >= floor ** 2

    transients = []
    for frame in frames:
        time = frame * HOP / RATE
        if time < duration and audible(time - 0.025, time + 0.075):
            transients.append(round(float(time), 4))
    block_rms = [float(np.sqrt(np.mean(block ** 2))) for block in np.array_split(audio, np.arange(RATE, len(audio), RATE))]
    notes = []
    if np.max(np.abs(audio)) > 1e-6:
        _, _, events = predict(path, model, onset_threshold=0.58, frame_threshold=0.34,
                               minimum_note_length=85, melodia_trick=False)
        for start, end, pitch, activation, _ in events:
            start, end = max(0, float(start)), min(duration, float(end))
            if end > start and audible(start, end):
                notes.append([round(start, 4), round(end, 4), int(pitch), round(float(activation), 4)])
    return dict(name=path.stem, seconds=duration, notes=sorted(notes), transients=transients,
                rms_1s=block_rms), envelope


def tempo_grid(beats, duration):
    beats = np.asarray(beats, dtype=float)
    if beats.size < 2 or not np.isfinite(beats).all() or beats[0] < 0 or np.any(np.diff(beats) <= 0):
        raise ValueError("Supply at least two increasing, nonnegative beat times with --beats.")
    # Keep the unmetered lead-in in real time without forcing the first beat to 0 s.
    period = np.median(np.diff(beats))
    before = np.arange(beats[0] - period, 0, -period)[::-1]
    after = np.arange(beats[-1] + period, duration + period, period)
    times = np.r_[before, beats, after]
    grid = np.arange(len(times)) * PPQ
    pickup = round(times[0] * PPQ / period)
    grid += pickup
    if times[0] > 0 and pickup > 0:
        times, grid = np.r_[0, times], np.r_[0, grid]
    return times, grid


def write_midi(path, tracks, times, ticks, attacks=False):
    midi = mido.MidiFile(type=1, ticks_per_beat=PPQ, charset="utf-8")
    conductor = midi.add_track("Tempo")
    previous = 0
    for length, tick, step in zip(np.diff(times), ticks, np.diff(ticks)):
        tempo = round(length * 1e6 * PPQ / step)
        conductor.append(mido.MetaMessage("set_tempo", tempo=min(16777215, max(1, tempo)), time=int(tick - previous)))
        previous = tick
    for index, part in enumerate(tracks):
        track = midi.add_track(part["name"])
        port, channel = divmod(index, 15)
        channel += int(channel >= 9)
        if attacks:
            port, channel = index, 9
        track.append(mido.MetaMessage("midi_port", port=port))
        events = []
        notes = part["notes"]
        if attacks:
            notes = [(t, t + 0.025, 37, 0.65) for t in part["transients"]]
        for start, end, pitch, activation in notes:
            begin, finish = np.rint(np.interp([start, end], times, ticks)).astype(int)
            velocity = max(1, min(127, round(127 * activation)))
            events.extend([(begin, 1, pitch, velocity), (max(begin + 1, finish), 0, pitch, 0)])
        previous = 0
        for tick, on, pitch, velocity in sorted(events):
            track.append(mido.Message("note_on" if on else "note_off", channel=channel, note=pitch,
                                      velocity=velocity, time=int(tick - previous)))
            previous = tick
    midi.save(path)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("stems", type=Path, nargs="+", help="Audio files sharing the same timeline and start")
    parser.add_argument("--out", required=True, type=Path, help="New directory for score.json and performance.mid")
    parser.add_argument("--beats", type=Path, help="Optional JSON array of beat times in original seconds")
    parser.add_argument("--beats-per-bar", type=int, default=4, choices=range(1, 13))
    parser.add_argument("--first-downbeat", type=int, default=0, help="Zero-based beat index of the first full bar")
    parser.add_argument("--floor-db", type=float, default=-60, help="Minimum source RMS for an event (dBFS)")
    args = parser.parse_args()
    if not np.isfinite(args.floor_db):
        parser.error("--floor-db must be finite.")
    if len({p.stem for p in args.stems}) != len(args.stems):
        parser.error("Each stem needs a distinct filename stem.")
    if args.out.exists():
        parser.error("Choose a new output directory.")
    args.out.parent.mkdir(parents=True, exist_ok=True)
    model = NoteModel()
    tracks, envelopes = [], []
    for path in args.stems:
        part, envelope = analyze(path, model, args.floor_db)
        tracks.append(part)
        envelopes.append(envelope)
        print(f"{part['name']}: {len(part['notes'])} pitched events, {len(part['transients'])} attacks", flush=True)
    duration = max(p["seconds"] for p in tracks)
    if args.beats:
        beats = json.loads(args.beats.read_text())
    else:
        combined = np.zeros(max(map(len, envelopes)))
        for env in envelopes:
            combined[:len(env)] += env
        _, beats = librosa.beat.beat_track(onset_envelope=combined, sr=RATE, hop_length=HOP, units="time")
    times, ticks = tempo_grid(beats, duration)
    score = dict(version=1, seconds=duration, note_fields=["start_s", "end_s", "midi", "activation"],
                 beats_s=list(map(float, beats)), beats_per_bar=args.beats_per_bar,
                 first_downbeat=args.first_downbeat, floor_db=args.floor_db, tracks=tracks)
    with tempfile.TemporaryDirectory(dir=args.out.parent) as temp:
        folder = Path(temp) / "score"
        folder.mkdir()
        score_exports(folder, score, times, ticks, PPQ, args.beats_per_bar, args.first_downbeat)
        write_midi(folder / "performance.mid", tracks, times, ticks)
        write_midi(folder / "attacks.mid", tracks, times, ticks, attacks=True)
        (folder / "score.json").write_text(json.dumps(score, ensure_ascii=False, allow_nan=False) + "\n")
        folder.rename(args.out)


if __name__ == "__main__":
    main()
