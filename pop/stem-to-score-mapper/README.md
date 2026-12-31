# Stem-to-score mapper

Give the mapper time-aligned stems from one take. It reads the audio locally and writes a new directory. Keep sessions and generated scores in the private project folder.

    python pop/stem-to-score-mapper/map.py *.wav --out /path/to/new-score

Set up the ONNX backend in a Python 3.12 virtual environment. The Basic Pitch wheel includes the note model.

    python -m pip install librosa soundfile mido pretty-midi onnxruntime mir-eval "resampy>=0.2.2,<0.4.3" typing-extensions
    python -m pip install --no-deps basic-pitch==0.4.0

For a recovered tempo map, pass `--beats beats.json` with an array of ascending beat times in seconds. Set `--beats-per-bar` and `--first-downbeat` for the take. Defaults are four quarter-note beats per bar and the first detected beat. The default event floor is −60 dBFS RMS. Lower it with `--floor-db` for unusually quiet transfers.

- **performance.mid** keeps the performed note timing, one track per stem, with a tempo map.
- **attacks.mid** puts each stem’s detected broadband attacks on a separate track as neutral side-stick cues.
- **score.musicxml** gives each stem a staff, quantizes to sixteenths and ties sustained pitches across subdivisions and barlines.
- **arrangement.tsv** counts distinct pitched events sounding on each staff in each bar. Times are seconds from the start of the audio. The triad candidate maximizes the share of duration- and activation-weighted pitches belonging to a major or minor triad. Slash chords and extensions need listening review.
- **section-cues.tsv** marks candidate arrangement changes by comparing four-bar windows of per-stem levels.
- **score.json** retains note times, MIDI pitches, model activations, broadband attack times, one-second RMS levels and the beat grid. Use the attack times for percussion and sound effects.

The outputs are transcription estimates. Tape bleed, stacked voices and nonpitched sounds can produce spurious pitches. A silent lane can be musically intentional. Listen to the original stem before assigning an instrument, a lyric or a drum name.
