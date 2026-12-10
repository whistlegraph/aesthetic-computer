"""gunrunmicro: the release packet, after bin/gundrumbasic.py.

The master is the spatial print of the release arrangement (GUNDRUM_RELEASE=1, then pop/bin/spatial-master.mjs).
This names it, tags it and writes what DistroKid asks for beside it, in ~/Documents/Shelf/gunrunmicro-DISTROKID/:

  MASTER.flac     the master, 24-bit/44.1 kHz, tagged artist "Aesthetic Dot Computer" (and the title once chosen)
  preview.mp3     320 k, 1 dB under, the cover embedded once there is one
  release.json    the record, in the shape of pop/releases/*/release.json
  CREDITS.txt     every recorded or generated sound the render used, with its source and licence

The title and the cover are @jeffrey's to choose: until they are given, the title is left out of the tags,
release.json says null, and there is no cover.

  python3 pop/gundrum/bin/gunrunmicro-release.py out/gunrunmicro-release-v3.flac [--title T] [--cover C.jpg]
"""
from pathlib import Path
import argparse, hashlib, json, math, re, subprocess

HERE = Path(__file__).resolve().parent.parent
OUT = HERE / 'out'
GUNS = HERE.parent / 'wattajetta/assets/guns/SOURCES.json'
SNACKS = HERE / 'assets/snacks/SOURCES.json'
CRIES = HERE / 'assets/snacks/CRIES.json'
PACKET = Path.home() / 'Documents/Shelf/gunrunmicro-DISTROKID'
ARTIST = 'Aesthetic Dot Computer'

ap = argparse.ArgumentParser()
ap.add_argument('master')
ap.add_argument('--render', default=str(OUT / 'gunrunmicro-release.json'))
ap.add_argument('--title')
ap.add_argument('--cover')
a = ap.parse_args()
master = Path(a.master) if Path(a.master).is_absolute() else HERE / a.master
PACKET.mkdir(parents=True, exist_ok=True)


def run(*cmd):
    return subprocess.run([str(c) for c in cmd], check=True, capture_output=True, text=True)


def loudness(path):
    log = run('ffmpeg', '-hide_banner', '-nostats', '-i', path, '-af', 'ebur128=peak=true', '-f', 'null', '-').stderr
    tail = log[log.rfind('Summary:'):]
    num = lambda pat: float(re.search(pat, tail).group(1))
    return {'lufs': num(r'I:\s+(-?[\d.]+) LUFS'), 'lra': num(r'LRA:\s+(-?[\d.]+) LU'), 'truePeak': num(r'Peak:\s+(-?[\d.]+) dBFS')}


def sha(path):
    h = hashlib.sha256()
    with open(path, 'rb') as f:
        for block in iter(lambda: f.read(1 << 20), b''):
            h.update(block)
    return h.hexdigest()


# ── the master, tagged; the audio is copied, not re-encoded, and checked ──
flac = PACKET / 'MASTER.flac'
tags = ['-metadata', f'artist={ARTIST}', '-metadata', f'album_artist={ARTIST}', '-metadata', 'date=2026']
if a.title:
    tags += ['-metadata', f'title={a.title}']
run('ffmpeg', '-v', 'error', '-y', '-i', master, '-map_metadata', '-1', '-c:a', 'copy', *tags, flac)
same = run('ffmpeg', '-v', 'error', '-i', master, '-f', 'md5', '-').stdout == run('ffmpeg', '-v', 'error', '-i', flac, '-f', 'md5', '-').stdout
probe = json.loads(run('ffprobe', '-v', 'error', '-show_entries', 'stream=sample_rate,channels,bits_per_raw_sample:format=duration', '-of', 'json', flac).stdout)
stream, seconds = probe['streams'][0], float(probe['format']['duration'])

# ── the preview ──
mp3 = PACKET / 'preview.mp3'
cover = ['-i', a.cover, '-map', '0:a', '-map', '1', '-c:v', 'copy', '-metadata:s:v', 'title=Album cover', '-metadata:s:v', 'comment=Cover (front)'] if a.cover else []
run('ffmpeg', '-v', 'error', '-y', '-i', flac, *cover, '-af', 'volume=-1dB', '-c:a', 'libmp3lame', '-b:a', '320k', '-id3v2_version', '3', *tags, mp3)

# ── what a store's AAC does to it (Apple's own encoder, 256 k), decoded back ──
m4a, back = PACKET / '.aac-check.m4a', PACKET / '.aac-check.wav'
run('afconvert', '-f', 'm4af', '-d', 'aac', '-b', '256000', flac, m4a)
run('afconvert', '-f', 'WAVE', '-d', 'LEI24', m4a, back)
aac = loudness(back)
m4a.unlink(); back.unlink()

# ── the credits: every sound the render used, looked up in its manifest ──
render = json.load(open(a.render))
used, kit = {}, render['kit']
for e in render['events']:
    v = e['voice']
    if v in kit and v != 'orn':
        used.setdefault(e.get('gun') or kit[v]['guns'][0], v)
    elif v == 'orn' or v == 'cry':
        used.setdefault(e['gun'], v)
    elif v in ('drink', 'stamp') and e.get('raw'):
        used.setdefault(Path(e['raw']).stem, v)
    elif v == 'boom':
        for g in e['boom']['layers']:
            used.setdefault(g, 'boom')
if any(e['voice'] == 'implode' for e in render['events']):
    used.setdefault('rpg-launch-02', 'implode')   # the implosion's grenade, backwards
manifest = {}
for path in (GUNS, SNACKS):
    for s in json.load(open(path))['sounds']:
        manifest[Path(s['file']).stem] = s
cries = {Path(s['file']).stem: s for s in json.load(open(CRIES))['sounds']}
recorded, generated, voice, unknown = [], [], [], []
for name in sorted(used):
    if name in manifest:
        recorded.append((name, manifest[name]))
    elif name in cries:
        generated.append((name, cries[name]))
    elif name.startswith('ac-stamp'):
        voice.append(name)
    else:
        unknown.append(name)
open_licence = lambda lic: lic.startswith('CC0') or lic.startswith('CC BY ') or lic == 'CC BY'
flags = [f'{n}: {s["licence"]}' for n, s in recorded if not open_licence(s['licence'])] + [f'{n}: no manifest entry' for n in unknown]

lines = [f'{a.title or "[title to come]"} · {ARTIST}', '',
         'Music, programming and arrangement: Jeffrey Scudder (Aesthetic Dot Computer).', '',
         'Every drum is a recorded gun, and the snare\'s other half is someone eating chips. The sub, the thump',
         'under the low drum, the synthesized bites, the sines, the bubble pops and every effect are synthesized',
         'in pop/gundrum/bin/gunrunmicro.mjs. The bells and the music box are AC\'s own modal bell solver',
         '(pop/bell). The grand is the Salamander Grand Piano by Alexander Holm, as AC OS plays it', '(fedac/native/samples/piano).', '',
         f'RECORDED SAMPLES ({len(recorded)}), all from Freesound or The Free Firearm Sound Library:', '']
for n, s in recorded:
    lines.append(f'  {n}  ·  {s.get("description", "")}')
    lines.append(f'    {s.get("author", "?")}  ·  {s["licence"]}  ·  {s.get("source", "")}')
lines += ['', f'GENERATED SOUNDS ({len(generated)}), ElevenLabs (pop/gundrum/bin/robot-cries.mjs):', '']
for n, s in generated:
    how = f'speech to speech from {s["from"]} (CC0, above or in assets/snacks/SOURCES.json), voice "{s.get("voice")}"' if s['kind'] == 'speech to speech' else f'text to sound effect: "{s.get("prompt", "")}"'
    lines.append(f'  {n}  ·  {s.get("model")}  ·  {how}')
lines += ['', 'THE VOICE', '',
          '  "aesthetic dot computer": pop/marimba/assets/ac-stamp-deep.wav, the deeper print of the stamp',
          '  made with AC /api/say in jeffrey\'s own cloned voice (jeffrey-pvc). Project-owned.', '',
          f'Heard {len(render.get("stamps", []))} times, far back in the mix:']
for s in render.get('stamps', []):
    lines.append(f'  {s["starts"]:7.2f}–{s["ends"]:.2f} s  {s["section"]}  {s["take"]}, speed {s["speed"]}, on {s["on"]}')
lines += ['', 'NOTES FOR THE UPLOAD', '',
          '  · AI: the robot cries and the four "mouth" sounds are ElevenLabs generations, and the stamp is jeffrey\'s',
          '    cloned voice. Disclose as partly AI-generated audio if DistroKid asks.',
          '  · The rest is CC0 (no attribution required); it is listed so the credits are honest.']
if flags:
    lines += ['', 'CHECK BEFORE UPLOAD (not CC0, CC BY or self-made):'] + [f'  · {f}' for f in flags]
(PACKET / 'CREDITS.txt').write_text('\n'.join(lines) + '\n')

# ── the record ──
master_loud = loudness(flac)
record = {
    'schemaVersion': 1,
    'slug': 'gunrunmicro',
    'workingTitle': 'gunrunmicro',
    'release': {'title': a.title, 'displayArtist': ARTIST, 'labelName': ARTIST, 'releaseDate': '2026-12-07',
                'genre': 'Electronic', 'subGenre': None, 'parentalWarningType': 'NotExplicit', 'territoryCode': 'Worldwide'},
    'recording': {'title': a.title, 'type': 'MusicalWorkSoundRecording', 'durationSeconds': round(seconds, 6),
                  'hasVocalPerformance': False, 'hasForegroundVocalPerformance': False, 'containsAI': 'Partial',
                  'aiNote': 'ElevenLabs robot cries and mouth sounds; the spoken stamp in jeffrey\'s cloned voice',
                  'bpm': 124, 'key': 'C major', 'metre': '12/8'},
    'assets': {
        'audio': {'localPath': str(flac).replace(str(Path.home()), '~'), 'fileName': flac.name, 'containerFormat': 'FLAC', 'audioCodecType': 'FLAC',
                  'samplingRate': int(stream['sample_rate']), 'bitsPerSample': int(stream.get('bits_per_raw_sample') or 24), 'numberOfChannels': stream['channels'],
                  'bytes': flac.stat().st_size, 'sha256': sha(flac), 'sameAudioAsMaster': same},
        'preview': {'localPath': str(mp3).replace(str(Path.home()), '~'), 'bytes': mp3.stat().st_size},
        'cover': {'localPath': a.cover} if a.cover else None,
    },
    'measured': {'master': master_loud, 'appleAac256Decoded': aac},
    'source': {'master': str(master.relative_to(HERE.parent.parent)) if master.is_relative_to(HERE.parent.parent) else str(master),
               'render': 'GUNDRUM_RELEASE=1 GUNDRUM_STEMS=1 node pop/gundrum/bin/gunrunmicro.mjs',
               'places': 'pop/gundrum/gunrunmicro-release-spatial.json'},
    'open': [x for x in ['title' if not a.title else None, 'cover' if not a.cover else None, 'subGenre'] if x],
}
(PACKET / 'release.json').write_text(json.dumps(record, indent=1) + '\n')

mb = flac.stat().st_size / 1e6
print(f'wrote {PACKET}')
print(f'  MASTER.flac {mb:.1f} MB ({math.ceil(mb / 9.5)} pieces under 10 MB), {seconds:.2f} s, same audio as {master.name}: {same}')
print(f'  master {master_loud}  ·  AAC 256 k decoded {aac}')
print(f'  credits: {len(recorded)} recorded, {len(generated)} generated, {len(voice)} voice' + (f'; CHECK: {flags}' if flags else ''))
