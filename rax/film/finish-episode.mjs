// Finish a clean camera master using the actual cue and landing ticks from its tape.
import { execFileSync } from 'node:child_process';
import {
  readFileSync,
  writeFileSync,
  mkdtempSync,
  rmSync,
  existsSync,
  copyFileSync,
  constants,
} from 'node:fs';
import { resolve, join, extname } from 'node:path';
import { tmpdir } from 'node:os';
import { gunzipSync } from 'node:zlib';
import { createCanvas } from 'canvas';
import { episodeClock } from '../episode-deck.mjs';
import { episodeGraphics, paintEpisodeHud } from '../episode-hud.mjs';

const [master, tape, output, timing] = process.argv.slice(2);
if (!master || !tape || extname(output || '').toLowerCase() !== '.mp4')
  throw Error('Usage: node rax/film/finish-episode.mjs clean.mp4 take.jsonl.gz finished.mp4 [--slow]');
const captions = output.slice(0, -4) + '.vtt';
if (existsSync(output) || existsSync(captions)) throw Error('Choose a new output filename');
const probe = JSON.parse(
  execFileSync('ffprobe', ['-v', 'error', '-show_streams', '-show_format', '-of', 'json', master]),
);
const video = probe.streams.find((s) => s.codec_type === 'video');
if (!video || !probe.streams.some((s) => s.codec_type === 'audio'))
  throw Error('The camera master needs picture and sound');
const [header, ...frames] = gunzipSync(readFileSync(tape))
  .toString()
  .trimEnd()
  .split('\n')
  .map((s) => JSON.parse(s));
if (
  !header.episode ||
  !frames.length ||
  !(header.hz > 0) ||
  frames.some((f, i) => f.episode?.take !== header.episode.take || (i && f.tick <= frames[i - 1].tick))
)
  throw Error('Expected one ordered episode tape');
const hz = header.hz, origin = frames[0].episode.start;
const clock = timing === '--slow' ? episodeClock(frames) : null;
const screenTick = tick => clock ? clock.screen(tick) : tick;
const end = (screenTick(frames.at(-1).tick) - origin + (header.every || 1)) / hz;
if (Math.abs(Number(probe.format.duration) - end) > 0.3)
  throw Error('Trim the clean master to the same take, starting at its first tick');
const events = [];
for (const frame of frames) {
  const graphics = episodeGraphics(frame.episode, frame.tick, hz, frame.episode.filmedAt ?? header.started);
  const key = JSON.stringify(graphics);
  if (events.at(-1)?.key !== key)
    events.push({ key, graphics, at: events.length ? (screenTick(frame.tick) - origin) / hz : 0 });
}
const temp = mkdtempSync(join(tmpdir(), 'rax-episode-finish-'));
try {
  const surface = createCanvas(video.width, video.height),
    ctx = surface.getContext('2d');
  const playlist = ['ffconcat version 1.0'],
    subtitles = [];
  const stamp = (t) => new Date(Math.round(t * 1000)).toISOString().slice(11, 23);
  for (const [i, e] of events.entries()) {
    const stop = events[i + 1]?.at ?? end;
    paintEpisodeHud(ctx, surface.width, surface.height, e.graphics);
    const name = i + '.png';
    writeFileSync(join(temp, name), surface.toBuffer('image/png'));
    playlist.push('file ' + name, 'option framerate ' + hz, 'duration ' + (stop - e.at).toFixed(6));
    if (!e.graphics.text) continue;
    const line = e.graphics.speaker + ': ' + e.graphics.text;
    if (subtitles.at(-1)?.text === line && subtitles.at(-1).end === e.at) subtitles.at(-1).end = stop;
    else subtitles.push({ start: e.at, end: stop, text: line });
  }
  playlist.push('file ' + (events.length - 1) + '.png', 'option framerate ' + hz);
  writeFileSync(join(temp, 'hud.txt'), playlist.join('\n') + '\n');
  execFileSync(
    'ffmpeg',
    [
      '-nostdin',
      '-v',
      'error',
      '-i',
      resolve(master),
      '-f',
      'concat',
      '-safe',
      '0',
      '-i',
      join(temp, 'hud.txt'),
      '-filter_complex',
      '[0:v][1:v]overlay=format=auto,format=yuv420p[v]',
      '-map',
      '[v]',
      '-map',
      '0:a:0',
      '-c:v',
      'libx264',
      '-threads',
      '3',
      '-preset',
      'veryfast',
      '-crf',
      '17',
      '-c:a',
      'copy',
      '-movflags',
      '+faststart',
      join(temp, 'finished.mp4'),
    ],
    { stdio: 'inherit' },
  );
  copyFileSync(join(temp, 'finished.mp4'), output, constants.COPYFILE_EXCL);
  writeFileSync(
    captions,
    'WEBVTT\n\n' +
      subtitles.map((s) => stamp(s.start) + ' --> ' + stamp(s.end) + '\n' + s.text + '\n').join('\n'),
    { flag: 'wx' },
  );
} finally {
  rmSync(temp, { recursive: true, force: true });
}
