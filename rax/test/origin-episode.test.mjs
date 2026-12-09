import test from 'node:test';
import assert from 'node:assert/strict';
import { mkdtemp, readFile, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { gunzipSync } from 'node:zlib';
import { DURATION, lines, originEpisode } from '../origin-episode.mjs';
import { HZ, MAX_PLAYERS, STAGE_HALF, slabOf } from '../world.mjs';
import { walkBoxes } from '../bowl-walk.mjs';
import { bowlHeight } from '../skate-bowl.mjs';
import { createTapes } from '../tapes.mjs';

test('the crew stays in the bowl and the skater earns both scripted tricks', () => {
  const show = originEpisode('test-take', 770),
    walls = [{ ...slabOf(STAGE_HALF), round: STAGE_HALF }, ...walkBoxes()];
  const awards = new Set(),
    cues = new Set(),
    shots = new Set();
  let previousCamera, peakSpeed = 0;
  for (let n = 0; n < DURATION; n++) {
    const frame = show.step(770 + n, walls);
    assert.deepEqual(
      frame.cast.map((p) => p.seat),
      [MAX_PLAYERS, MAX_PLAYERS + 1],
    );
    const [rider, coach] = frame.cast;
    if (n >= 24 * HZ) {
      assert.ok(!rider.bike);
      assert.ok(Math.hypot(rider.x - coach.x, rider.z - coach.z) > 1, 'closing dialogue needs separate marks');
    }
    if (rider.bikeAward) awards.add(rider.bikeAward.name);
    if (frame.cue) cues.add(frame.cue.id);
    assert.ok(Math.hypot(rider.x, rider.z) < STAGE_HALF);
    assert.equal(frame.active, 0);
    assert.equal(frame.cameras.length, 1);
    const current = frame.cameras[0];
    shots.add(current.id);
    if (previousCamera) {
      const metres = Math.hypot(current.x - previousCamera.x, current.y - previousCamera.y, current.z - previousCamera.z);
      peakSpeed = Math.max(peakSpeed, metres * HZ);
      assert.ok(metres < 0.66, 'one drone must fly through every transfer');
      assert.ok(Math.abs((current.yaw - previousCamera.yaw + 540) % 360 - 180) < 6);
    }
    previousCamera = current;
    for (const camera of frame.cameras) {
      assert.ok(Number.isFinite(camera.pitch) && Number.isFinite(camera.yaw));
      assert.ok(Math.hypot(camera.x, camera.z) < STAGE_HALF);
      assert.ok(camera.y > bowlHeight(camera.x, camera.z, STAGE_HALF));
    }
  }
  assert.deepEqual([...cues], lines);
  assert.deepEqual([...shots], ['camera drone']);
  assert.ok(peakSpeed > 25);
  assert.ok(awards.has('kickflip') && awards.has('2x kickflip'), [...awards].join(', '));
  assert.equal(show.step(770 + DURATION, walls), null);
});

test('an episode archives its camera, actors, a bystander and a spectator between waves', async (t) => {
  const directory = await mkdtemp(join(tmpdir(), 'rax-show-'));
  t.after(() => rm(directory, { recursive: true, force: true }));
  const tapes = createTapes({ directory });
  await tapes.ready();
  const show = originEpisode('take-a', 0);
  const match = { tick: 0, waves: false, wave: 0 };
  const walls = [{ ...slabOf(STAGE_HALF), round: STAGE_HALF }, ...walkBoxes()];
  for (let i = 0; i < 4; i++, match.tick++) {
    const episode = show.step(i, walls);
    if (i >= 2) episode.playbackRate = 0.5;
    const snap = { tick: i, players: [{ x: 2, alive: true }], episode };
    tapes.frame(
      'origin',
      match,
      JSON.stringify(snap),
      [{ seat: 0, name: 'visitor', owner: 'private-key' }],
      [],
      episode,
      [{ id: 'observer', x: 3 }],
    );
  }
  tapes.frame('origin', match, '{}');
  await tapes.close();
  const [entry] = await tapes.list(20, true);
  assert.equal(entry.frames, 3);
  const raw = gunzipSync(await readFile(join(directory, entry.file))).toString();
  assert.ok(!raw.includes('private-key'));
  assert.deepEqual(raw.trim().split('\n').slice(1).map(line => JSON.parse(line).tick), [0, 2, 3]);
  const [header, frame] = raw
    .trim()
    .split('\n')
    .map((l) => JSON.parse(l));
  assert.equal(header.episode.take, 'take-a');
  assert.equal(frame.members[0].name, 'visitor');
  assert.equal(frame.players[0].x, 2);
  assert.equal(frame.eyes[0].id, 'observer');
  assert.equal(frame.episode.cast.length, 2);
  assert.equal(frame.episode.cameras.length, 1);
});

test('story dialogue leaves silent beats and old takes retain their spoken words', async () => {
  const {episodeGraphics,episodeInk} = await import('../episode-hud.mjs');
  const show={start:0,cue:{at:60,id:'listen',text:'Did you hear that?',speaker:'Skater',seconds:1.5}};
  assert.deepEqual(episodeGraphics(show,60,60),{text:'Did you hear that?',speaker:'Skater'});
  assert.equal(episodeGraphics(show,150,60).text,'');
  const old={start:500,cue:{id:'push',at:1220}};
  assert.equal(episodeGraphics(old,1400,60).text,'Every kick gives you a little speed.');
  const boxes=[];
  episodeInk(320,180,episodeGraphics(show,60,60),(...box)=>boxes.push(box));
  assert.ok(boxes.length);
  assert.ok(boxes.every(([x,y,w,h]) => x>=0 && y>60 && x+w<=320 && y+h<170));
  const portrait = { ...show, active: 0, cameras: [{ focalLength: 53, focusDistance: 1.8 }] };
  const closeUpBoxes = [];
  episodeInk(320,180,episodeGraphics(portrait,60,60),(...box)=>closeUpBoxes.push(box));
  assert.ok(closeUpBoxes.every(([,y,,h]) => y > 145 && y + h < 180));
});

test('jaw poses follow each recorded voice and close between lines', async () => {
  const {episodeMouth, subtitleInks} = await import('../episode-speech.mjs');
  for (const [id, speaker] of [['listen','Skater'],['wheels','Coach']]) {
    const cue = {id, speaker, at:120};
    const frames = Array.from({length:80}, (_,i) => episodeMouth(cue,speaker.toLowerCase(),120+i,60));
    assert.ok(new Set(frames).size >= 4);
    assert.equal(episodeMouth(cue, speaker === 'Coach' ? 'skater' : 'coach',145,60),0);
    assert.equal(episodeMouth(cue,speaker.toLowerCase(),119,60),0);
    assert.equal(episodeMouth(cue,speaker.toLowerCase(),400,60),0);
  }
  assert.notEqual(subtitleInks.Coach,subtitleInks.Skater);
});

test('the edit records face, wheel, shoulder and street heights and tracks the air through landing', () => {
  const show = originEpisode('camera-test', 0);
  const walls = [{ ...slabOf(STAGE_HALF), round: STAGE_HALF }, ...walkBoxes()];
  const samples = new Map();
  const times = [1, 4, 6, 8, 15, 19, 20.75, 22];
  for (let tick = 0; tick < DURATION; tick++) {
    const frame = show.step(tick, walls);
    if (times.includes(tick / HZ)) samples.set(tick / HZ, frame);
    for (const camera of frame.cameras) {
      assert.ok(camera.focusDistance > 0 && camera.aperture > 0 && camera.focalLength > 0);
      assert.equal(camera.suspension, true);
    }
  }
  const lens = t => samples.get(t).cameras[samples.get(t).active];
  for (const t of [1, 4]) assert.ok(lens(t).focalLength >= 50 && lens(t).framingDistance < 2);
  assert.ok(lens(6).y < 0.4 && lens(6).focusDistance < 1.5);
  assert.ok(Math.abs(lens(8).y - samples.get(8).cast[0].y) < 0.2);
  assert.ok(lens(8).z < samples.get(8).cast[0].z);
  assert.ok(lens(15).y - bowlHeight(lens(15).x, lens(15).z, STAGE_HALF) < 0.6);
  for (const t of [19, 22]) assert.equal(lens(t).mark, 'rim');
  assert.equal(lens(20.75).mark, 'deck');
  assert.ok(lens(20.75).pitch > 25 && lens(20.75).focalLength > 42);
  assert.ok(samples.get(20.75).playbackRate < 0.5);
  assert.ok(Math.abs(lens(20.75).roll) < Math.PI / 36);
  assert.notEqual(lens(20.75).yaw, lens(20.75).steadyYaw);
  assert.ok(lens(20.75).aperture < 1.5);
  assert.ok(lens(19).z - lens(20.75).z > 10);
  assert.ok(lens(22).pitch < 0);
});

test('slow edits map screen time back to the captured tick through a seek and a rate change', async () => {
  const { episodeClock } = await import('../episode-deck.mjs');
  const clock = episodeClock([[100,1],[102,0.5],[103,0.5],[104,1],[106,1]].map(([tick, playbackRate]) => ({ tick, episode: { playbackRate } })));
  assert.equal(clock.end,108);
  assert.equal(clock.source(105),103.5);
  assert.equal(clock.screen(103.5),105);
  assert.equal(clock.source(108),106);
});

test('the camera picks up the strongest audible Rax wrist and respects headphones and mute', async () => {
  const { radioWrist } = await import('../episode-deck.mjs');
  const camera = { x: 0, y: 1.5, z: 0 };
  const actor = { alive: true, x: 0, y: 1.6, z: 2, yaw: 0, episodeRole: 'skater' };
  const nearby = { ...actor, episodeRole: undefined, z: 0.4, raxRadio: 100 };
  assert.equal(radioWrist([actor, nearby], camera).at.z, 0.4);
  assert.equal(radioWrist([actor, { ...nearby, phones: 1 }], camera).at.z, 2);
  assert.equal(radioWrist([{ ...actor, raxRadio: 0 }, { ...nearby, z: 30 }], camera), undefined);
});

test('camera LED follows the recorded tick across Pacific midnight and on backward seeks', async () => {
  const {episodeGraphics, episodeInk} = await import('../episode-hud.mjs');
  const filmedAt = Date.parse('2026-12-08T07:59:59Z'), show = {start: 600};
  const read = (tick) => episodeGraphics(show, tick, 60, filmedAt);
  assert.deepEqual(read(660).stamp, ['2026-12-08', '00:00:00 Pt']);
  assert.deepEqual(read(630).stamp, ['2026-12-07', '23:59:59 Pt']);
  const pixels = [];
  episodeInk(320, 180, read(630), (...box) => pixels.push(box));
  assert.ok(pixels.length > 0);
  assert.ok(pixels.every(([x,y,w,h]) => x > 240 && y >= 0 && x+w <= 320 && y+h < 32));
});

test('Camera OS stands in the bowl only when asked for, and goes with /episode off or the room', async () => {
  const client = await readFile(new URL('../client.mjs', import.meta.url), 'utf8');
  assert.match(client, /studioMonitor\.show\(monitorAsked && room === STAGE/, 'not shown just for being in Origin');
  assert.match(client, /monitorAsked = true;\s*studioMonitor\.show\(true\);/, '/episode monitor and the wrist Camera OS put it up');
  assert.match(client, /action === 'off'\) \{ showDeck\.stop\(\); monitorAsked = false; \}/, '/episode off puts it away');
  assert.match(client, /studioMonitor\.setTape\(''\);\s*monitorAsked = false;/, 'leaving the room puts it away');
});
