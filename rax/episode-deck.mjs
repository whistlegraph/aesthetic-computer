// The show monitor follows the same cameras that other people see flying.
// Playback uses the archived room, including everyone who entered the frame.
import {episodeMouth} from './episode-speech.mjs';
import { wristStations } from './sfx.mjs';
import { skateClack } from './skate-sfx.mjs';
import { tapeFrame } from './net.mjs';

// Presentation ticks and room ticks coincide outside speed ramps except for the
// accumulated slow time. This lookup also handles irregularly spaced source frames.
export function episodeClock(frames) {
  const room = frames.map(frame => frame.tick);
  const screen = [room[0]];
  for (let i = 1; i < room.length; i++) {
    const rate = frames[i - 1].episode.playbackRate ?? 1;
    screen.push(screen[i - 1] + (room[i] - room[i - 1]) / (rate > 0 ? rate : 1));
  }
  function convert(value, from, to) {
    if (value <= from[0]) return to[0];
    if (value >= from.at(-1)) return to.at(-1);
    let lo = 0, hi = from.length - 1;
    while (hi - lo > 1) {
      const mid = (lo + hi) >>> 1;
      if (from[mid] <= value) lo = mid; else hi = mid;
    }
    return to[lo] + (to[hi] - to[lo]) * ((value - from[lo]) / (from[hi] - from[lo]));
  }
  return { end: screen.at(-1), source: t => convert(t, screen, room), screen: t => convert(t, room, screen) };
}

// One pickup of the same live station, even when several wrists are in earshot.
export function radioWrist(players, camera, live = false) {
  let best, loudest = 0;
  for (const p of players) {
    if (!p?.alive || p.phones || (live && (!p.wrist || !p.raxRadio))) continue;
    // Early Origin takes predate the station field. The skater carries the set.
    const volume = (p.raxRadio ?? (p.episodeRole === 'skater' ? 82 : 0)) / 100;
    if (!volume) continue;
    const yaw = p.yaw * Math.PI / 180;
    const at = { x: p.x + 0.28 * Math.cos(yaw), y: p.y - 0.55, z: p.z - 0.28 * Math.sin(yaw) };
    const distance = Math.hypot(at.x - camera.x, at.y - camera.y, at.z - camera.z);
    const level = volume / Math.max(1, distance);
    if (distance < 24 && level > loudest) { loudest = level; best = { at, volume }; }
  }
  return best;
}

// The LIVE spectator has no local wrist. Listen to the shared pool speaker
// and public wrist transmissions at the host's position, through the game mix.
export function liveRadios(sfx, players, listener, speaker, channel, volume) {
  let wrist = listener && radioWrist(players, listener, true);
  let tower = listener && speaker && volume && channel;
  if (wrist && tower?.id === 'ac') {
    // Avoid two decoders and a delayed copy of the same station.
    const level = (at, gain, reach) => gain / Math.max(1,
      Math.hypot(at.x - listener.x, at.y - listener.y, at.z - listener.z) / reach);
    if (level(wrist.at, wrist.volume, .7) > level(speaker, volume, 3)) tower = null;
    else wrist = null;
  }
  sfx.roomRadio('tower', tower ? speaker : null, channel, volume);
  sfx.roomRadio('wrist', wrist?.at, wristStations[0], wrist?.volume || 0);
}

function cameraMic(sfx) {
  const a = sfx.audio;
  const tape = a.createDelay(0.06);
  tape.delayTime.value = 0.018;
  tape.connect(sfx.output);
  const high = a.createBiquadFilter(), speaker = a.createBiquadFilter();
  high.type = 'highpass'; high.frequency.value = 220;
  speaker.type = 'lowpass'; speaker.frequency.value = 4200;
  high.connect(speaker).connect(tape);
  return { tape, wrist: high };
}

export function episodeDeck(status, sfx) {
  let frames = null,
    following = false,
    pending = 0,
    head = 0,
    last = 0,
    paused = false;
  let clock = null, screenHead = 0;
  let mic;
  let lastSampleTick = -Infinity;
  const clips = new Map();
  let voiceRequest = 0;
  let voice = null,
    spoken = '',
    liveTake = '';
  function loadClip(id) {
    if (!/^[a-z]+(?:-(?:skater|prutti))?$/.test(id)) return Promise.resolve(null);
    if (!clips.has(id)) {
      const loaded = fetch(new URL('voice/episode/' + id + '.mp3', import.meta.url))
        .then(response => {
          if (!response.ok) throw Error('Episode voice unavailable');
          return response.arrayBuffer();
        }).then(bytes => sfx.audio.decodeAudioData(bytes))
        .catch(() => { clips.delete(id); return null; });
      clips.set(id, loaded);
    }
    return clips.get(id);
  }
  function silence() {
    voiceRequest++;
    voice?.stop();
    voice?.disconnect();
    voice = null;
    spoken = '';
  }
  function stop() {
    pending++;
    liveTake = '';
    frames = null;
    clock = null;
    sfx.stopRadio('episode-wrist');
    following = false;
    paused = false;
    silence();
  }
  async function play(room, take, slow = false) {
    stop();
    const request = pending;
    try {
      const url = new URL('tapes?episodes=1', import.meta.url);
      if (take) url.searchParams.set('take', take);
      const index = await fetch(url).then((r) => r.json());
      const entry = index.tapes.find(
        (t) => t.room === room && t.episode && (!take || t.episode.take === take),
      );
      if (!entry) throw Error('No finished episode here');
      const got = await fetch(new URL('tapes/' + encodeURIComponent(entry.file), import.meta.url));
      if (!got.ok) throw Error('Episode tape unavailable');
      const text = await new Response(got.body.pipeThrough(new DecompressionStream('gzip'))).text();
      const recorded = text
        .trimEnd()
        .split('\n')
        .slice(1)
        .map((s) => JSON.parse(s));
      if (!recorded.length || recorded.some((s) => s.episode?.take !== entry.episode.take))
        throw Error('Incomplete episode tape');
      for (const frame of recorded) frame.episode.filmedAt ??= entry.started;
      if (sfx.ready) {
        const cues = new Set(recorded.map(s => s.episode.cue?.voice ?? s.episode.cue?.id).filter(Boolean));
        await Promise.all([...cues].map(loadClip));
      }
      if (request !== pending) return;
      head = recorded[0].tick;
      last = performance.now();
      frames = recorded;
      clock = slow ? episodeClock(recorded) : null;
      screenHead = head;
    } catch (e) {
      if (request === pending) status(e.message);
    }
  }
  return {
    stop,
    play,
    get watching() {
      return following || !!frames;
    },
    get elapsed() {
      return frames ? head - frames[0].episode.start : null;
    },
    get playingTape() {
      return !!frames;
    },
    follow() {
      stop();
      following = true;
    },
    pause() {
      if (frames) {
        paused = !paused;
        last = performance.now();
        silence();
      }
    },
    seek(ticks) {
      if (frames) {
        head = Math.max(frames[0].tick, Math.min(frames.at(-1).tick, head + ticks));
        screenHead = clock ? clock.screen(head) : head;
        last = performance.now();
        silence();
      }
    },
    sample(snapshot, now, hz, audible) {
      let frame = snapshot,
        tick = frame?.tick,
        players;
      if (frames) {
        if (!paused) screenHead += (Math.max(0, now - last) * hz) / 1000;
        last = now;
        if (screenHead > (clock?.end ?? frames.at(-1).tick)) {
          screenHead = frames[0].tick;
          silence();
        }
        head = clock ? clock.source(screenHead) : screenHead;
        const sampled = tapeFrame(frames, head);
        frame = sampled.snap;
        players = sampled.players;
        tick = head;
      }
      const show = frame?.episode;
      if (!show) {
        if (liveTake) stop();
        liveTake = '';
        following = false;
        return null;
      }
      const previous = liveTake === show.take && tick >= lastSampleTick ? lastSampleTick : -Infinity;
      if (audible && !paused && previous < show.tapAt && tick >= show.tapAt && tick - show.tapAt < hz * 0.2) {
        const rider = show.cast[0],
          spot = { x: rider.x, y: rider.y - 1.5, z: rider.z };
        skateClack(sfx, spot, { ...spot, z: spot.z + 0.35 });
      }
      lastSampleTick = tick;
      liveTake = show.take;
      const cue = show.cue;
      const rate = clock ? show.playbackRate ?? 1 : 1;
      const camera = frames || following ? show.cameras[show.active] : null;
      const filming = camera && audible && !paused;
      if (filming) {
        mic ||= cameraMic(sfx);
        const seconds = (tick - show.start) / hz;
        const speaking = cue && tick >= cue.at && (tick - cue.at) / hz < (cue.seconds ?? 2);
        const depth = (speaking ? 0.0016 : 0.0034) + (1 - rate) * 0.010;
        const wobble = Math.sin(seconds * 5.8) + 0.22 * Math.sin(seconds * 29.3);
        mic.tape.delayTime.setTargetAtTime(0.018 + depth * wobble, sfx.audio.currentTime, 0.012);
        const wrist = radioWrist([...show.cast, ...(players || frame.players || [])], camera);
        sfx.roomRadio('episode-wrist', wrist?.at, wristStations[0], (wrist?.volume || 0) * (speaking ? 0.38 : 1.2), mic.wrist);
      } else {
        sfx.stopRadio('episode-wrist');
      }
      if (voice && voice.playbackRate.value !== rate) voice.playbackRate.value = rate;
      const key = cue && show.take + ':' + cue.id;
      if (!audible || paused || !cue) silence();
      else if (spoken !== key) {
        silence();
        spoken = key;
        const request = voiceRequest;
        loadClip(cue.voice ?? cue.id).then(buffer => {
          if (!buffer || request !== voiceRequest) return;
          const offset = Math.max(0, (lastSampleTick - cue.at) / hz);
          if (offset >= buffer.duration) return;
          voice = sfx.audio.createBufferSource();
          voice.buffer = buffer;
          voice.playbackRate.value = rate;
          voice.connect(filming ? mic.tape : sfx.output);
          voice.start(sfx.audio.currentTime, offset);
        });
      }
      return {
        show,
        cast: show.cast.map(actor => ({...actor, mouth:episodeMouth(cue,actor.episodeRole,tick,hz)})),
        frame,
        players,
        tick,
        paused,
        playback: !!frames,
        camera,
        microphone: filming ? mic.tape : null,
        rate,
      };
    },
  };
}
