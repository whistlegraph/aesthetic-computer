// Synthetic Pruttivox. Only game events can add lines to this bank.
import { createHash } from 'node:crypto';
import { callLine } from './trick-calls.mjs';

const calls = new Map(Object.entries({
  clean: 'Squeaky clean!', ready: 'Ready.', set: 'Set.', go: 'Go!', goal: 'Goal!', reset: 'Reset.', bop: 'Bop!',
}));

// A level call, unless the line says otherwise: a count is said hotter the higher it goes (trick-calls.mjs).
const LEVEL = { stability: .5, style: .1, speed: 1 };
async function renderSample(spoken, delivery = LEVEL) {
  const voiceId = process.env.PRUTTI_ELEVENLABS_VOICE_ID;
  if (!voiceId) return null;
  const [{ MODEL }, { cachedVoiceSample }, { connect }] = await Promise.all([
    import('../system/backend/scream.mjs'),
    import('../system/backend/voice-sample.mjs'),
    import('../system/backend/database.mjs'),
  ]);
  const { stability, style, speed } = delivery;
  const body = { text: spoken, model_id: MODEL, voice_settings: {
    stability, similarity_boost: .9, style, use_speaker_boost: true, speed,
  } };
  const id = createHash('sha256').update(JSON.stringify(['raxball', voiceId, body])).digest('hex');
  const sample = await cachedVoiceSample((await connect()).db, {
    id, body, spoken, mood: 'plain', tag: 'raxball', provider: 'pruttivox', voice: 'prutti-ivc',
    voiceId, prefix: 'tts-cache/pruttivox/raxball/' + id,
  });
  // Serve the small take from the game origin, including on TV browsers.
  const res = await fetch(sample.audio, {signal: AbortSignal.timeout(8000)});
  if (!res.ok) throw Error('Missing voice audio');
  return { mp3: Buffer.from(await res.arrayBuffer()).toString('base64'), starts: sample.words.map(w => w.s) };
}

export function raxballVoice(render = renderSample) {
  const bank = new Map();
  function prepare(key, spoken, delivery) {
    const old = bank.get(key);
    if (old && Date.now() < old.retry) return old.clip;
    const entry = { retry: Infinity };
    entry.clip = Promise.resolve().then(() => render(spoken, delivery)).catch(() => null).then(clip => {
      if (!clip) entry.retry = Date.now() + 30000;
      return clip;
    });
    bank.set(key, entry);
    // Room for a long count beside the calls and the names of a full court.
    if (bank.size > 192) bank.delete(bank.keys().next().value);
    return entry.clip;
  }
  const valid = handle => typeof handle === 'string' && handle.length <= 16 && /^[a-z0-9]+([._][a-z0-9]+)*$/i.test(handle);
  const say = handle => handle.replace(/[._]/g, ' ');
  function named(handle, prefix, ending) {
    if (!valid(handle)) return;
    const key = prefix + handle;
    prepare(key, say(handle) + ending);
    return key;
  }
  // 🤸 A count, a landed trick or a finished run (trick-calls.mjs). The key alone says the words.
  function trick(key) {
    const line = callLine(key);
    return line ? prepare(key, line.text, line.delivery) : undefined;
  }
  return {
    winner: handle => named(handle, 'win-', ' wins.'),
    possession: handle => named(handle, 'has-', ' has the ball!'),
    bop(attacker, target) {
      if (!valid(attacker) || !valid(target)) return 'bop';
      const key = 'bop-' + attacker + '-' + target;
      prepare(key, say(attacker) + ' bopped ' + say(target) + '!');
      return key;
    },
    trick,
    get(key) {
      return calls.has(key) ? prepare(key, calls.get(key)) : bank.get(key)?.clip ?? trick(key);
    },
  };
}

// The scoring rule gives possession to the last touch. Let quick deflections
// settle before spending a render, and never announce the same run twice.
export function ballCommentary(voice, hz) {
  let holder, due, next = 0, nextBop = 0;
  return (panels, members, tick) => {
    if (panels.phase !== 'play') {
      holder = due = undefined;
      next = nextBop = 0;
      return;
    }
    if (panels.bop && tick >= nextBop) {
      const { attacker, target } = panels.bop;
      panels.bopCall = voice.bop(members[attacker]?.handle, members[target]?.handle);
      nextBop = tick + 3 * hz;
      next = Math.max(next, nextBop);
    }
    const handle = members[panels.lastTouch]?.handle;
    if (panels.lastTouch == null || !handle) {
      holder = due = undefined;
      return;
    }
    if (handle !== holder) {
      holder = handle;
      due = panels.cue === 'kick' ? tick + Math.ceil(.4 * hz) : undefined;
    }
    if (due == null || tick < due) return;
    due = undefined;
    if (tick < next) return;
    panels.possessionCall = voice.possession(handle);
    next = tick + 6 * hz;
  };
}
