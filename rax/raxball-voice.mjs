// Synthetic Pruttivox. Only game events can add lines to this bank.
import { createHash } from 'node:crypto';

const calls = new Map(Object.entries({
  ready: 'Ready.', set: 'Set.', go: 'Go!', goal: 'Goal!', reset: 'Reset.',
}));

async function renderSample(spoken) {
  const voiceId = process.env.PRUTTI_ELEVENLABS_VOICE_ID;
  if (!voiceId) return null;
  const [{ MODEL }, { cachedVoiceSample }, { connect }] = await Promise.all([
    import('../system/backend/scream.mjs'),
    import('../system/backend/voice-sample.mjs'),
    import('../system/backend/database.mjs'),
  ]);
  const body = { text: spoken, model_id: MODEL, voice_settings: {
    stability: .5, similarity_boost: .9, style: .1, use_speaker_boost: true, speed: 1,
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
  function prepare(key, spoken) {
    const old = bank.get(key);
    if (old && Date.now() < old.retry) return old.clip;
    const entry = { retry: Infinity };
    entry.clip = Promise.resolve().then(() => render(spoken)).catch(() => null).then(clip => {
      if (!clip) entry.retry = Date.now() + 30000;
      return clip;
    });
    bank.set(key, entry);
    if (bank.size > 64) bank.delete(bank.keys().next().value);
    return entry.clip;
  }
  return {
    winner(handle) {
      if (!handle || handle.length > 16 || !/^[a-z0-9]+([._][a-z0-9]+)*$/i.test(handle)) return;
      const key = 'win-' + handle;
      prepare(key, handle.replace(/[._]/g, ' ') + ' wins.');
      return key;
    },
    get(key) {
      return calls.has(key) ? prepare(key, calls.get(key)) : bank.get(key)?.clip;
    },
  };
}
