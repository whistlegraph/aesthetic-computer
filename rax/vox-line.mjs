// 🗣️ A chat line in its speaker's own voice. The room asks AC's /api/say for
// the line once (the `jeffrey` voice: his ElevenLabs clone on eleven_v4), with
// the time of every word, and hands every screen the audio's address and that
// timing table (lib/vox.mjs). The same line asked again is the same answer.
import { voxWords } from '../system/public/aesthetic.computer/lib/vox.mjs';

// Whose lines are voiced: the handles /api/say has a consented voice for.
export const VOICED = new Set(['jeffrey']);
const SAY = process.env.RAX_SAY_URL || 'https://aesthetic.computer/api/say';
const KEPT = 64;
const said = new Map(); // delivery + text → Promise<{ audio, words, duration } | null>
const chatDelivery = { speed: 0.92, style: 0.08, stability: 0.75 };
export const voiceRequested = text => said.has('chat:' + text);

// What /api/say sent back, as the room tells it: null when it cannot be played.
export function voiceFrom(reply) {
  const audio = typeof reply?.url === 'string' && /^https:\/\/[a-z0-9.-]+\.aesthetic\.computer\//.test(reply.url) ? reply.url : null;
  const words = voxWords(reply?.alignment);
  if (!audio || !words.length) return null;
  // Keep the provider's uneven letter timing. Match by time and text so
  // omitted delivery directions never shift the following word's alignment.
  const { characters, character_start_times_seconds: starts } = reply.alignment;
  let cursor = 0;
  for (const word of words) {
    while (cursor < starts.length && starts[cursor] < word.s - .00051) cursor++;
    const n = Array.from(word.w).length;
    const times = starts.slice(cursor, cursor + n);
    if (times.length === n && characters.slice(cursor, cursor + n).join('') === word.w &&
        times.every((t, i) => Number.isFinite(t) && t <= word.e + .00051 && (!i || t >= times[i-1]))) {
      word.starts = times.map(t => +t.toFixed(3));
      cursor += n;
    }
  }
  return { audio, words, duration: words.at(-1).e };
}

export function voiceLine(text, ask = fetch, receive = null, chat = true) {
  const key = (chat ? 'chat:' : 'release:') + text;
  if (said.has(key)) return said.get(key);
  const line = (async () => {
    const res = await ask(SAY, {
      method: 'POST', headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify({ from: text, provider: 'jeffrey', withTimestamps: true, ...(chat && chatDelivery) }),
      signal: AbortSignal.timeout(25000),
    });
    if (!res.ok) throw new Error(`say ${res.status}`);
    const reply = await res.json(), voice = voiceFrom(reply);
    if (!voice) return null;
    // /api/say already returns the exact MP3 used for these timestamps.
    // Hand it to this request only. Replays keep using the cached URL.
    if (typeof reply.audio === 'string' && reply.audio.length <= 512 * 1024)
      receive?.(Buffer.from(reply.audio, 'base64'));
    return voice;
  })().catch((error) => { console.warn('🗣️ voice:', error?.message || error); said.delete(key); return null; });
  said.set(key, line);
  if (said.size > KEPT) said.delete(said.keys().next().value);
  return line;
}

// All screens arriving together share one take, even on a voice outage.
// Keep the small MP3 alongside its word boundaries to save a second fetch.
export function releaseRecording(ask = fetch) {
  let last, pending;
  return text => {
    if (text !== last) {
      last = text;
      let mp3;
      pending = voiceLine(text, ask, bytes => { mp3 = bytes.toString('base64'); }, false)
        .then(voice => voice && { text, audio: voice.audio, mp3, starts: voice.words.map(word => word.s) });
    }
    return pending;
  };
}
