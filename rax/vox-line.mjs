// One render per voice and filtered line, shared by every screen in the room.
import { createHash, randomUUID } from 'node:crypto';
import { readFileSync } from 'node:fs';
import { join } from 'node:path';
import { parseEnv } from 'node:util';
import { voxWords } from '../system/public/aesthetic.computer/lib/vox.mjs';
import { commentLine, externalChat } from './comment-voice.mjs';

const SAY = process.env.RAX_SAY_URL || 'https://aesthetic.computer/api/say';
const chatDelivery = { speed: .92, style: .08, stability: .75 };
const KEPT = 64, LIFETIME = 5 * 60 * 1000;
const STOCK = [
  'neutral:0', 'neutral:1', 'neutral:2', 'male:0', 'male:1',
  'male:2', 'female:0', 'female:1', 'female:2', 'male:3',
];

// Only a handle established by the room can select a personal voice. Guests
// keep their stock voice by drone name, with the seat for an unnamed guest.
export function chatVoice({ handle, name, seat }) {
  const account = handle?.toLowerCase();
  if (account === 'jeffrey') return { provider: 'jeffrey', ...chatDelivery };
  if (account === 'cheese') return { provider: 'eleven', voice: 'female:2', format: 'room' }; // Jessica
  const key = account || 'guest:' + (name?.toLowerCase() || seat);
  const index = createHash('sha256').update(key).digest().readUInt32BE() % STOCK.length;
  return { provider: 'eleven', voice: STOCK[index], format: 'room' };
}

// What /api/say sent back, as the room tells it: null when it cannot be played.
export function voiceFrom(reply) {
  const audio = typeof reply?.url === 'string' && /^https:\/\/[a-z0-9.-]+\.aesthetic\.computer\//.test(reply.url) ? reply.url : null;
  return timed(audio, reply?.alignment);
}

function timed(audio, alignment) {
  const words = voxWords(alignment);
  if (!audio || !words.length) return null;
  // Keep the provider's uneven letter timing. Match by time and text so
  // omitted delivery directions never shift the following word's alignment.
  const { characters, character_start_times_seconds: starts } = alignment;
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

// This voice has no public /api/say selector. Only the room can match a
// seated account to it. Keep the key and voice ID off the wire to clients.
async function alexLine(text,ask,signal,local,voiceId,apiKey) {
  const endpoint='https://api.elevenlabs.io/v1/text-to-speech/'+encodeURIComponent(voiceId)+'/with-timestamps';
  const res=await ask(endpoint,{
    method:'POST',signal,redirect:'error',
    headers:{'Content-Type':'application/json','xi-api-key':apiKey},
    body:JSON.stringify({text,model_id:'eleven_v4',voice_settings:{
      ...chatDelivery,similarity_boost:.85,use_speaker_boost:true,
    }}),
  });
  if (!res.ok) return null;
  const {audio_base64,alignment}=await res.json();
  if (typeof audio_base64!=='string' || audio_base64.length>1024*1024) return null;
  const bytes=Buffer.from(audio_base64,'base64'), voice=timed(local,alignment);
  return voice && bytes.length ? {voice,bytes} : null;
}

async function render(text, spec, ask, signal, local) {
  // Legacy /api/say archives every POST but refuses PUT. A rolling release
  // cannot accidentally send a temporary line to the public archive.
  const res = await ask(SAY, {
    method: spec.format === 'room' ? 'PUT' : 'POST', headers: { 'Content-Type': 'application/json' },
    body: JSON.stringify({ from: text, ...spec, withTimestamps: true }), signal,
  });
  if (!res.ok) return null;
  const reply = await res.json();
  const bytes = typeof reply?.audio === 'string' && reply.audio.length <= 1024 * 1024
    ? Buffer.from(reply.audio, 'base64') : null;
  const voice = spec.format === 'room' ? bytes?.length && timed(local, reply.alignment) : voiceFrom(reply);
  return voice ? { voice, bytes } : null;
}

// A handle can be renamed or reassigned. Bind a personal voice to the
// verified account as well. A Rax-only restart can reload its private IDs.
function roomVoiceSettings(stateDir) {
  if (stateDir) {
    try { return parseEnv(readFileSync(join(stateDir, 'voices.env'), 'utf8')); }
    catch (error) {
      if (error.code !== 'ENOENT') {
        console.warn('rax: cannot read voices.env, personal chat voice disabled');
        return {};
      }
    }
  }
  return process.env;
}

// Only the unguessable /vox/ address and timings travel on the movement
// socket. The same MP3 serves the initial download and stock voice replays.
export function createChatVoices(ask, readComment, viewerCharacters = 0, stateDir) {
  const settings = roomVoiceSettings(stateDir);
  // A positive character allowance opts into stock voices for Studio only.
  // Reserve before awaiting I/O. Timeout and failure still consume the allowance.
  let remaining = Number.isSafeInteger(viewerCharacters) && viewerCharacters > 0 ? viewerCharacters : 0;
  async function viewer(spec, audio, signal, present, studio) {
    const prefix = (spec.tag || 'Viewer') + ' says, ';
    const text = prefix + spec.text;
    if (studio && text.length <= 140 && text.length <= remaining && present()) {
      remaining -= text.length;
      try {
        const stock = chatVoice({name:spec.name,seat:-1});
        const deadline = AbortSignal.any([signal, AbortSignal.timeout(4500)]);
        const result = await render(text, stock, ask, deadline, audio);
        if (result) {
          result.voice.words.splice(0, prefix.trim().split(/\s+/).length);
          if (result.voice.words.length) return result;
        }
      } catch { /* Use the local voice if the service is unavailable. */ }
    }
    return !signal.aborted ? readComment(spec, audio, signal) : null;
  }
  const said = new Map(), clips = new Map(), closed = new AbortController();
  function forget(key, entry) {
    if (said.get(key) !== entry) return;
    said.delete(key);
    clips.delete(entry.id);
    clearTimeout(entry.timer);
  }
  function request(message, present = () => true, verifiedAccountId) {
    const external = externalChat(message.source);
    const { ALEXF_ELEVENLABS_VOICE_ID: alexId, ALEXF_ACCOUNT_ID: owner } = settings;
    const apiKey = process.env.ELEVENLABS_API_KEY;
    const alex = !message.source && !message.studio && message.seat >= 0 && message.handle === 'alexf' &&
      !!owner && verifiedAccountId === owner && !!alexId && !!apiKey;
    const spec = external ? commentLine(message) : chatVoice(message);
    if (external && (!readComment || !spec)) return {};
    const key = external ? JSON.stringify([message.studio ? 'studio' : 'viewer', spec.name, spec.text])
      : JSON.stringify(alex ? ['alexf',alexId,message.text] : [spec.provider,spec.voice,message.text]);
    if (said.has(key)) return { line: said.get(key).line };
    if (closed.signal.aborted) return { line: Promise.resolve(null) };
    if (said.size >= KEPT) {
      const oldest = [...said].find(([, entry]) => entry.timer);
      if (!oldest) return { line: Promise.resolve(null) };
      forget(...oldest);
    }
    const entry = { id: randomUUID() };
    said.set(key, entry);
    const signal = AbortSignal.any([closed.signal, AbortSignal.timeout(25000)]);
    const audio = 'vox/' + entry.id;
    const response = external ? viewer(spec, audio, signal, present, message.studio)
      : alex ? alexLine(message.text,ask,signal,audio,alexId,apiKey)
      : render(message.text, spec, ask, signal, audio);
    entry.line = response.catch(() => null).then(result => {
      if (!result || !present() || signal.aborted) {
        forget(key, entry);
        return null;
      }
      entry.bytes = result.bytes;
      entry.timer = setTimeout(() => forget(key, entry), LIFETIME).unref();
      return result.voice;
    });
    clips.set(entry.id, entry);
    return { voiceId: entry.id, line: entry.line };
  }
  async function clip(id) {
    const entry = clips.get(id);
    return entry && await entry.line ? entry.bytes : null;
  }
  function close() {
    closed.abort();
    for (const [key, entry] of said) forget(key, entry);
  }
  return { request, clip, close };
}

// The release announcer and sound baker have their own delivery and cache.
const said = new Map();
export function voiceLine(text, ask = fetch, receive = null, chat = true) {
  const key = (chat ? 'chat:' : 'release:') + text;
  if (said.has(key)) return said.get(key);
  const spec = { provider: 'jeffrey', ...(chat && chatDelivery) };
  const line = render(text, spec, ask, AbortSignal.timeout(25000)).then(result => {
    if (result?.bytes?.length) receive?.(result.bytes);
    return result?.voice || null;
  }).catch(() => null);
  said.set(key, line);
  line.then(voice => { if (!voice && said.get(key) === line) said.delete(key); });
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
