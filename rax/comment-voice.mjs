import { externalChat, viewerLabel } from './studio-platforms.mjs';
export { externalChat };

// A camera label is a tag, never an AC account or a personal voice selector.
// Derive the same stock timbre when the viewer returns, without a user table.
const colors = [0x83fff1, 0xffaad6, 0xffd58a, 0xbbffa0, 0xb4cfff, 0xf7b2ff, 0xb7ffff, 0xffef9c];
export function commentProfile(name) {
  let hash = 2166136261;
  for (const c of name.normalize('NFKC').toLowerCase())
    hash = Math.imul(hash ^ c.codePointAt(0), 16777619) >>> 0;
  return { voice: hash % 8, pitch: 38 + (hash >>> 8) % 29, speed: 171 + (hash >>> 16) % 22,
    color: colors[hash % colors.length] };
}

export function commentLine(message) {
  if (message.type !== 'said' || message.seat !== -1 || message.handle ||
      (!externalChat(message.source) && message.source !== 'partition') || typeof message.text !== 'string') return null;
  const text = message.text.normalize('NFKC').trim().replace(/\s+/gu, ' ');
  // Skip join notices, links, markup, control sequences and repeated spam.
  if (text.length > 140 || !/\p{L}/u.test(text) ||
      /^[\/!]|https?:|www\.|\w+\.\w{2,}|[\p{C}<>\[\]]|(.)\1{5,}/iu.test(text)) return null;
  const label = viewerLabel(message.source, String(message.name || ''));
  const name = (externalChat(message.source) ? label.replace(/^@/, '') : label).normalize('NFKC').slice(0, 64);
  const tag = name.replace(/[^\p{L}\p{N}]+/gu, ' ').trim() || (name && 'Viewer');
  return { name, tag, text, ...commentProfile(name) };
}

// Older rooms have no local synthesizer. Use only installed voices and let
// player speech take precedence. Never send a comment to a web voice service.
export function commentVoice(env, now = Date.now) {
  let active = null;
  const recent = new Map(), queue = [];
  function stop(clear = true) {
    if (clear) queue.length = 0;
    if (!active) return;
    active = null;
    try { env.speechSynthesis.cancel(); } catch {}
  }
  function play() {
    if (active) return;
    while (queue.length && queue[0].until <= now()) queue.shift();
    if (!queue.length) return;
    try {
      const synth = env.speechSynthesis;
      if (!synth || synth.speaking || synth.pending) return;
      const voices = synth.getVoices().filter(v => v.localService && /^en\b/i.test(v.lang));
      if (!voices.length) return;
      const { spec, level } = queue.shift();
      const line = new env.SpeechSynthesisUtterance(spec.tag ? spec.tag + ' says, ' + spec.text : spec.text);
      line.voice = voices[spec.voice % voices.length];
      line.pitch = spec.pitch / 52;
      line.rate = spec.speed / 180;
      line.volume = .65 * Math.min(1, level);
      line.onend = line.onerror = () => {
        if (active !== line) return;
        active = null;
        play();
      };
      active = line;
      synth.speak(line);
    } catch { active = null; }
  }
  function say(message, level, busy = false) {
    if (!(level > 0) || message.lineId) return;
    const spec = commentLine(message);
    if (!spec) return;
    const key = message.source + '\n' + spec.name.toLowerCase() + '\n' + spec.text.toLowerCase().replace(/[^\p{L}\p{N}]/gu, '');
    for (const [word, until] of recent) if (until <= now()) recent.delete(word);
    if (recent.has(key)) return;
    recent.set(key, now() + 60000);
    if (queue.length >= 8) queue.shift();
    queue.push({ spec, level, until: now() + 20000 });
    if (!busy) play();
  }
  return { say, stop, play };
}
