// Use an installed voice only. Never ask a player's voice service to read
// outside text, and never hold up the next player line to read a comment.
export function commentVoice(env, now = Date.now) {
  let active = null, next = 0;
  const recent = new Map();
  function stop() {
    if (!active) return;
    active = null;
    try { env.speechSynthesis.cancel(); } catch {}
  }
  function say(message, level) {
    if (message.type !== 'said' || message.source !== 'tiktok' ||
        message.seat !== -1 || message.handle || !(level > 0) ||
        active || now() < next || typeof message.text !== 'string') return;
    const text = message.text.normalize('NFKC').trim().replace(/\s+/gu, ' ');
    if (text.length > 80 || !/\p{L}/u.test(text) || text.split(' ').length > 12 ||
        /https?:|www\.|\w+\.\w{2,}|[\p{C}<>\[\]]|(.)\1{5,}/iu.test(text)) return;
    const key = text.toLowerCase().replace(/[^\p{L}\p{N}]/gu, '');
    for (const [word, until] of recent) if (until <= now()) recent.delete(word);
    if (recent.has(key)) return;
    try {
      const synth = env.speechSynthesis;
      if (!synth || synth.speaking || synth.pending) return;
      const voice = synth.getVoices().find(v => v.localService && /^en\b/i.test(v.lang));
      if (!voice) return;
      const line = new env.SpeechSynthesisUtterance(text);
      line.voice = voice;
      line.volume = .65 * Math.min(1, level);
      line.onend = line.onerror = () => { if (active === line) active = null; };
      active = line;
      next = now() + 8000;
      recent.set(key, now() + 60000);
      synth.speak(line);
    } catch { active = null; }
  }
  return { say, stop };
}
