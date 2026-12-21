// One local recording for every screen. Neither the code nor the sequence
// of characters goes to a speech service or into asset requests.
export const PAIR_ALPHABET = 'ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789';
export const PAIR_SLOT = .75;
const REST = 4;

async function loadVoice(audio) {
  const response = await fetch(new URL('./sounds/pair-voice.mp3', import.meta.url));
  if (!response.ok) throw Error('Pairing voice unavailable');
  return audio.decodeAudioData(await response.arrayBuffer());
}

function spell(audio, bank, letters) {
  const stride = Math.round(bank.sampleRate * PAIR_SLOT);
  const take = audio.createBuffer(1, stride * letters.length, bank.sampleRate);
  const source = bank.getChannelData(0), out = take.getChannelData(0);
  for (let i = 0; i < letters.length; i++) {
    const slot = PAIR_ALPHABET.indexOf(letters[i]);
    if (slot < 0) continue; // A silent beat between the two groups of four.
    out.set(source.subarray(slot * stride, (slot + 1) * stride), i * stride);
  }
  return take;
}

export function createPairVoice(sfx, prepare = loadVoice) {
  let bank, loading = false, retry = 0, code, take, voice, next, lastEnd = 0;
  function clear() {
    if (!code) return;
    voice?.stop();
    code = take = voice = null;
    lastEnd = 0;
  }
  // Called only while the code is painted. The same audio clock that plays
  // the syllables picks the lit cell, even after a missed frame.
  function read(letters, until, now = performance.now(), tv, seat) {
    if (letters !== code || now >= until) clear();
    if (now >= until) return -1;
    if (!sfx.ready || !sfx.limiter || !(sfx.masterVolume?.gain.value >= .0001)) {
      clear();
      if (!sfx.audio && sfx.audible()) void sfx.wake();
      return -1;
    }
    const audio = sfx.audio, t = audio.currentTime;
    if (!code) {
      if (!/^(?:\d{4}|[A-Z0-9]{4}[- ][A-Z0-9]{4})$/.test(letters)) return -1;
      code = letters;
      next = t + .35;
    }
    const speaking = voice && voice.time() >= 0;
    if (!speaking && (sfx.scheduledSpeech.size || until - now <= (letters.length * PAIR_SLOT + .02) * 1000)) return -1;
    // Split screens share only when each pass ends. Give the least recently
    // heard pane the next turn, breaking ties by controller number. Use an
    // absolute time for the pause across separate browser processes.
    const slots = tv?.raxLocalSlots, rows = slots?.length > 1 && tv.raxHudSeats;
    const row = rows?.[seat];
    if (row && (bank || t < next)) row.pairVoiceEnd = lastEnd;
    if (!bank) {
      if (!loading && now >= retry) {
        loading = true;
        prepare(audio).then(buffer => { bank = buffer; })
          .catch(() => { retry = now + 30000; }).finally(() => { loading = false; });
      }
      return -1;
    }
    take ??= spell(audio, bank, letters);
    if (!speaking && t >= next) {
      const stamp = performance.timeOrigin + now;
      if (row && slots.some(id => {
        const end = rows[id]?.pairVoiceEnd;
        return id !== seat && end != null &&
          (end + REST * 1000 > stamp || end < lastEnd || (end === lastEnd && id < seat));
      })) return -1;
      voice = sfx.speech(take, null, { spatial: false, volume: .18, when: t + .02 });
      if (voice) {
        next = voice.began + take.duration + REST;
        lastEnd = stamp + (voice.began + take.duration - t) * 1000;
        if (row) row.pairVoiceEnd = lastEnd;
      }
    }
    if (!voice || t < voice.began || voice.time() < 0) return -1;
    const elapsed = t - voice.began, index = Math.floor(elapsed / PAIR_SLOT);
    return index < letters.length && elapsed % PAIR_SLOT < .65 && PAIR_ALPHABET.includes(letters[index]) ? index : -1;
  }
  return { read, clear };
}
