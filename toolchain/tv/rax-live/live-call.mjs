// 📣 The camera has a little speaker, and through it calls the people
// watching the feed into the bowl (2026-12-19, @jeffrey: "lets say the
// steaming eye has a little speaker so it can speak to the audiences").
// The sign (live-overlay.mjs) keeps the time: each time it calls, it asks
// for `liveCall`, and the sung line goes out on the same protected output
// as the world's sounds. Nobody in the bowl hears it. It belongs to the
// broadcast page alone.
export { callVoice } from "./live-chant.mjs";

// Runs in the broadcast browser before the page's own scripts. `clip` is a
// sound file in base64 that the browser can decode (Ogg Opus).
export function installCall(clip) {
  let context, buffer;
  globalThis.liveCall = async () => {
    const game = globalThis.raxSfx;
    // A viewer's comment being read, or a player speaking, is not sung over.
    if (!game?.ready || globalThis.liveCalling || globalThis.liveNarration || globalThis.liveSpeaking?.()) return false;
    const audio = game.audio;
    if (context !== audio) { context = audio; buffer = null; }
    try {
      buffer ??= await audio.decodeAudioData(Uint8Array.from(atob(clip), (c) => c.charCodeAt(0)).buffer);
    } catch { return false; }
    // (The page can take a new sound context while the clip decodes.)
    if (game.audio !== audio || globalThis.liveCalling || globalThis.liveNarration) return false;
    const source = audio.createBufferSource(), gain = audio.createGain();
    source.buffer = buffer;
    gain.gain.value = 0.6;
    source.connect(gain).connect(game.output);
    source.onended = () => {
      if (globalThis.liveCalling === source) globalThis.liveCalling = null;
      source.disconnect();
      gain.disconnect();
    };
    globalThis.liveCalling = source;
    source.start();
    return true;
  };
}
