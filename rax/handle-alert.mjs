import { hzOf } from './device.mjs';

export const HANDLE_BEAT = 90;
const idle = {}, alertMs = 3000;

// “Get a handle!” in PruttiVox, tuned in advance with voice/avox.py.
// Only an audible guest seat needs the take.
async function loadVoice(audio) {
  const response = await fetch(new URL('./sounds/handle-voice.mp3', import.meta.url));
  if (!response.ok) throw Error('Handle call unavailable');
  return audio.decodeAudioData(await response.arrayBuffer());
}

// Two chirps and an answer. H resolves the phrase an octave up.
function chime(sfx, opening) {
  const bus = sfx.audio.createGain();
  bus.connect(sfx.speakerMix);
  const notes = opening ? [69, 73, 76, 80, 81] : [76, 81, null, 76, 81];
  notes.forEach((note, i) => {
    if (!note) return;
    const at = i * HANDLE_BEAT / 1000, hz = hzOf(note), last = i === notes.length - 1;
    const pan = (i - 2) * .09;
    sfx.voice(hz, last ? .32 : .14, { at, pan, bus, volume:.042, attack:.004, slide:1.025, sweep:.045 });
    sfx.voice(hz * 2, .105, { at, pan, bus, volume:.012, type:'sine', slide:.985 });
  });
  return () => bus.gain.setTargetAtTime(0, bus.context.currentTime, .009);
}

// Use the same clock for the pixels, music and handoff. A held button or
// server echo can change the explanation without restarting the alarm.
export function handleAlert(sfx, prepare = loadVoice) {
  let hint = idle, buffer, loading = false, retry = 0, voice, hush, muted = false;
  function quiet() {
    hush?.();
    voice?.stop();
    hush = voice = null;
  }
  function show(next) {
    quiet();
    hint = next;
    muted = false;
    if (next !== idle && !sfx.ready) void sfx.wake();
  }
  const clear = () => show(idle);
  return {
    get opening() { return !!hint.opening; },
    remind(reason, now) {
      if (hint.opening) return;
      if (hint.reason && now - hint.at < alertMs) {
        hint.reason = reason;
        return;
      }
      show({ reason, at:now });
    },
    open() {
      if (hint.opening) return;
      show({ opening:true });
    },
    clear,
    read(now, docked = false) {
      if (hint.reason && now - hint.at >= alertMs) clear();
      // A slow frame after the key press shouldn't swallow the burst.
      if (hint.opening) hint.at ??= now;
      return docked && hint === idle ? null : hint;
    },
    // Only a confirmation that reached the canvas can open the account UI.
    painted(visible, now, reduced, canSpeak) {
      if (!visible) {
        if (hint !== idle) clear();
        return false;
      }
      if (sfx.ready && sfx.masterVolume?.gain.value && !muted) {
        if (!buffer && !loading && now >= retry && !hint.opening) {
          loading = true;
          prepare(sfx.audio).then(take => { buffer = take; })
            .catch(() => { retry = now + 30000; }).finally(() => { loading = false; });
        }
        const age = now - hint.at;
        if (hint !== idle && !hush && age < 450) hush = chime(sfx, hint.opening);
        if (hint.reason && !voice && buffer && age < 1400 && canSpeak && !sfx.scheduledSpeech.size) {
          // The first syllable lands 130 ms into the clip, on beat five.
          const when = sfx.audio.currentTime + Math.max(.015, (5 * HANDLE_BEAT - 130 - age) / 1000);
          voice = sfx.speech(buffer, null, { spatial:false, volume:.36, when });
        }
      } else if (hush || voice || (sfx.ready && hint !== idle)) {
        // Turning sound back on shouldn't repeat a call or play a stale one.
        quiet();
        muted = true;
      }
      if (!hint.opening || hint.at == null || now - hint.at < (reduced ? 75 : 6 * HANDLE_BEAT)) return false;
      clear();
      return true;
    },
  };
}
