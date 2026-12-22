// Names in the 2021 Construct export, including the spelling of "elipse".
// The server exposes just these files. Neither a player nor a cartridge
// supplies a URL.
export const paintRecordings = Object.freeze({
  hover: 'generic - button rollover',
  noDown: 'generic - no button pressed (metal brush)',
  no: 'generic - no button released (middle)',
  paintDown: 'generic - paint button pressed (psst)',
  paint: 'generic - paint button released (cha)',
  line: 'line - start',
  softy: 'softy - landed',
  stamp: 'stamp - stick',
  rect: 'box - start',
  triangle: 'triangle - start',
  ellipse: 'elipse - start',
  spin: 'spin - theme',
});

const buttons = ['hover','noDown','no','paintDown','paint'];

export function paintSounds() {
  const clips = new Map();
  let theme;
  // Fetch at the wall, decode on the existing mixer after its first gesture.
  // The loader never plays anything. A late response can only help a later turn.
  function prepare(key, mix, now) {
    if (!Object.hasOwn(paintRecordings,key)) return;
    let clip = clips.get(key);
    if (!clip || now >= clip.retry) {
      clip = {};
      clips.set(key,clip);
      clip.bytes = fetch(new URL('./sounds/no-paint/'+key+'.webm',import.meta.url))
        .then(r => r.ok ? r.arrayBuffer() : null)
        .catch(() => null);
    }
    if (!clip.decoding && mix.audio?.decodeAudioData) {
      clip.decoding = true;
      clip.bytes.then(bytes => bytes && mix.audio.decodeAudioData(bytes)).catch(() => null)
        .then(buffer => {
          clip.buffer = buffer;
          if (!buffer) clip.retry = performance.now()+30000;
        });
    }
  }
  function warm(mix, now, brush) {
    if (typeof window === 'undefined') return;
    for (const key of buttons) prepare(key,mix,now);
    if (brush) prepare(brush,mix,now);
  }
  function play(mix, key, place, volume, delay=0) {
    const buffer = clips.get(key)?.buffer;
    if (!buffer) return false;
    const a = mix.audio, rate = mix.rate || 1, start = a.currentTime+delay/rate;
    const end = start + (key==='hover' ? .13 : buffer.duration)/rate;
    const out = mix.effectOutput(place,end+.02);
    if (!out) return false;
    const src = a.createBufferSource(), level = a.createGain();
    src.buffer = buffer;
    src.playbackRate.value = rate;
    level.gain.setValueAtTime(volume,start);
    level.gain.setTargetAtTime(0,end-.024,.006);
    src.connect(level).connect(out);
    src.onended = () => {
      src.disconnect();
      level.disconnect();
      if (theme?.src === src) theme = null;
    };
    if (key==='spin') theme = {src,level};
    src.start(start);
    src.stop(end);
    return true;
  }
  function stop() {
    if (!theme) return;
    const {src,level} = theme, now = src.context.currentTime;
    level.gain.cancelScheduledValues(now);
    level.gain.setTargetAtTime(0,now,.008);
    src.stop(now+.04);
    theme = null;
  }
  return {
    warm, stop,
    loading(action) {
      return [action,action+'Down'].some(key => {
        const clip=clips.get(key);
        return clip?.decoding && clip.buffer===undefined;
      });
    },
    hover: mix => play(mix,'hover',null,.028),
    brush: (mix,key) => play(mix,key,null,key==='spin' ? .08 : .15),
    // One short press and release for the winning answer, including jumps.
    choice(mix,action,place) {
      if (!clips.get(action)?.buffer || !clips.get(action+'Down')?.buffer) return false;
      play(mix,action+'Down',place,.19);
      return play(mix,action,place,.28,.105);
    },
  };
}
