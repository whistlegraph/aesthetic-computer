// Camera cuts are ordinary AC frame ZIPs. Their source codes live inside the
// final ZIP so it can be re-edited even after Oven publishes the video.
import { reelSoundtrack } from './reel-format.mjs';
export const CAMERA_FPS = 30,
  CAMERA_HZ = 48000,
  CAMERA_WIDTH = 320,
  CAMERA_HEIGHT = 180;
const frameName = (i) => 'frame-' + String(i).padStart(5, '0') + '.png';
const codePattern = /^![a-z0-9]+$/i;

export function cameraArchive(Zip, frames, pcm, slate) {
  if (
    !frames.length ||
    frames.length > 30 * CAMERA_FPS ||
    pcm.length !== ((frames.length * CAMERA_HZ) / CAMERA_FPS) * 2
  )
    throw Error('Camera tape must contain matching picture and stereo sound, up to 30 seconds');
  const archive = new Zip();
  frames.forEach((picture, i) => archive.file(frameName(i), picture));
  const duration = frames.length / CAMERA_FPS;
  archive.file(
    'timing.json',
    JSON.stringify(
      frames.map((_, i) => ({ timestamp: (i * 1000) / CAMERA_FPS, duration: 1000 / CAMERA_FPS })),
    ),
  );
  archive.file(
    'soundtrack.wav',
    reelSoundtrack({ duration, sampleRate: CAMERA_HZ, cuts: [{ at: 0, rate: 1, offset: 0 }] }, pcm),
  );
  archive.file(
    'camera.json',
    JSON.stringify({ version: 1, fps: CAMERA_FPS, width: CAMERA_WIDTH, height: CAMERA_HEIGHT, ...slate }),
  );
  return archive.generateAsync({ type: 'uint8array', compression: 'STORE' });
}

export async function spliceCameraTapes(Zip, codes, load, director) {
  if (codes.length < 2 || codes.some((c) => !codePattern.test(c)))
    throw Error('Choose at least two !tape codes in playback order');
  const frames = [],
    tracks = [],
    edits = [];
  for (const code of codes) {
    const zip = await Zip.loadAsync(await load(code));
    const slate = await zip.file('camera.json')?.async('string');
    if (!slate || JSON.parse(slate).version !== 1) throw Error(code + ' is not a Camera OS source clip');
    const times = JSON.parse(await zip.file('timing.json').async('string'));
    if (!times.length || frames.length + times.length > 30 * CAMERA_FPS)
      throw Error('The final tape must fit in 30 seconds');
    const wav = await zip.file('soundtrack.wav').async('uint8array');
    const view = new DataView(wav.buffer, wav.byteOffset, wav.byteLength);
    const samples = ((times.length * CAMERA_HZ) / CAMERA_FPS) * 2;
    if (
      wav.length < 44 + samples * 2 ||
      view.getUint32(24, true) !== CAMERA_HZ ||
      view.getUint16(22, true) !== 2 ||
      view.getUint16(34, true) !== 16
    )
      throw Error('Unsupported camera soundtrack ' + code);
    const track = new Int16Array(samples);
    for (let i = 0; i < samples; i++) track[i] = view.getInt16(44 + i * 2, true);
    tracks.push(track);
    edits.push({ code, startFrame: frames.length, frames: times.length });
    for (let i = 0; i < times.length; i++) frames.push(await zip.file(frameName(i)).async('uint8array'));
  }
  const pcm = new Int16Array(((frames.length * CAMERA_HZ) / CAMERA_FPS) * 2);
  let at = 0;
  for (const track of tracks) {
    pcm.set(track, at);
    at += track.length;
  }
  return {
    file: await cameraArchive(Zip, frames, pcm, { director, edits }),
    seconds: frames.length / CAMERA_FPS,
  };
}

export function cameraRecorder(game, sfx) {
  let run = null;
  function stop(error) {
    if (run) {
      run.reject(error);
      run = null;
    }
  }
  return {
    stop,
    get rolling() {
      return !!run;
    },
    record(seconds, take, director) {
      if (run || !Number.isInteger(seconds) || seconds < 1 || seconds > 5)
        throw Error('Choose a clip length from one to five seconds');
      const sound = sfx.captureClip(0, seconds);
      if (!sound) throw Error('Enable game sound before recording');
      const film = new OffscreenCanvas(CAMERA_WIDTH, CAMERA_HEIGHT);
      const ctx = film.getContext('2d', { willReadFrequently: true });
      return new Promise((resolve, reject) => {
        run = {
          take, director,
          sound,
          ctx,
          film,
          deadline: performance.now() + (seconds + 4) * 1000,
          start: sfx.audio.currentTime,
          count: seconds * CAMERA_FPS,
          pictures: [],
          resolve,
          reject,
        };
      });
    },
    frame(take) {
      if (!run) return;
      const r = run;
      if (r.take !== take || document.hidden) {
        stop(Error('Camera left the take before the clip finished'));
        return;
      }
      if (performance.now() > r.deadline) {
        stop(Error('Camera audio timed out'));
        return;
      }
      const elapsed = sfx.audio.currentTime - r.start;
      const wanted = Math.min(r.count, Math.floor(elapsed * CAMERA_FPS) + 1);
      if (r.pictures.length < wanted) {
        r.ctx.drawImage(game, 0, 0, CAMERA_WIDTH, CAMERA_HEIGHT);
        const picture = r.film.convertToBlob({ type: 'image/png' }).then((blob) => blob.arrayBuffer());
        while (r.pictures.length < wanted) r.pictures.push(picture);
      }
      if (elapsed > r.count / CAMERA_FPS + 2 && !r.sound.buffer) {
        stop(Error('Camera audio unavailable'));
        return;
      }
      if (r.pictures.length !== r.count || !r.sound.buffer) return;
      run = null;
      (async () => {
        const audio = r.sound.buffer,
          pcm = new Int16Array(((r.count * CAMERA_HZ) / CAMERA_FPS) * 2);
        for (let ch = 0; ch < 2; ch++) {
          const data = audio.getChannelData(Math.min(ch, audio.numberOfChannels - 1));
          for (let i = 0; i < pcm.length / 2; i++)
            pcm[i * 2 + ch] = Math.round(
              Math.max(
                -1,
                Math.min(1, data[Math.min(data.length - 1, Math.floor((i * audio.sampleRate) / CAMERA_HZ))]),
              ) * 32767,
            );
        }
        await import('./jszip.js');
        return cameraArchive(window.JSZip, await Promise.all(r.pictures), pcm, { director: r.director, take });
      })().then(r.resolve, r.reject);
    },
  };
}
