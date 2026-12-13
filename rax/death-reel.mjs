// The wrist and the file use the same two cuts and the same game ticks.
import { skinOf } from './skin.mjs';
import { demoCamera } from './demo-camera.mjs';
import { REEL_FPS, reelSoundtrack, replayStampSVG } from './reel-format.mjs';

// (`slow`: a crash through the glass, shown slowly both times: glass.mjs.)
export function deathCuts(frames, death, hz, before, after, slow = false) {
  if (!frames?.length) return [];
  const start = Math.max(frames[0].tick, death - before * hz);
  const end = Math.min(frames.at(-1).tick, death + after * hz);
  if (end <= start) return [];
  const close = Math.max(start, Math.min(end, death) - .85 * hz);
  return [{ start, end, rate: slow ? .4 : 1, zoom: 1 }, { start: close, end, rate: slow ? .2 : .75, zoom: 1.3 }];
}

// Only the small immediate preview is rasterized here. The uploaded scene
// contains the full geometry, including the close-up, for Oven to render.
export async function prepareDeathTape(tape, hz, describe, revision) {
  await import('./jszip.js');
  const zip = new window.JSZip(), ids = new WeakMap(), models = [], sizes = [];
  const buffer = tape.sound?.buffer, sampleRate = buffer?.sampleRate || 48000;
  const pcm = new Int16Array((buffer?.length || 0) * 2);
  for (let ch = 0; buffer && ch < 2; ch++) {
    const samples = buffer.getChannelData(Math.min(ch, buffer.numberOfChannels - 1));
    for (let i = 0; i < samples.length; i++) pcm[i * 2 + ch] = Math.round(Math.max(-1, Math.min(1, samples[i])) * 32767);
  }
  let duration = 0;
  const cuts = tape.cuts.map(cut => {
    const at = duration;
    duration += (cut.end - cut.start) / (hz * cut.rate);
    return { ...cut, at, offset: (tape.sound?.before || 0) + (cut.start - tape.tick) / hz };
  });
  const demo = { version: 2, topology: [], bodyModels: {}, skins: [], modelSkins: {}, pictures: [], revision, duration, sampleRate, cuts, sizes, sky: tape.scenery.sky, frames: [] };
  const timing = [], pendingModels = [], indices = new WeakMap();
  const skins = [], skinIds = new WeakMap(), pictures = new Map();
  function keepSkin(mesh, id) {
    const skin = mesh.skin || skinOf(mesh);
    if (!skin) return null;
    let index = skinIds.get(skin);
    if (index === undefined) {
      index = skins.length;
      skins.push(skin); skinIds.set(skin, index); demo.skins.push(skin.length);
      for (let i = 0; i < skin.length; i += 7) {
        const key = skin[i], picture = tape.scenery.pictures?.get(key);
        if (!picture || pictures.has(key)) continue;
        const { width, height } = picture;
        let pixels = picture.pixels;
        if (!pixels) {
          const canvas = document.createElement('canvas');
          canvas.width = width; canvas.height = height;
          const ctx = canvas.getContext('2d');
          ctx.drawImage(picture, 0, 0);
          pixels = ctx.getImageData(0, 0, width, height).data;
        }
        pictures.set(key, { width, height, pixels });
        demo.pictures.push([key, width, height]);
      }
    }
    demo.modelSkins[id] = index;
    return index;
  }
  const command = (mesh, ...pose) => {
    let id = ids.get(mesh);
    if (id === undefined) {
      id = models.length;
      let topology = null;
      if (mesh.indices) {
        topology = indices.get(mesh.indices);
        if (topology === undefined) {
          topology = demo.topology.length;
          indices.set(mesh.indices, topology);
          demo.topology.push(Array.from(mesh.indices));
        }
        demo.bodyModels[id] = topology;
      }
      const vertices = mesh.indices ? mesh.vertices : new Float32Array(mesh);
      models.push(vertices); sizes.push(vertices.length); ids.set(mesh, id);
      pendingModels.push([id, vertices, topology, keepSkin(mesh, id)]);
    }
    return [id, ...pose];
  };
  demo.dome = tape.scenery.dome?.map(mesh => command(mesh)[0]);
  demo.scenery = []; // Each frame carries the scenery visible from its recorded position.
  let worker;
  try {
    let render;
    if (typeof Worker !== 'undefined' && typeof OffscreenCanvas !== 'undefined') {
      worker = new Worker(new URL('./demo-camera.mjs', import.meta.url), { type: 'module' });
      render = data => new Promise((resolve, reject) => {
        worker.onmessage = ({ data }) => data.error ? reject(Error(data.error)) : resolve(data);
        worker.onerror = e => reject(Error(e.message || 'Replay camera failed'));
        worker.onmessageerror = () => reject(Error('Unreadable replay frame'));
        worker.postMessage(data);
      });
    } else {
      const draw = demoCamera(document.createElement('canvas'));
      render = data => new Promise((resolve, reject) => draw(data).toBlob(blob => blob ? resolve(blob) : reject(Error('Replay frame failed'))));
    }
    let sentTopology = 0, sentSkins = 0, sentPictures = 0;
    for (let i = 0; i < Math.ceil(duration * REEL_FPS); i++) {
      const at = i / REEL_FPS, cut = cuts.findLast(part => part.at <= at), actors = [];
      const shot = describe(Math.min(cut.end, cut.start + (at - cut.at) * hz * cut.rate),
        (...args) => actors.push(command(...args)));
      const frame = { actors, shot, zoom: cut.zoom };
      demo.frames.push(frame);
      const picture = await render({ ...frame, models: pendingModels.splice(0), topology: demo.topology.slice(sentTopology),
        skins: skins.slice(sentSkins), pictures: [...pictures].slice(sentPictures), scenery: i ? null : demo.scenery, dome: i ? null : demo.dome, background: demo.sky });
      sentTopology = demo.topology.length; sentSkins = skins.length; sentPictures = pictures.size;
      zip.file('frame-' + String(timing.length).padStart(5, '0') + '.png', picture);
      timing.push({ timestamp: at * 1000, duration: Math.min(1 / REEL_FPS, duration - at) * 1000 });
    }
  } finally { worker?.terminate(); }
  if (demo.frames[0]?.shot.hud) zip.file('replay-stamp.svg', replayStampSVG(demo.frames[0].shot.hud));
  zip.file('timing.json', JSON.stringify(timing));
  zip.file('soundtrack.wav', reelSoundtrack(demo, pcm));
  zip.file('rax-demo.json', JSON.stringify(demo));
  zip.file('rax-models.bin', await new Blob([...models, ...skins, ...[...pictures.values()].map(p => p.pixels)]).arrayBuffer());
  zip.file('rax-audio.pcm', pcm.buffer);
  return zip.generateAsync({ type: 'blob', compression: 'DEFLATE', compressionOptions: { level: 1 } });
}

export { AC_ORIGIN, postTape, tapeName } from './post-tape.mjs';
