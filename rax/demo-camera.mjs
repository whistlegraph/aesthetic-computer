// The portrait camera for a saved death. Only the exporter creates this scene.
import { CanvasScene } from './scene-canvas.mjs';
import { setSkin } from './skin.mjs';
import { Projector } from './project.mjs';

import { FILM_WIDTH, FILM_HEIGHT, inkReplayStamp, unpackBodyPose } from './reel-format.mjs';

export function demoCamera(canvas, width = FILM_WIDTH, height = FILM_HEIGHT) {
  const renderer = new CanvasScene(canvas, { maxTriangles: 32768 });
  renderer.resize(width, height);
  const camera = new Projector(renderer.scene), meshes = [];
  const shapes = [], posed = [], surfaces = [], layers = new Map();
  camera.textures = key => layers.get(key) ?? -1;
  let room, sky, skyLayers;
  return function render({ models, topology = [], skins = [], pictures = [], scenery, dome, background, actors, shot, zoom = 1 }) {
    for (const indices of topology) shapes.push({ indices, out: new Float32Array(indices.length * 6) });
    surfaces.push(...skins);
    for (const [key, picture] of pictures) {
      const layer = layers.size;
      layers.set(key, layer);
      renderer.texture(layer, picture);
    }
    for (const [id, vertices, shape, skin] of models) {
      meshes[id] = vertices;
      if (shape != null) posed[id] = shapes[shape];
      if (skin != null) setSkin(posed[id]?.out || vertices, surfaces[skin]);
    }
    if (scenery) { room = scenery; sky = background; skyLayers = dome?.map(id => meshes[id]); }
    renderer.beginFrame();
    const lens = camera.replayCamera(shot, canvas.width / canvas.height, zoom, false);
    camera.replaySky(skyLayers);
    for (const list of [actors, room]) {
      for (const [id, ...pose] of list) {
        const shape = posed[id];
        camera.draw(shape ? unpackBodyPose(shape.indices, meshes[id], shape.out) : meshes[id], ...pose);
      }
    }
    renderer.present({ clear: sky, lens, overlay: shot.hud && (image => inkReplayStamp(image, shot.hud)) });
    return canvas;
  };
}

if (typeof WorkerGlobalScope !== 'undefined' && self instanceof WorkerGlobalScope) {
  const render = demoCamera(new OffscreenCanvas(FILM_WIDTH, FILM_HEIGHT));
  self.onmessage = async ({ data }) => {
    try {
      const frame = await render(data).convertToBlob({ type: 'image/png' });
      self.postMessage(frame);
    } catch (error) {
      self.postMessage({ error: error.message || 'Replay frame failed' });
    }
  };
}
