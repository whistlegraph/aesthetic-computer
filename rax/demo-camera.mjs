// The portrait camera for a saved death. Only the exporter creates this scene.
import { CanvasScene } from './scene-canvas.mjs';
import { Projector } from './project.mjs';

import { FILM_WIDTH, FILM_HEIGHT, inkReplayStamp } from './reel-format.mjs';

export function demoCamera(canvas, width = FILM_WIDTH, height = FILM_HEIGHT) {
  const renderer = new CanvasScene(canvas, { maxTriangles: 32768 });
  renderer.resize(width, height);
  const camera = new Projector(renderer.scene), meshes = [];
  let room, sky, skyLayers;
  return function render({ models, scenery, dome, background, actors, shot, zoom = 1 }) {
    for (const [id, vertices] of models) meshes[id] = vertices;
    if (scenery) { room = scenery; sky = background; skyLayers = dome?.map(id => meshes[id]); }
    renderer.beginFrame();
    const lens = camera.replayCamera(shot, canvas.width / canvas.height, zoom, false);
    camera.replaySky(skyLayers);
    for (const list of [actors, room]) {
      for (const [id, ...pose] of list) camera.draw(meshes[id], ...pose);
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
