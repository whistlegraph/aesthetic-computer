// The portrait camera for a saved death. Only the exporter creates this scene.
import { CanvasScene } from './scene-canvas.mjs';
import { Projector } from './project.mjs';

export const REEL_WIDTH = 1080, REEL_HEIGHT = 1920;

export function demoCamera(canvas) {
  const renderer = new CanvasScene(canvas, { maxTriangles: 32768 });
  renderer.resize(REEL_WIDTH, REEL_HEIGHT);
  const camera = new Projector(renderer.scene), meshes = [];
  let room, sky;
  return function render({ models, scenery, background, actors, shot, zoom = 1 }) {
    for (const [id, vertices] of models) meshes[id] = vertices;
    if (scenery) { room = scenery; sky = background; }
    renderer.beginFrame();
    camera.camera(shot.eye, shot.aim, canvas.width / canvas.height);
    camera.sx *= zoom;
    camera.sy *= zoom;
    camera.frame();
    for (const list of [actors, room]) {
      for (const [id, ...pose] of list) camera.draw(meshes[id], ...pose);
    }
    renderer.present({ clear: sky });
    return canvas;
  };
}

if (typeof WorkerGlobalScope !== 'undefined' && self instanceof WorkerGlobalScope) {
  const render = demoCamera(new OffscreenCanvas(REEL_WIDTH, REEL_HEIGHT));
  self.onmessage = async ({ data }) => {
    try {
      const frame = await render(data).convertToBlob({ type: 'image/png' });
      self.postMessage(frame);
    } catch (error) {
      self.postMessage({ error: error.message || 'Replay frame failed' });
    }
  };
}
