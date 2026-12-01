// The portrait camera for a saved death. Only the exporter creates this scene.
import { CanvasScene } from './scene-canvas.mjs';
import { Projector } from './project.mjs';

export function demoCamera(canvas) {
  const renderer = new CanvasScene(canvas, { maxTriangles: 32768 });
  renderer.resize(99, 176);
  const camera = new Projector(renderer.scene), meshes = [];
  let room, sky;
  return function render({ models, scenery, background, actors, shot }) {
    for (const [id, vertices] of models) meshes[id] = vertices;
    if (scenery) { room = scenery; sky = background; }
    renderer.beginFrame();
    camera.camera(shot.eye, shot.aim, canvas.width / canvas.height);
    camera.frame();
    for (const list of [actors, room]) {
      for (const [id, ...pose] of list) camera.draw(meshes[id], ...pose);
    }
    renderer.present({ clear: sky });
    return canvas;
  };
}

if (typeof WorkerGlobalScope !== 'undefined' && self instanceof WorkerGlobalScope) {
  const render = demoCamera(new OffscreenCanvas(99, 176));
  self.onmessage = ({ data }) => {
    const picture = render(data).transferToImageBitmap();
    self.postMessage(picture, [picture]);
  };
}
