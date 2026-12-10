// These Rax modules draw the browser view. Server, build and host files use the fleet deploy path.
const renderer = new Set(['rax/hud-strokes.mjs', 'rax/project.mjs', 'rax/view.mjs', 'rax/lens-host.mjs', 'rax/lens-host-gl.mjs']);
const pieces = 'system/public/aesthetic.computer/';

export function releasePath(file) {
  if (renderer.has(file)) return '/' + file;
  if (typeof file === 'string' && /^system\/public\/aesthetic\.computer\/disks\/(?:[\w-]+\/)*[\w-]+\.mjs$/.test(file) && !/\s/.test(file)) return '/' + file.slice(pieces.length);
  return null;
}
