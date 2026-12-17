// Preloaded only in the isolated Node regression. Mirror the browser paths
// used by view.mjs with the real modules from the same read-only snapshot.
import { registerHooks } from 'node:module';

const game = new URL('../', import.meta.url);
const ac = new URL('../system/public/aesthetic.computer/', game);
const engine = new URL('../xbox/live/', game);

function browserPath(file) {
  if (file.startsWith('ac/lib/')) return new URL(file.slice('ac/'.length), ac);
  if (file === 'vox.mjs' || file === 'aesel-guide-sprite.mjs') return new URL('lib/' + file, ac);
  if (/^engine\/(?:scene3d|scene3d-webgpu|block-font)\.mjs$/.test(file))
    return new URL(file.slice('engine/'.length), engine);
}

registerHooks({
  resolve(specifier, context, next) {
    if (!specifier.startsWith('.') || !context.parentURL?.startsWith(game.href))
      return next(specifier, context);
    const url = new URL(specifier, context.parentURL);
    const target = url.href.startsWith(game.href) && browserPath(url.pathname.slice(game.pathname.length));
    return next(target ? target.href + url.search + url.hash : specifier, context);
  },
});

// lens-host coordinates GPU startup across windows. In Node that idle port
// would keep the process alive after every assertion has finished.
globalThis.BroadcastChannel = class extends BroadcastChannel {
  constructor(name) {
    super(name);
    if (this.name === 'rax-gpu-start') this.unref();
  }
};
