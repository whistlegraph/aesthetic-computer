// Bundle the same renderer and worker for each browser. The test has no
// dependency on a Rax server, a running development checkout or a login.
import { createRequire } from 'node:module';
import { copyFile, mkdir } from 'node:fs/promises';
import { basename, dirname, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const here = dirname(fileURLToPath(import.meta.url));
const root = resolve(here, '../../..');
const require = createRequire(import.meta.url);
const { build } = require(require.resolve('esbuild', { paths: [here, resolve(root, 'system')] }));
const output = process.argv[2];
if (!output) throw Error('Pass the destination directory for the Mac app resources.');
await mkdir(output, { recursive: true });
const publicAC = resolve(root, 'system/public/aesthetic.computer');
const aliases = {
  name: 'rax-browser-paths',
  setup(builder) {
    // Mirror the client aliases in rax/server.mjs. The rest are relative.
    builder.onResolve({ filter: /^\.\/(ac\/lib\/|auth0\.js|engine\/|vox\.mjs|aesel-guide-sprite\.mjs)/ }, args => {
      const name = args.path.split('?')[0];
      if (name.startsWith('./engine/')) return { path: resolve(root, 'xbox/live', basename(name)) };
      if (name === './auth0.js') return { path: resolve(publicAC, 'dep/auth0-spa-js.production.js') };
      return { path: resolve(publicAC, 'lib', basename(name)) };
    });
  },
};
await build({
  entryPoints: [resolve(here, 'bench.mjs'), resolve(root, 'rax/bowl-worker.mjs')],
  bundle: true, minify: true, format: 'esm', platform: 'browser',
  outdir: output, outExtension: { '.js': '.mjs' }, entryNames: '[name]',
  external: ['https'], // Node-only branch of KidLisp.
  plugins: [aliases],
});
await copyFile(resolve(here, 'index.html'), resolve(output, 'index.html'));
