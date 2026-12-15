// Raxbox serves a read-only renderer and examples on loopback. Nothing here
// starts a game, joins a room, or has access to the publishing service.
import { createServer } from 'node:http';
import { readFile, readFileSync } from 'node:fs';
import { extname, resolve, posix } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const root = fileURLToPath(new URL('../../', import.meta.url));
const routes = new Set(['/', '/~goo', '/~model', '/~blocks', '/~pool', '/~raxbox', '/~raxbox~pool', '/~raxbox~goo', '/~raxbox~model', '/~raxbox~blocks', '/raxbox~pool', '/raxbox', '/raxbox~goo', '/raxbox~model', '/raxbox~blocks']);
const types = { '.html': 'text/html', '.css': 'text/css', '.mjs': 'text/javascript', '.lisp': 'text/plain', '.svg': 'image/svg+xml' };

// Serve only the transitive static imports of these trusted local modules.
// Keep the browser's engine alias identical to the one in the RAX host.
function assets() {
  const files = new Map();
  function add(url) {
    if (files.has(url)) return;
    const file = resolve(root, url.replace(/^\/rax\/engine\//, '/xbox/live/').slice(1));
    files.set(url, file);
    if (!url.endsWith('.mjs')) return;
    for (const [, spec] of readFileSync(file, 'utf8').matchAll(/^(?:import|export)\s+(?:[^;'"\n]+?\s+from\s+)?['"](\.[^'"]+)['"]/gm))
      add(posix.join(posix.dirname(url), spec));
  }
  for (const file of ['index.html', 'cube.svg', 'client.mjs']) add('/rax/box/' + file);
  for (const name of ['goo', 'hermit', 'blocks']) add('/rax/examples/' + name + '.lisp');
  return files;
}

export function raxboxHandler(sourcePath) {
  const files = assets();
  if (sourcePath) files.set('/input.lisp', resolve(sourcePath));
  return (req, res) => {
    const path = req.url.split('?')[0].replace(/^\/_raxbox\//,'/');
    const file = files.get(routes.has(path) ? '/rax/box/index.html' : path);
    const reject = (status) => { res.writeHead(status); res.end(); };
    if (!/^(127\.0\.0\.1|localhost)(:\d+)?$/.test(req.headers.host || '')) return reject(403);
    if (req.method !== 'GET' && req.method !== 'HEAD') return reject(405);
    if (!file) return reject(404);
    readFile(file, (err, data) => {
      if (err) return reject(404);
      res.writeHead(200, {
        'Content-Type': types[extname(file)] + '; charset=utf-8',
        'Cache-Control': 'no-store',
        'X-Content-Type-Options': 'nosniff',
        'Content-Security-Policy': "default-src 'self'; style-src 'self' 'unsafe-inline'; img-src 'self' data: blob:; object-src 'none'; frame-ancestors 'none'",
        ...(sourcePath && path === '/rax/examples/goo.lisp' ? { 'X-Raxbox-Input': '1' } : {}),
      });
      res.end(data);
    });
  };
}

export const createRaxbox = sourcePath => createServer(raxboxHandler(sourcePath));

export function startRaxbox(sourcePath = process.argv[2]) {
  const app = createRaxbox(sourcePath);
  app.listen(Number(process.env.RAXBOX_PORT || process.env.RAX_PREVIEW_PORT || 60313), '127.0.0.1', () => {
    console.log('Raxbox  http://127.0.0.1:' + app.address().port + '/');
  });
  return app;
}

if (process.argv[1] && import.meta.url === pathToFileURL(process.argv[1]).href) startRaxbox();
