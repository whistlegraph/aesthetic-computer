// A stand-in for Spaces (ask-audio.mjs's store): objects in memory, read only through a signed URL it serves.
import http from 'node:http';
import { once } from 'node:events';
import { createHmac, randomBytes } from 'node:crypto';

export async function fakeSpaces() {
  const objects = new Map(), secret = randomBytes(8), sign = key => createHmac('sha256', secret).update(key).digest('hex');
  const server = http.createServer((req, res) => {
    const url = new URL(req.url, 'http://x'), key = decodeURIComponent(url.pathname.slice(1));
    const object = objects.get(key);
    if (url.searchParams.get('sig') !== sign(key) || !object) return res.writeHead(403).end();
    res.writeHead(200, { 'Content-Type': object.type }).end(object.bytes);
  });
  server.listen(0, '127.0.0.1');
  await once(server, 'listening');
  const base = `http://127.0.0.1:${server.address().port}/`;
  return {
    objects,
    async put(key, bytes, type) { objects.set(key, { bytes: Buffer.from(bytes), type }); },
    async url(key) { return base + encodeURIComponent(key) + '?sig=' + sign(key); },
    async remove(key) { objects.delete(key); },
    close: () => new Promise(r => server.close(r)),
  };
}
