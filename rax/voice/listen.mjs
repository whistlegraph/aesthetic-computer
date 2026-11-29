#!/usr/bin/env node
// 👂 Hear the batch, through the same player the game uses (rax/voice.mjs), against a 120 click.
//   node rax/voice/listen.mjs          → http://127.0.0.1:8177  (this machine only)
// (No page? `node rax/voice/generate.mjs --play` plays the clips in order with afplay.)
import http from 'node:http';
import { readFile } from 'node:fs/promises';
import { dirname, join, normalize } from 'node:path';
import { fileURLToPath } from 'node:url';
import { execFile } from 'node:child_process';

const HERE = dirname(fileURLToPath(import.meta.url));
const TYPES = { html: 'text/html; charset=utf-8', mjs: 'text/javascript', json: 'application/json', mp3: 'audio/mpeg' };
const port = Number(process.env.PORT || 8177);
http.createServer(async (req, res) => {
  const path = decodeURIComponent(new URL(req.url, 'http://x').pathname);
  const file = path === '/' ? join(HERE, 'listen.html') : path === '/voice.mjs' ? join(HERE, '../voice.mjs')
    : /^\/voice\/(manifest\.json|clips\/[a-z0-9-]+\.mp3)$/.test(path) ? join(HERE, normalize(path.slice(7))) : null;
  try {
    if (!file) throw 0;
    res.writeHead(200, { 'Content-Type': TYPES[file.split('.').pop()], 'Cache-Control': 'no-store' }).end(await readFile(file));
  } catch { res.writeHead(404).end(); }
}).listen(port, '127.0.0.1', () => {
  console.log(`rax's voice: http://127.0.0.1:${port}  (ctrl-c to stop)`);
  if (!process.argv.includes('--no-open')) execFile('open', [`http://127.0.0.1:${port}`], () => {});
});
