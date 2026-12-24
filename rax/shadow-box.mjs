#!/usr/bin/env node
// 👥 The shadow's box (tape.mjs, tape-link.mjs; 2026-12-24, for one bowl on
// several boxes). A second bowl that nobody plays on, on another machine. The
// live server sends it the bowl's tape; it plays the tape into a bowl of its
// own and says how the two compare:
//   GET /rax/shadow        what the shadow has come to (JSON; numbers only)
//   WS  /rax/shadow/tape   the tape in, from the addresses in SHADOW_FROM
//                          (as a satellite takes its home's link: by address)
//   node rax/shadow-box.mjs      SHADOW_PORT (8787), SHADOW_FROM=ip,ip
// It holds nothing a player can reach and decides nothing: stopping it changes nothing for anyone.
import { createServer } from 'node:http';
import { arch, cpus } from 'node:os';
import { pathToFileURL } from 'node:url';
import { WebSocketServer } from 'ws';
import { Match } from './match.mjs';
import { Shadow } from './tape.mjs';

export function createShadowBox({ from = [] } = {}) {
  let shadow = null, born = null, have = 0, since = null, linked = 0, lastAt = 0, feedMs = 0, bad = 0, bytes = 0;
  const ipOf = (req) => {
    const peer = (req.socket?.remoteAddress || '').replace(/^::ffff:/, '');
    if (!/^(::1|127\.)/.test(peer)) return peer;
    return String(req.headers['x-forwarded-for'] || '').split(',').pop().trim() || peer;
  };
  const allowed = (req) => { const ip = ipOf(req); return from.length ? from.includes(ip) : /^(::1|127\.)/.test(ip); };
  const report = () => ({
    born, since, linked: linked > 0, have, lastAt, agoMs: lastAt ? Date.now() - lastAt : null, msATick: have ? Math.round((feedMs / have) * 1000) / 1000 : null, tapeMB: Math.round(bytes / 10485.76) / 100, bad,
    box: `${arch()} ${cpus()[0]?.model || ''} node ${process.version}`,
    ...(shadow ? shadow.report() : {}),
  });
  const server = createServer((req, res) => {
    const path = new URL(req.url, 'http://x').pathname;
    if (req.method === 'GET' && path === '/rax/shadow') return res.writeHead(200, { 'Content-Type': 'application/json', 'Cache-Control': 'no-store' }).end(JSON.stringify(report()));
    res.writeHead(404).end();
  });
  const wss = new WebSocketServer({ noServer: true, perMessageDeflate: true, maxPayload: 64 << 20 });
  server.on('upgrade', (req, socket, head) => {
    if (new URL(req.url, 'http://x').pathname !== '/rax/shadow/tape' || !allowed(req)) { socket.destroy(); return; }
    wss.handleUpgrade(req, socket, head, (ws) => {
      linked++;
      ws.send(JSON.stringify({ born, have }));
      ws.on('close', () => { linked--; });
      ws.on('error', () => {});
      ws.on('message', (raw) => {
        const text = String(raw);
        if (text[0] === '{') {
          let said;
          try { said = JSON.parse(text); } catch { return; }
          // A tape from its start is a new bowl here; one that goes on must go on from where this one is.
          if (said.from === 0 && (said.born !== born || have !== 0)) { shadow = new Shadow(new Match()); born = said.born; have = 0; feedMs = bytes = bad = 0; since = Date.now(); }
          else if (said.born !== born || said.from !== have) ws.close(4000, 'not where this shadow is');
          return;
        }
        if (!shadow) return;
        const at = performance.now();
        for (const line of text.split('\n')) {
          try { shadow.feed(line); } catch { bad++; }
          have++;
        }
        feedMs += performance.now() - at; bytes += text.length; lastAt = Date.now();
        ws.send(JSON.stringify({ born, have }));
      });
    });
  });
  server._wss = wss; // (for a test to drop the tape's socket)
  return { server, report, close: () => new Promise((done) => { for (const ws of wss.clients) ws.terminate(); server.close(done); }) };
}

if (import.meta.url === pathToFileURL(process.argv[1] || '').href) {
  const port = Number(process.env.SHADOW_PORT) || 8787, from = (process.env.SHADOW_FROM || '').split(',').map((s) => s.trim()).filter(Boolean);
  createShadowBox({ from }).server.listen(port, '127.0.0.1', () => console.log(`👥 shadow box on 127.0.0.1:${port}, tape from ${from.join(', ') || 'this machine only'}`));
}
