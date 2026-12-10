// A repair terminal owns one private snapshot directory and one live piece socket.
const fs = require('node:fs/promises');
const os = require('node:os');
const path = require('node:path');
const http = require('node:http');
const { spawn } = require('node:child_process');

function pieceAddress(contents) {
  const url = new URL(contents.getURL());
  if (!['https://aesthetic.computer', 'https://laklok.com', 'https://www.laklok.com', 'http://localhost:8888', 'https://localhost:8888'].includes(url.origin)) {
    throw Error('Open an AC piece to start a repair.');
  }
  return url.origin + url.pathname;
}

function sanitized(value) {
  return String(value)
    .replace(/([?&][^=&#\s]+)=([^&#\s]*)/g, '$1=[redacted]')
    .replace(/(bearer\s+|(?:token|password|authorization|cookie)["']?\s*[:=]\s*["']?)[^\s,"'}]+/gi, '$1[redacted]')
    .replace(/\beyJ[\w-]+\.[\w-]+\.[\w-]+/g, '[redacted]');
}

function observeConsole(contents) {
  const entries = [];
  contents.on('did-start-navigation', (_event, _url, _inPlace, main) => {
    if (main) entries.length = 0;
  });
  contents.on('console-message', (event, level, message, line, source) => {
    entries.push({ time: new Date().toISOString(), level: event.level ?? level,
      message: sanitized(event.message ?? message).slice(0, 1500),
      line: event.lineNumber ?? line, source: sanitized(event.sourceId ?? source ?? '').split(/[?#]/)[0].slice(-180) });
    if (entries.length > 60) entries.shift();
  });
  return entries;
}

function pageState() {
  let remainingFields = 64;
  function summarize(value, depth = 0) {
    if (typeof value === 'string') return value.slice(0, 300);
    if (value === null || typeof value !== 'object') return value;
    if (depth === 3) return '[…]';
    const result = Array.isArray(value) ? [] : Object.create(null);
    for (const key of Object.keys(value).slice(0, 16)) {
      if (remainingFields <= 0) break;
      if (/token|password|secret|cookie|authorization/i.test(key)) continue;
      remainingFields--;
      result[key.slice(0, 80)] = summarize(value[key], depth + 1);
    }
    return result;
  }
  return { title: document.title.slice(0, 200), viewport: [innerWidth, innerHeight],
    devicePixelRatio, canvases: Array.from(document.querySelectorAll('canvas')).slice(0, 8)
      .map(canvas => ({ id: canvas.id.slice(0, 80), width: canvas.width, height: canvas.height })),
    ready: !!window.acPieceReady, state: summarize(window.acPieceState ?? null),
    timings: summarize(window.acDiskTimings ?? null) };
}

async function openRepair(contents, entries, point) {
  const address = pieceAddress(contents);
  const roots = [process.env.AC_REPO, path.resolve(__dirname, '..'), path.join(os.homedir(), 'aesthetic-computer'),
    path.join(process.env.XDG_DATA_HOME || path.join(os.homedir(), '.local/share'), 'aesthetic-computer', 'repair-checkout')].filter(Boolean);
  let root;
  for (const candidate of roots) {
    try { await fs.access(path.join(candidate, 'aesel/src/piece-repair.mjs')); root = candidate; break; } catch {}
  }
  if (!root) throw Error('Set AC_REPO to the updated Aesthetic Computer checkout to launch Aesel.');
  const dir = await fs.mkdtemp(path.join(process.env.XDG_RUNTIME_DIR || os.tmpdir(), 'ac-repair-'));
  const socket = path.join(dir, 'piece.sock');
  let expired = false;
  const expire = (event, url, _inPlace, main) => {
    if ((event.isMainFrame ?? main) && (event.url ?? url).split(/[?#]/)[0] !== address) expired = true;
  };
  function pieceAddressSafe() { try { return pieceAddress(contents); } catch { return ''; } }
  function check() {
    if (expired || contents.isDestroyed() || pieceAddressSafe() !== address) throw Error('The selected piece session has ended.');
  }
  async function pixels(hosted = false) {
    check();
    let frame = await contents.capturePage();
    check();
    if (frame.isEmpty()) throw Error('The piece returned an empty frame.');
    const { width, height } = frame.getSize();
    const limit = hosted ? 768 : 1200;
    if (Math.max(width, height) > limit) frame = frame.resize(width >= height ? { width: limit } : { height: limit });
    let png = frame.toPNG();
    while (hosted && png.length > 525000) {
      frame = frame.resize({width: Math.max(1, Math.floor(frame.getSize().width * 0.75))});
      png = frame.toPNG();
    }
    return png;
  }
  async function snapshot() {
    check();
    const page = await contents.executeJavaScript('(' + pageState.toString() + ')()');
    check();
    return { address, guest: contents.id, capturedAt: new Date().toISOString(), point, page, console: entries.slice() };
  }
  const server = http.createServer(async (req, res) => {
    try {
      check();
      if (req.method === 'GET' && req.url === '/frame.png') return res.end(await pixels());
      if (req.method === 'GET' && req.url === '/snapshot') return res.end(JSON.stringify(await snapshot()));
      if (req.method === 'POST' && req.url === '/reload') {
        contents.reload();
        return res.end('reloading');
      }
      const click = req.method === 'POST' && /^\/click\/(\d{1,5})\/(\d{1,5})$/.exec(req.url);
      if (click) {
        const [x, y] = click.slice(1).map(Number);
        const [width, height] = await contents.executeJavaScript('[innerWidth,innerHeight]');
        check();
        if (x >= width || y >= height) throw Error('Click outside the piece.');
        for (const type of ['mouseDown', 'mouseUp']) contents.sendInputEvent({ type, x, y, button: 'left', clickCount: 1 });
        return res.end('ok');
      }
      res.writeHead(404).end();
    } catch (error) { res.writeHead(409).end(error.message); }
  });
  contents.on('did-start-navigation', expire);
  async function close() {
    contents.removeListener('did-start-navigation', expire);
    server.close();
    server.closeAllConnections();
    await fs.rm(dir, { recursive: true, force: true });
  }
  try {
    const [frame, evidence] = await Promise.all([pixels(true), snapshot()]);
    await fs.writeFile(path.join(dir, 'frame.png'), frame);
    await fs.writeFile(path.join(dir, 'snapshot.json'), JSON.stringify(evidence));
    await new Promise((resolve, reject) => server.once('error', reject).listen(socket, resolve));
    const searchPath = [path.join(os.homedir(), '.local/bin'), process.env.PATH].filter(Boolean).join(path.delimiter);
    const child = spawn('gnome-terminal', ['--wait', '--', 'env', 'AESEL_REPAIR_DIR=' + dir, 'PATH=' + searchPath,
      path.join(root, 'aesel/bin/a'), '--pro', '--private', '--backend', 'ac', root], { stdio: 'ignore' });
    await new Promise((resolve, reject) => {
      child.once('error', reject);
      child.once('exit', code => code === 0 ? resolve() : reject(Error('The Aesel terminal exited with status ' + code)));
    });
  } finally { await close(); }
}

module.exports = { observeConsole, openRepair, pieceAddress };
