// Run against the real Rax page. Delay ordered movement in both directions and
// drop/reorder data channel packets, then cut the data channel while walking.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium, webkit } from 'playwright';
import { createRaxServer } from '../server.mjs';
const app = createRaxServer({ guests: true, movementRTC: true, listHandles: async () => [] });
await app.ready;
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
const delayMs = Number(process.env.RAX_TEST_ONE_WAY_MS || 150);
// Use the same Linux graphics path as the arcade. A software-rendered
// first frame can otherwise consume the entire first 1.5 s walk.
const browser = process.env.RAX_TEST_WEBKIT ? await webkit.launch() : await chromium.launch({
  channel: 'chrome', headless: true,
  args: process.platform === 'linux' ? ['--enable-gpu', '--use-angle=gl', '--disable-background-timer-throttling'] : [],
});
try {
  const page = await browser.newPage({ viewport: { width: 540, height: 320 } });
  page.on('pageerror', error => console.error(error.message));
  await page.addInitScript(delayMs => {
    window.RTCPeerConnection = class extends RTCPeerConnection {
      constructor(...args) { super(...args); window.testPeer = this; }
    };
    const send = WebSocket.prototype.send;
    WebSocket.prototype.send = function (text) {
      // Keep the primary-only control isolated after RTC closes. The
      // independent socket has its own run in movement-backup-browser.mjs.
      if (typeof text === 'string' && text.startsWith('{"type":"movement-backup"')) return;
      if (typeof text !== 'string' || !text.includes('"type":"input"')) return send.call(this, text);
      setTimeout(() => { if (this.readyState === 1) send.call(this, text); }, delayMs);
    };
    let n = 0;
    const fast = RTCDataChannel.prototype.send;
    RTCDataChannel.prototype.send = function (data) {
      if (window.dropMovement || ++n % 7 === 0) return;
      if (n % 5 === 0) return void setTimeout(() => { if (this.readyState === 'open') fast.call(this, data); }, 60);
      fast.call(this, data);
    };
  }, delayMs);
  await page.goto(`http://127.0.0.1:${app.server.address().port}/?debug`, { waitUntil: 'domcontentloaded' });
  await page.waitForFunction(() => window.raxMovement?.().open && window.raxDebug?.().player, null, {timeout:20000});
  const room = [...app.rooms.values()][0], [socket, seat] = [...room.clients][0];
  // The open event can precede the first nominated pair in getStats().
  const protocol = await (await page.waitForFunction(async () => {
    const stats = await testPeer.getStats();
    const pair = [...stats.values()].find(s => s.type === 'candidate-pair' && s.state === 'succeeded' && s.nominated);
    return stats.get(pair?.localCandidateId)?.protocol;
  }, null, {timeout:5000})).jsonValue();
  assert.equal(protocol, 'udp');
  let orderedSeq = room.match.seats[seat].queue.at(-1)?.seq ?? room.match.seats[seat].ack;
  socket.on('message', raw => {
    const packet = JSON.parse(raw);
    if (packet.type === 'input') orderedSeq = Math.max(orderedSeq, packet.commands.at(-1).seq);
  });
  let withholdSnapshots = false;
  const originalSend = socket.send.bind(socket);
  socket.send = function (text, ...args) {
    if (!text.startsWith('{"type":"snapshot"')) return originalSend(text, ...args);
    if (withholdSnapshots) return;
    setTimeout(() => { if (socket.readyState === 1) originalSend(text, ...args); }, delayMs);
  };
  const walk = async (seconds = 1.5) => {
    const start = room.match.seats[seat].ack;
    const stats = await page.evaluate(async seconds => {
      const samples = [];
      const timer = setInterval(() => samples.push(raxDebug().pending), 20);
      try { await rax.move({ fwd: 1, seconds }); }
      finally { clearInterval(timer); }
      samples.sort((a,b)=>a-b);
      return { pendingMedian: samples[samples.length>>1], pendingMax: samples.at(-1), ...raxMovement() };
    }, seconds);
    assert.ok(room.match.seats[seat].ack > start + 30);
    return stats;
  };
  let maxLead = 0;
  const observe = setInterval(() => { maxLead = Math.max(maxLead, room.match.seats[seat].ack - orderedSeq); }, 5);
  let dual;
  try { dual = await walk(); } finally { clearInterval(observe); }
  assert.ok(maxLead > 0, 'a datagram advanced the server before the ordered copy arrived');
  assert.ok(dual.sent);
  if (delayMs >= 60) assert.ok(dual.received);
  withholdSnapshots = true;
  let stalled;
  try { stalled = await walk(5); } finally { withholdSnapshots = false; }
  assert.ok(stalled.received > dual.received && stalled.pendingMax < 60, 'local authority survived a five-second snapshot stall');
  // A blackholed path can still look open. Both reliable copies must keep flowing.
  const peer = socket.movementPeer, sendCorrection = peer.send;
  peer.send = () => {};
  await page.evaluate(() => { window.dropMovement = true; });
  const silent = await walk();
  assert.ok(silent.open && socket.readyState === 1);
  peer.send = sendCorrection;
  peer.close();
  await page.waitForFunction(() => !raxMovement().open);
  const afterClose = await page.evaluate(() => raxMovement().received);
  const ordered = await walk();
  assert.equal(ordered.received, afterClose);
  assert.equal(ordered.backup, false);
  assert.equal(ordered.backupSent, 0);
  assert.equal(ordered.backupReceived, 0);
  if (delayMs >= 60) assert.ok(dual.pendingMedian < ordered.pendingMedian, JSON.stringify({dual,ordered}));
  await page.evaluate(() => { window.dropMovement = false; });
  await page.waitForFunction(() => raxMovement().open && raxMovement().rtcOpens >= 2, null, {timeout:20000});
  const recovered = await walk();
  assert.ok(recovered.sent > ordered.sent);
  assert.equal(socket.readyState, WebSocket.OPEN);
  assert.equal(recovered.rtcAttempts, 2);
  console.log(JSON.stringify({protocol, delayMs, maxLead, dual, stalled, silent, ordered, recovered}));
  await page.close();
} finally {
  await browser.close();
  await app.close();
}
