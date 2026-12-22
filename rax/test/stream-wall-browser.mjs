// A signed-out FF1 on its title and in attract mode shows the room's chat,
// the show's public comments and each live service's audience, silently.
import assert from 'node:assert/strict';
import { generateKeyPairSync, sign } from 'node:crypto';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright-core';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { originQuery } from '../spectator-state.mjs';
import { packPose } from '../facecam-live.mjs';
import { previewPose } from '../facecam-pose.mjs';

const { publicKey, privateKey } = generateKeyPairSync('ed25519');
const prove = (domain, nonce) => sign(null, Buffer.from('rax:' + domain + ':' + nonce), privateKey).toString('base64');
const app = createRaxServer({ cameraKeys:[publicKey], guests:false, guestPlay:true, oneRoom:true, listHandles:async()=>[],
  verifyIdentity:async token=>({handle:token,sub:'test:'+token}), resolveHandleColors:async()=>null,
  readComment:null, sayFetch:async()=>{ throw Error('No voice in this test'); } });
const shots = process.env.WALL_PREVIEW, errors = [], frames = [], sockets = [];
let browser, station, tick, puppetTimer;
async function until(check, ms = 30000) {
  for (const end = Date.now() + ms; Date.now() < end; await delay(50)) if (await check()) return;
  assert.fail('Timed out: ' + check);
}
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const host = '127.0.0.1:' + app.server.address().port;
  async function connect(query) {
    const ws = new WebSocket('ws://' + host + '/play?' + query);
    const peer = { ws, send: data => ws.send(JSON.stringify(data)) };
    sockets.push(ws);
    ws.on('message', raw => {
      const m = JSON.parse(raw);
      if (['welcome', 'studio-ready', 'presence'].includes(m.type)) peer[m.type] = m;
      if (m.type === 'studio-receipt') peer.receipts = (peer.receipts || 0) + 1;
    });
    await until(() => peer.welcome);
    return peer;
  }
  browser = await chromium.launch({ channel:process.env.RAX_CHROME_CHANNEL,
    args: process.platform === 'linux' ? ['--disable-webgl'] :
      shots ? ['--enable-unsafe-webgpu','--ignore-gpu-blocklist','--use-angle=metal'] : ['--enable-unsafe-swiftshader'] });
  const page = await browser.newPage({ viewport:{ width:1280, height:720 } });
  page.on('pageerror', e => errors.push(e.message));
  page.on('websocket', socket => socket.on('framereceived', ({ payload }) => {
    if (typeof payload === 'string' && /^\{"type":"(said|voiced|stream-audience)"/.test(payload)) frames.push(JSON.parse(payload));
  }));
  await page.goto('http://' + host + '/?console=ff1&debug&grain=0', { waitUntil:'domcontentloaded' });
  await page.waitForFunction(() => { const d = window.raxDebug?.(); return d?.guestLogin === 'title' && d.guestCodeReady && d.streamWall; },
    null, { timeout:60000 });
  const wallMember = () => [...app.rooms.values()].flatMap(r => [...r.sessions.values()]).find(m => m.streamWall);
  await until(() => wallMember());
  await page.locator('#game').evaluate(el => el.setAttribute('data-inspect-hud', ''));
  const regions = () => page.evaluate(() => document.querySelector('#game').raxStats?.hudRegions?.map(r => r.id) ?? []);

  station = new WebSocket('ws://' + host + '/tv');
  let studio = { tiktok:1234, twitch:56, youtube:0, instagram:17 };
  station.on('message', raw => {
    const m = JSON.parse(raw);
    if (m.type === 'tv-challenge') station.send(JSON.stringify({ type:'tv-auth', proof:prove('tv-control', m.nonce) }));
    else if (m.type === 'tv-presence') station.send(JSON.stringify({ type:'tv-status', phase:'live', chat:'incoming', studio }));
  });
  const key = wallMember().room.key, query = originQuery.replace('room=origin', 'room=' + key);
  const [reader, eye] = await Promise.all([connect(query + '&camera=studio-chat'), connect(query + '&camera=tiktok')]);
  reader.send({ type:'studio-proof', proof:prove('studio-chat', reader.welcome.studioChallenge) });
  await until(() => reader['studio-ready']);
  const pose = { type:'tv-eye', pose:[0, 9, -14, 0, -30], platforms:['tiktok', 'twitch', 'instagram'] };
  eye.send({ ...pose, proof:prove('tiktok', eye.welcome.cameraChallenge) });
  tick = setInterval(() => eye.send(pose), 150);
  // With nobody playing, the stream's comments reach the wall, and only the wall.
  for (const [source, user, text] of [['tiktok', 'luna', 'can you do a kickflip?'], ['twitch', 'fern', 'the bowl looks so good tonight 🌙'],
    ['instagram', 'moss_44', 'hello from Tokyo']]) {
    await delay(760);
    reader.send({ type:'studio-comment', source, user, text });
  }
  await until(() => reader.receipts === 3);
  await until(async () => (await regions()).includes('stream-wall'));
  await until(() => frames.filter(f => f.type === 'said').length === 3 && frames.some(f => f.type === 'stream-audience' && f.studio?.twitch === 56 && f.studio?.instagram === 17));
  assert.ok(frames.some(f => f.type === 'said' && f.source === 'instagram' && f.name === 'Instagram @moss_44'));
  // Any input brings the title back from attract mode. The wall stays.
  const title = async name => {
    await page.evaluate(() => dispatchEvent(new Event('focus')));
    await page.waitForFunction(() => !window.raxDebug?.().attract && window.raxDebug().guestLogin === 'title' && window.raxDebug().streamWall);
    await page.waitForTimeout(1500);
    assert.ok((await regions()).includes('stream-wall'));
    if (shots) await page.screenshot({ path:shots + name });
  };
  await title('-title-empty.png');
  assert.ok((await regions()).includes('guest-live'));
  assert.ok(!(await regions()).includes('attract-ping'));
  assert.match(await page.locator('#game').getAttribute('aria-label'),/YouTube 0 viewers, Instagram 17 viewers/);
  // A player's room chat joins them. The title moves to the corner to follow the player.
  const player = await connect(query.replace('&watch=1', '') + '&account=1');
  player.send({ type:'account', accessToken:'sue' });
  await until(() => player.presence?.self?.seat >= 0);
  const share = pose => player.send({type:'facecam-pose',in:key,pose});
  puppetTimer = setInterval(() => share(packPose(previewPose(performance.now()))),100);
  await until(async () => (await regions()).includes('facecam'));
  assert.ok(await page.locator('#facecam-switch').isHidden());
  player.send({ type:'say', text:'welcome in, chat!' });
  await delay(760);
  reader.send({ type:'studio-comment', source:'twitch', user:'bird', text:'try the blue ramp' });
  await until(() => reader.receipts === 4 && frames.filter(f => f.type === 'said').length === 5);
  // Text only: the wall never fetches or plays a comment's voice.
  assert.ok(frames.every(f => f.type !== 'voiced' && !(f.studio && (f.lineId || f.voiceId))));
  await title('-title.png');
  assert.ok((await regions()).includes('facecam'));
  await page.waitForFunction(() => window.raxDebug?.().attract && window.raxDebug().streamWall, null, { timeout:60000 });
  await page.waitForTimeout(2500);
  assert.ok((await regions()).includes('stream-wall'));
  assert.ok((await regions()).includes('facecam'));
  const ping = await page.locator('#game').evaluate(el=>{
    const {hudRegions,grid} = el.raxStats;
    const at = hudRegions.find(r=>r.id==='attract-ping');
    return at && {right:at.x>grid.width*.7, top:at.y<grid.height*.15};
  });
  assert.deepEqual(ping,{right:true,top:true});
  assert.ok((await regions()).includes('guest-live'));
  if (shots) await page.screenshot({ path:shots + '-attract.png' });
  clearInterval(puppetTimer);
  share(null);
  await until(async () => !(await regions()).includes('facecam'));
  // Counts end with the station. The public camera's services stay, without numbers.
  station.close();
  await until(() => frames.at(-1)?.type === 'stream-audience' && frames.at(-1).studio === null);
  clearInterval(tick);
  eye.ws.close();
  await delay(1500);
  assert.ok((await regions()).includes('stream-wall'));
  assert.deepEqual(errors, []);
  console.log('The TV wall showed room and stream chat with counts on the title and in attract mode.');
} finally {
  clearInterval(puppetTimer);
  clearInterval(tick);
  station?.terminate();
  for (const ws of sockets) ws.terminate();
  await browser?.close();
  await app.close();
  if (errors.length) console.error(errors.slice(0, 3));
}
