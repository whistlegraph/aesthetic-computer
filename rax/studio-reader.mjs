import { randomBytes, verify } from 'node:crypto';
import { viewerName } from './tiktok-chat.mjs';

const platforms = new Map([['tiktok', 'TikTok'], ['youtube', 'YouTube'], ['twitch', 'Twitch']]);

// A reader authenticates separately from the physical eye. It can never
// move the camera, claim a seat, issue commands, or speak as an AC user.
export function studioReader({room, ws, keys, send, speak, cleanChat, fresh, now = Date.now}) {
  let challenge = randomBytes(24).toString('hex'), verified = false, next = 0;
  const connected = () => room.sessions.has(ws) && room.clients.get(ws) === -1 && ws.readyState === 1;
  const current = (eye, source) => verified && connected() && room.studioReader === ws &&
    eye && room.tvEye?.ws === eye && eye.readyState === 1 &&
    now() - room.tvEye.at < 1200 && room.tvEye.platforms.includes(source);
  function prove(proof) {
    if (!challenge || !connected()) return;
    const nonce = challenge;
    challenge = null;
    if (typeof proof !== 'string' || proof.length !== 88) return;
    const signature = Buffer.from(proof, 'base64');
    if (!keys.some(k => verify(null, Buffer.from('rax:studio-chat:' + nonce), k, signature))) return;
    if (room.studioReader && room.studioReader.readyState === 1) return;
    room.studioReader = ws;
    verified = true;
    ws.once('close', () => { if (room.studioReader === ws) delete room.studioReader; });
    send(ws, { type:'studio-ready' });
  }
  async function comment(data) {
    const source = data.source, name = platforms.get(source);
    const eye = room.tvEye?.ws;
    if (!name || !current(eye, source) || now() < next ||
        typeof data.user !== 'string' || typeof data.text !== 'string' ||
        data.user.length > 128 || data.text.length > 280) return;
    const user = viewerName(data.user);
    const text = Array.from(data.text.normalize('NFKC').replace(/[\p{C}\s]+/gu, ' ').trim()).slice(0,140).join('');
    if (!user || !text || (data.join && (source !== 'tiktok' || text !== '+1 👋'))) return;
    next = now() + 700;
    const clean = await cleanChat();
    if (!current(eye, source) || !fresh(source + ':' + user, text, now())) return;
    const message = { type:'said', source, studio:true, seat:-1, name:name + ' @' + clean(user), text:clean(text) };
    // Use Rax's local stock voice with the same audience as the text.
    // The reader can never nominate its own audio, player ID or role.
    if (speak(room, message, () => current(eye, source))) send(ws, {type:'studio-receipt',source});
  }
  return { challenge, prove, comment };
}
