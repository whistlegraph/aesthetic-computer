// Server only. Lith and its Rax process share a key. Derive a separate key
// for short-lived, anonymous checkout tickets. Never put one in a snapshot.
import { GIB_ROOM } from './partitions.mjs';
import { product, orderable, validSize } from './gib-t-product.mjs';
import { createHmac, randomBytes, timingSafeEqual } from 'node:crypto';

export function gibTKey(env = process.env) {
  return env.RAX_GIB_T_SECRET || (env.RAX_BUILDER_TOKEN &&
    createHmac('sha256', env.RAX_BUILDER_TOKEN).update('rax/gib-t/v1').digest());
}

const sign = (key, body) => createHmac('sha256', key).update(body).digest('hex');

export function issueGibT(member, player, key, now = Date.now(), color = 'black') {
  if (typeof color !== 'string' || !orderable(product(color))) return null;
  // A tee prints no fall, so it can be bought after walking in by address.
  const { tee } = product(color);
  if (!key || !Number.isSafeInteger(player?.life)) return null;
  const entry = player.alive ? member.gibVisit || (tee ? {} : null) : player.midlife;
  if (player.alive) {
    if (member.room?.key !== GIB_ROOM || !tee && (entry?.life !== player.life ||
        entry.shopper !== member.room.match?.seats[member.seat] || entry.shopper?.player !== player)) return null;
  } else if (entry?.phase !== 'hall' || !(player.drowned || entry.kind === 'air')) return null;
  // The name and palette can arrive after the photo. A changed print
  // needs a fresh grant. Only the random ID goes into the ticket or QR.
  const visit = JSON.stringify([member.room?.key,member.seat,player.life,entry.kind,entry.tick,
    member.handle,member.colors]);
  if (member.gibT?.visit !== visit) {
    member.gibT = { visit, ids:new Map() };
  }
  // A preview shared before changing items must still refer to its own item.
  const ids = member.gibT.ids;
  if (!ids.has(color)) ids.set(color,randomBytes(20).toString('hex'));
  const body = ids.get(color) + '.' + (now + 10*60_000) + (color==='black'?'':'.'+color);
  return body + '.' + sign(key, body);
}

export function gibTicket(ticket, key, now = Date.now()) {
  if (!key || typeof ticket !== 'string') return null;
  const match = /^([a-f0-9]{40})\.(\d{13})(?:\.([a-z]{1,12}))?\.([a-f0-9]{64})$/.exec(ticket);
  if (!match) return null;
  const [,grant,until,color='black',mac] = match;
  if (Number(until)<=now || !orderable(product(color)) ||
      !timingSafeEqual(Buffer.from(mac),Buffer.from(sign(key,ticket.slice(0,-65))))) return null;
  return { grant, color };
}

export function readGibT(ticket, key, now) {
  return gibTicket(ticket,key,now)?.grant ?? null;
}

// A phone may choose a size for the saved picture. It never receives the
// upload ticket. The prefix keeps a QR grant out of the game's upload path.
export const phoneSeconds = 600;
export function issueGibPhone(grant, key, now = Date.now()) {
  const body = Buffer.alloc(24);
  body.write(grant,0,20,'hex');
  body.writeUInt32BE(Math.floor(now/1000) + phoneSeconds,20);
  const tag = createHmac('sha256',key).update('gib-t:phone:').update(body).digest().subarray(0,16);
  return Buffer.concat([body,tag]).toString('base64url');
}

export function readGibPhone(token, key, now = Date.now()) {
  if (!key || typeof token !== 'string' || !/^[\w-]{54}$/.test(token)) return null;
  const bytes = Buffer.from(token,'base64url');
  if (bytes.toString('base64url') !== token || bytes.readUInt32BE(20)*1000 <= now) return null;
  const tag = createHmac('sha256',key).update('gib-t:phone:').update(bytes.subarray(0,24)).digest().subarray(0,16);
  return timingSafeEqual(tag,bytes.subarray(24)) ? bytes.toString('hex',0,20) : null;
}

// Relay only a signed PNG to Lith on this host. Accept a catalog size for
// direct checkout, or an unsized phone preview. Never relay cookies or URLs.
export async function phoneProof(req, res, key, post = fetch, size) {
  const reply = (status, value = {}) => {
    res.writeHead(status, { 'Content-Type':'application/json', 'Cache-Control':'private, no-store' });
    res.end(JSON.stringify(value));
  };
  const authorization = req.headers.authorization;
  const ticket = gibTicket(/^Bearer (\S+)$/.exec(authorization)?.[1], key);
  if (!ticket) { req.resume(); return reply(403); }
  const {grant,color}=ticket;
  if (size!==undefined && !validSize(product(color),size)) { req.resume(); return reply(400); }
  const limit = 12 * 1024 * 1024;
  const length = Number(req.headers['content-length']);
  if (req.headers['content-type'] !== 'image/png' || !Number.isSafeInteger(length) || length < 33 || length > limit) {
    req.resume();
    return reply(length > limit ? 413 : 400);
  }
  const controller = new AbortController();
  const cancel = () => controller.abort();
  res.once('close', cancel);
  try {
    const upstream = await post('http://127.0.0.1:8888/api/gib-t/'+(size ?? 'phone'), {
      method:'POST', redirect:'error', body:req, duplex:'half',
      headers:{ authorization, 'Content-Type':'image/png', 'Content-Length':String(length) },
      signal:AbortSignal.any([controller.signal, AbortSignal.timeout(20000)]),
    });
    const result = await upstream.json();
    if (!upstream.ok) return reply(upstream.status);
    if (size) {
      if (result.url!=='https://aesthetic.computer/api/gib-t/pay/'+grant+'/'+size) return reply(502);
      return reply(200,{url:result.url});
    }
    const token = /^https:\/\/aesthetic\.computer\/api\/gib-t\/choose\/([\w-]{54})$/.exec(result.url)?.[1];
    if (readGibPhone(token,key) !== grant) return reply(502);
    reply(200, { url:result.url, expiresIn:result.expiresIn });
  } catch {
    if (!res.destroyed) reply(502);
  } finally { res.off('close', cancel); }
}
