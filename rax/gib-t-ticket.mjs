// Server only. Lith and its Rax process share a key. Derive a separate key
// for short-lived, anonymous checkout tickets. Never put one in a snapshot.
import { createHmac, randomBytes, timingSafeEqual } from 'node:crypto';

export function gibTKey(env = process.env) {
  return env.RAX_GIB_T_SECRET || (env.RAX_BUILDER_TOKEN &&
    createHmac('sha256', env.RAX_BUILDER_TOKEN).update('rax/gib-t/v1').digest());
}

const sign = (key, body) => createHmac('sha256', key).update(body).digest('hex');

export function issueGibT(member, player, key, now = Date.now()) {
  if (!key || player?.midlife?.phase !== 'hall' || player.alive ||
      !(player.drowned || player.midlife.kind === 'air') || !Number.isSafeInteger(player.life)) return null;
  const visit = JSON.stringify([member.room?.key,member.seat,player.life,player.midlife.kind,player.midlife.tick]);
  if (member.gibT?.visit !== visit) {
    member.gibT = { visit, id:randomBytes(20).toString('hex') };
  }
  const body = member.gibT.id + '.' + (now + 10*60_000);
  return body + '.' + sign(key, body);
}

export function readGibT(ticket, key, now = Date.now()) {
  if (!key || typeof ticket !== 'string' || !/^[a-f0-9]{40}\.\d{13}\.[a-f0-9]{64}$/.test(ticket)) return null;
  const [id, until, mac] = ticket.split('.');
  if (Number(until) <= now || !timingSafeEqual(Buffer.from(mac), Buffer.from(sign(key, id+'.'+until)))) return null;
  return id;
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
