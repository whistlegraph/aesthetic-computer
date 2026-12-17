// Server only. Lith and its Rax process share a key. Derive a separate key
// for short-lived, anonymous checkout tickets. Never put one in a snapshot.
import { createHmac, randomBytes, timingSafeEqual } from 'node:crypto';

export function gibTKey(env = process.env) {
  return env.RAX_GIB_T_SECRET || (env.RAX_BUILDER_TOKEN &&
    createHmac('sha256', env.RAX_BUILDER_TOKEN).update('rax/gib-t/v1').digest());
}

const sign = (key, body) => createHmac('sha256', key).update(body).digest('hex');

export function issueGibT(member, player, key, now = Date.now()) {
  if (!key || player?.midlife?.phase !== 'hall' || !player.drowned || !Number.isSafeInteger(player.life)) return null;
  if (member.gibT?.life !== player.life) {
    member.gibT = { life:player.life, id:randomBytes(20).toString('hex') };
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
