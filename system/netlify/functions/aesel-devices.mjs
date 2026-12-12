// Enrolls the machines that may release as @jeffrey, and the passkeys that
// approve them. The arithmetic is in backend/aesel-device.mjs; who may do what:
//
//   ask to enroll this machine      signed-in maintainer
//   approve a waiting machine       a passkey (no sign-in: the passkey is the proof),
//                                   or an enrolled machine, or lith itself
//                                   (backend/aesel-device-cli.mjs)
//   add a passkey                   a one-time ticket, minted by an enrolled
//                                   machine or on lith
//   list, revoke                    signed-in maintainer (revoking only ever
//                                   takes power away)
import { authorize, hasAdmin } from '../../backend/authorization.mjs';
import { connect } from '../../backend/database.mjs';
import { respond } from '../../backend/http.mjs';
import { PENDING_MS, RP_ID, deviceId, hashTicket, randomCode, readRegistration, refuse, verifyAssertion, verifyEnvelope } from '../../backend/aesel-device.mjs';

const reply = (status, value) => respond(status, value, { 'Cache-Control': 'no-store' });
const PAGE = 'https://aesthetic.computer/aesel/key.html';
const label = (text, fallback) => (typeof text === 'string' && text.trim() ? text.trim().replace(/[^\w @.:()-]/g, '').slice(0, 60) : fallback);
const isCode = (text) => typeof text === 'string' && /^[A-Za-z0-9_-]{22,64}$/.test(text);

export function collections(db) {
  return { devices: db.collection('aesel-devices'), passkeys: db.collection('aesel-passkeys'), nonces: db.collection('aesel-device-nonces'), tickets: db.collection('aesel-key-tickets') };
}
export async function ensureIndexes({ devices, nonces, tickets }) {
  await Promise.all([
    devices.createIndex({ code: 1 }, { unique: true, partialFilterExpression: { code: { $type: 'string' } } }),
    nonces.createIndex({ at: 1 }, { expireAfterSeconds: 900 }),
    tickets.createIndex({ expiresAt: 1 }, { expireAfterSeconds: 0 }),
  ]);
}
// One insert both records a nonce and reports whether it was new.
export const nonceSeen = (nonces, now = () => new Date()) => async (key) => {
  try { await nonces.insertOne({ _id: key, at: now() }); return true; } catch (error) { if (error.code === 11000) return false; throw error; }
};
export async function signedPayload({ body, purpose, user, store, now = Date.now() }) {
  const record = /^[a-f0-9]{64}$/.test(body?.device?.id || '') ? await store.devices.findOne({ _id: body.device.id }) : null;
  const payload = await verifyEnvelope({ body, purpose, sub: user.sub, record, seen: nonceSeen(store.nonces), now });
  await store.devices.updateOne({ _id: record._id }, { $set: { lastUsedAt: new Date(now) } });
  return { payload, device: record };
}

const enroll = (devices, code, by, now) => devices.findOneAndUpdate(
  { code, state: 'pending', expiresAt: { $gt: now } },
  { $set: { state: 'enrolled', enrolledAt: now, approvedBy: by }, $unset: { code: '', challenge: '', expiresAt: '' } },
  { returnDocument: 'after' });

export function createHandler({ authorize: auth = authorize, hasAdmin: admin = hasAdmin, open = connect, now = () => new Date() } = {}) {
  return async function handler(event) {
    let database;
    try {
      if (!['GET', 'POST'].includes(event.httpMethod)) return reply(405, { error: 'GET or POST required.' });
      const query = event.queryStringParameters || {};
      let body = {};
      if (event.httpMethod === 'POST') {
        if (typeof event.body !== 'string' || event.body.length > 64 * 1024) return reply(413, { error: 'Request too large.' });
        try { body = JSON.parse(event.body); } catch { return reply(400, { error: 'Invalid JSON.' }); }
        if (!body || typeof body !== 'object' || Array.isArray(body)) return reply(400, { error: 'Invalid request.' });
      }
      database = await open();
      const store = collections(database.db);
      const at = now();
      const maintainer = async () => {
        const user = await auth(event.headers || {});
        if (!user?.sub) throw refuse(401, 'AC sign-in required.');
        if (!(await admin(user))) throw refuse(403, 'Requires verified @jeffrey maintainer identity.');
        return user;
      };
      const waiting = async (code) => {
        if (!isCode(code)) throw refuse(400, 'Invalid code.');
        const record = await store.devices.findOne({ code, state: 'pending', expiresAt: { $gt: at } });
        if (!record) throw refuse(404, 'Nothing is waiting under this code. Ask the machine again: aesel device');
        return record;
      };

      // ── the approval page, no sign-in ──
      if (event.httpMethod === 'GET' && query.code !== undefined) {
        const record = await waiting(query.code);
        const challenge = randomCode(32);
        await store.devices.updateOne({ _id: record._id }, { $set: { challenge } });
        const keys = await store.passkeys.find({ owner: record.owner }, { projection: { _id: 1 } }).toArray();
        return reply(200, { label: record.label, id: record._id.slice(0, 12), challenge, rpId: RP_ID, passkeys: keys.map((key) => key._id) });
      }
      if (event.httpMethod === 'GET' && query.ticket !== undefined) {
        if (!isCode(query.ticket)) return reply(400, { error: 'Invalid ticket.' });
        const challenge = randomCode(32);
        const ticket = await store.tickets.findOneAndUpdate({ _id: hashTicket(query.ticket), expiresAt: { $gt: at } }, { $set: { challenge } }, { returnDocument: 'after' });
        if (!ticket) return reply(404, { error: 'This passkey ticket was used or has run out.' });
        const keys = await store.passkeys.find({ owner: ticket.owner }, { projection: { _id: 1 } }).toArray();
        return reply(200, { challenge, rpId: RP_ID, user: { id: hashTicket(ticket.owner).slice(0, 32), name: '@jeffrey' }, exclude: keys.map((key) => key._id) });
      }
      if (body.action === 'approve') {
        const record = await waiting(body.code);
        if (!record.challenge) return reply(409, { error: 'Open the approval page again.' });
        const passkey = typeof body.assertion?.id === 'string' ? await store.passkeys.findOne({ _id: body.assertion.id, owner: record.owner }) : null;
        const counter = verifyAssertion({ assertion: body.assertion, challenge: record.challenge, passkey });
        await store.passkeys.updateOne({ _id: passkey._id }, { $set: { counter, lastUsedAt: at } });
        const done = await enroll(store.devices, body.code, 'passkey:' + passkey._id.slice(0, 12), at);
        if (!done) return reply(409, { error: 'This request was already answered.' });
        return reply(200, { enrolled: done.label });
      }
      if (body.action === 'register') {
        if (!isCode(body.ticket)) return reply(400, { error: 'Invalid ticket.' });
        const ticket = await store.tickets.findOne({ _id: hashTicket(body.ticket), expiresAt: { $gt: at } });
        if (!ticket?.challenge) return reply(404, { error: 'This passkey ticket was used or has run out.' });
        const passkey = readRegistration({ credential: body.credential, challenge: ticket.challenge });
        // The ticket is spent before the key is kept, so it cannot register two.
        if (!(await store.tickets.deleteOne({ _id: ticket._id })).deletedCount) return reply(409, { error: 'This passkey ticket was already used.' });
        await store.passkeys.insertOne({ ...passkey, owner: ticket.owner, label: label(body.label, 'passkey'), createdAt: at });
        return reply(201, { passkey: passkey._id.slice(0, 12) });
      }

      // ── everything else is the signed-in maintainer ──
      const user = await maintainer();
      if (event.httpMethod === 'GET') {
        const [devices, passkeys] = await Promise.all([
          store.devices.find({ owner: user.sub, state: { $ne: 'pending' } }, { projection: { publicKey: 0, code: 0, challenge: 0 } }).toArray(),
          store.passkeys.find({ owner: user.sub }, { projection: { publicKey: 0 } }).toArray(),
        ]);
        return reply(200, { devices, passkeys });
      }
      if (body.action === 'request') {
        const id = deviceId(body.publicKey);
        await ensureIndexes(store);
        const saved = await store.devices.findOne({ _id: id });
        if (saved && saved.owner !== user.sub) return reply(409, { error: 'This key belongs to another account.' });
        if (saved?.state === 'enrolled') return reply(200, { id, state: 'enrolled' });
        if (saved?.state === 'revoked') return reply(403, { error: 'This device key was revoked. Remove it (aesel device forget) and enroll a new one.' });
        const code = randomCode(16), expiresAt = new Date(at.getTime() + PENDING_MS);
        await store.devices.updateOne({ _id: id }, { $set: { owner: user.sub, publicKey: body.publicKey, label: label(body.label, 'machine'), state: 'pending', code, expiresAt, requestedAt: at }, $unset: { challenge: '' } }, { upsert: true });
        return reply(201, { id, state: 'pending', code, url: `${PAGE}#approve=${code}`, expiresAt });
      }
      if (body.action === 'status') {
        const record = /^[a-f0-9]{64}$/.test(body.id || '') ? await store.devices.findOne({ _id: body.id, owner: user.sub }, { projection: { state: 1, expiresAt: 1 } }) : null;
        if (!record) return reply(404, { error: 'Unknown device.' });
        return reply(200, { state: record.state === 'pending' && record.expiresAt <= at ? 'expired' : record.state });
      }
      if (body.action === 'revoke') {
        if (typeof body.id !== 'string' || !/^[A-Za-z0-9_-]{8,1400}$/.test(body.id)) return reply(400, { error: 'Name the device or passkey to revoke.' });
        const prefix = { $regex: '^' + body.id.replace(/[^A-Za-z0-9_-]/g, '') };
        const devices = await store.devices.find({ owner: user.sub, _id: prefix }, { projection: { _id: 1 } }).toArray();
        const passkeys = await store.passkeys.find({ owner: user.sub, _id: prefix }, { projection: { _id: 1 } }).toArray();
        if (devices.length + passkeys.length !== 1) return reply(404, { error: devices.length + passkeys.length ? 'That id matches more than one. Give more of it.' : 'No device or passkey has that id.' });
        if (devices.length) await store.devices.updateOne({ _id: devices[0]._id }, { $set: { state: 'revoked', revokedAt: at }, $unset: { code: '', challenge: '' } });
        else await store.passkeys.deleteOne({ _id: passkeys[0]._id });
        return reply(200, { revoked: (devices[0] || passkeys[0])._id.slice(0, 12) });
      }
      if (body.action === 'approve-by-device') {
        const { payload, device } = await signedPayload({ body, purpose: 'aesel-devices', user, store, now: at.getTime() });
        if (payload.action !== 'approve') return reply(400, { error: 'Invalid request.' });
        await waiting(payload.code);
        const done = await enroll(store.devices, payload.code, 'device:' + device._id.slice(0, 12), at);
        if (!done) return reply(409, { error: 'This request was already answered.' });
        return reply(200, { enrolled: done.label });
      }
      if (body.action === 'ticket') {
        const { payload } = await signedPayload({ body, purpose: 'aesel-devices', user, store, now: at.getTime() });
        if (payload.action !== 'ticket') return reply(400, { error: 'Invalid request.' });
        await ensureIndexes(store);
        const ticket = randomCode(24);
        await store.tickets.insertOne({ _id: hashTicket(ticket), owner: user.sub, expiresAt: new Date(at.getTime() + PENDING_MS) });
        return reply(201, { url: `${PAGE}#passkey=${ticket}` });
      }
      return reply(400, { error: 'Unknown request.' });
    } catch (error) {
      return reply(error.status || 503, { error: error.status ? error.message : 'Device service is unavailable. Try again.' });
    } finally { await database?.disconnect?.(); }
  };
}

export const handler = createHandler();
