// 🎙️ The recording of a spoken ask, kept in Spaces (2026-12-14, @jeffrey: "keep audio too", "we should put
// our audio on spaces"). The page records the span from "aesel" to the pause (voice-tape.mjs) and, once the
// room has made the ask, posts it here with a one-time grant the room gave its own socket. It is stored
// private, under the keeper's account in the bucket Menu Band's takes use (USER_SPACE_NAME), and read only
// through a short-lived signed GET handed out with the queue (server.mjs /aesel/queue).
import { createRequire } from 'node:module';
import { randomBytes } from 'node:crypto';

export const MAX_BYTES = 4 * 1024 * 1024; // (a minute of 16 kHz WAV is under 2 MB)
export const GRANT_MS = 2 * 60 * 1000;
export const URL_SECONDS = 600;
export const audioKey = (sub, id) => `${String(sub).replace(/[^\w|.-]/g, '_')}/rax/asks/${id}.wav`;

// Lith's own Spaces credentials, through the AWS SDK lith already installs (system/). Null without them.
export function spacesStore(env = process.env) {
  const accessKeyId = env.ART_KEY || env.DO_SPACES_KEY, secretAccessKey = env.ART_SECRET || env.DO_SPACES_SECRET;
  if (!accessKeyId || !secretAccessKey) return null;
  const Bucket = env.USER_SPACE_NAME || 'user-aesthetic-computer';
  let sdk;
  const load = () => sdk ||= (() => {
    const require = createRequire(new URL('../system/package.json', import.meta.url));
    const s3 = require('@aws-sdk/client-s3'), { getSignedUrl } = require('@aws-sdk/s3-request-presigner');
    const client = new s3.S3Client({
      endpoint: 'https://' + (env.USER_ENDPOINT || 'sfo3.digitaloceanspaces.com'), region: 'us-east-1',
      credentials: { accessKeyId, secretAccessKey }, requestChecksumCalculation: 'WHEN_REQUIRED',
    });
    return { s3, client, getSignedUrl };
  })();
  return {
    async put(Key, Body, ContentType) {
      const { s3, client } = load();
      await client.send(new s3.PutObjectCommand({ Bucket, Key, Body, ContentType, ACL: 'private' }));
    },
    async url(Key, expiresIn = URL_SECONDS) {
      const { s3, client, getSignedUrl } = load();
      return getSignedUrl(client, new s3.GetObjectCommand({ Bucket, Key }), { expiresIn });
    },
    async remove(Key) {
      const { s3, client } = load();
      await client.send(new s3.DeleteObjectCommand({ Bucket, Key }));
    },
  };
}

// A WAV's length in seconds, or null when the bytes are not a plain PCM WAV.
export function wavSeconds(buf) {
  if (buf.length < 44 || buf.toString('ascii', 0, 4) !== 'RIFF' || buf.toString('ascii', 8, 12) !== 'WAVE') return null;
  let rate = 0, frame = 0;
  for (let at = 12; at + 8 <= buf.length;) {
    const id = buf.toString('ascii', at, at + 4), size = buf.readUInt32LE(at + 4);
    if (id === 'fmt ' && size >= 16) {
      if (buf.readUInt16LE(at + 8) !== 1) return null;
      rate = buf.readUInt32LE(at + 12);
      frame = buf.readUInt16LE(at + 10) * buf.readUInt16LE(at + 22) / 8;
    }
    if (id === 'data') return rate && frame ? Math.round(Math.min(size, buf.length - at - 8) / frame / rate * 100) / 100 : null;
    at += 8 + size + (size & 1);
  }
  return null;
}

// One upload a spoken ask, asked for by the socket that said it, within GRANT_MS.
export class AskTapes {
  constructor({ now = Date.now } = {}) { this.now = now; this.grants = new Map(); }
  grant(id, sub) {
    for (const [token, g] of this.grants) if (g.until < this.now()) this.grants.delete(token);
    const token = randomBytes(16).toString('hex');
    this.grants.set(token, { id, sub, until: this.now() + GRANT_MS });
    return token;
  }
  take(token, id) {
    const g = this.grants.get(token);
    if (!g || g.id !== id) return null;
    this.grants.delete(token);
    return g.until >= this.now() ? g : null;
  }
}
