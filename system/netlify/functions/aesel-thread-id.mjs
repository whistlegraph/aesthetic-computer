// The short code is public identity only. Claiming it conveys no transcript access.
import { randomBytes } from 'node:crypto';
import { authorize } from '../../backend/authorization.mjs';
import { connect } from '../../backend/database.mjs';
import { respond } from '../../backend/http.mjs';

const consonants = 'bdfgklmnprstvz', vowels = 'aeiou';
const uuid = /^[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$/;
const pronounceable = /^[bdfgklmnprstvz](?:[aeiou][bdfgklmnprstvz]){1,4}[aeiou]?$/;
const reply = (code, body) => respond(code, body, {'Cache-Control':'no-store'});

export async function handler(event) {
  const user = await authorize(event.headers || {});
  if (!user?.sub) return reply(401, {error:'Sign in to Aesthetic Computer.'});
  const db = await connect();
  try {
    const records = db.db.collection('aesel-thread-ids');
    if (event.httpMethod === 'GET') {
      const code = event.queryStringParameters?.code;
      if (typeof code !== 'string' || !pronounceable.test(code)) return reply(400,{error:'Invalid thread code.'});
      const row = await records.findOne({code}, {projection:{_id:1}});
      return row ? reply(200,{code, sessionId:row._id}) : reply(404,{error:'Unknown thread.'});
    }
    if (event.httpMethod !== 'POST') return reply(405,{error:'POST or GET required.'});
    let args;
    try { args=JSON.parse(event.body); } catch { return reply(400,{error:'Invalid JSON.'}); }
    if (typeof args?.sessionId !== 'string' || typeof args?.name !== 'string' || !uuid.test(args.sessionId) || !pronounceable.test(args?.name)) return reply(400,{error:'Invalid session or egg name.'});
    await records.createIndex({code:1},{unique:true});
    let code = args.name;
    for (let attempt=0; attempt<12; attempt++) {
      const saved = await records.findOne({_id:args.sessionId});
      if (saved) return saved.owner === user.sub ? reply(200,{code:saved.code}) : reply(409,{error:'Session already registered.'});
      try {
        await records.insertOne({_id:args.sessionId,owner:user.sub,code});
        return reply(201,{code});
      } catch (error) { if (error.code !== 11000) throw error; }
      const bytes=randomBytes(6);
      code=Array.from(bytes,(b,i)=>i%2?vowels[b%vowels.length]:consonants[b%consonants.length]).join('');
    }
    return reply(503,{error:'Please retry thread registration.'});
  } finally { await db.disconnect(); }
}
