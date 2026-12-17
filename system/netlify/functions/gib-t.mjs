// Stripe delivers signed completions to /api/mug. This endpoint creates
// sessions and serves expiring artwork, and never initiates fulfillment.
import Stripe from 'stripe';
import { gibTKey, readGibT } from '../../../rax/gib-t-ticket.mjs';
import { gibT } from '../../../rax/gib-t-product.mjs';
import { frames, beginCheckout, sizes, frameId, maxBytes, stripeURL } from '../../backend/gib-t.mjs';

const headers = { 'Cache-Control':'private, no-store', 'X-Content-Type-Options':'nosniff',
  'Referrer-Policy':'no-referrer', 'X-Robots-Tag':'noindex, nofollow' };
function reply(statusCode, value, extra = {}) {
  return { statusCode, headers:{ ...headers, 'Content-Type':'application/json', ...extra },
    body:typeof value === 'string' ? value : JSON.stringify(value) };
}
function finish(paid) {
  const title = paid ? 'Thanks for ordering a Gib T.' : 'Checkout canceled.';
  return reply(200, `<!doctype html><html lang="en"><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1"><title>Gib T · Rax</title>
    <style>body{margin:0;display:grid;min-height:100dvh;place-items:center;background:#061a29;color:#dffff4;font:18px/1.5 ui-monospace,monospace}main{padding:24px;max-width:26em}a{color:#ffe787}</style>
    <main><h1>${title}</h1><p>Close this tab to return to Midlife.</p><a href="https://rax.ac/">Open Rax</a></main></html>`,
    { 'Content-Type':'text/html; charset=utf-8', 'Content-Security-Policy':"default-src 'none'; style-src 'unsafe-inline'; frame-ancestors 'none'; base-uri 'none'" });
}

export function createGibTHandler({ stripe, key, collection = frames, ready = true }) {
  return async event => {
    const { httpMethod:method, path = '' } = event;
    const route = path.replace(/^\/(?:api|\.netlify\/functions)\/gib-t(?=\/|$)/,'');
    const missing = () => reply(404,{ error:'Frame unavailable' });
    try {
      if (method === 'GET' || method === 'HEAD') {
        if (route === '/thanks' || route === '/back') return finish(route === '/thanks');
        if (!route) return reply(ready ? 200 : 503, { available:ready, cents:gibT.cents, sizes });
        const asset = /^\/(frame|preview)\/([0-9a-f]{64})\.png$/.exec(route);
        const pay = /^\/pay\/([0-9a-f]{40})\/([A-Z0-9]{1,3})$/.exec(route);
        if (asset) {
          const [,field,id] = asset;
          const record = await (await collection()).findOne({ _id:id, expiresAt:{ $gt:new Date() } },
            { projection:{ [field]:1 }, promoteBuffers:true });
          if (!record?.[field]) return missing();
          const bytes = record[field];
          return { ...reply(200, Buffer.from(bytes).toString('base64'), { 'Content-Type':'image/png' }),
            isBase64Encoded:true };
        }
        if (pay && sizes.includes(pay[2])) {
          const info = await (await collection()).findOne({ _id:frameId(pay[1]) }, { projection:{ checkout:1 } });
          const bill = info?.checkout?.[pay[2]];
          if (bill?.state || !(bill?.expires > Date.now()) || !stripeURL(bill.url)) return missing();
          return reply(303,'',{ Location:bill.url });
        }
        return missing();
      }
      if (method !== 'POST') return reply(405,{ error:'POST required' });
      if (!ready) return reply(503,{ error:'Gib T checkout is offline.' });
      const grant = readGibT(/^Bearer (\S+)$/.exec(event.headers?.authorization)?.[1], key);
      if (!grant) return reply(403,{ error:'Open the Gib T again in Midlife.' });
      const size = route.slice(1);
      const bytes = event.isBase64Encoded ? Buffer.from(event.body,'base64') : event.rawBody;
      if (!sizes.includes(size) || event.headers?.['content-type'] !== 'image/png' ||
          !Buffer.isBuffer(bytes) || bytes.length > maxBytes) return reply(400,{ error:'Choose a size and a valid frame.' });
      const result = await beginCheckout({ store:await collection(), stripe, grant, size, bytes });
      return reply(result.status || 200,result);
    } catch {
      console.error('Gib T checkout or file unavailable');
      return reply(503,{ error:'Checkout unavailable. Please try again.' });
    }
  };
}

export async function handler(event) {
  const live = process.env.NODE_ENV === 'production' && process.env.CONTEXT !== 'dev';
  const token = live ? process.env.STRIPE_API_PRIV_KEY : process.env.STRIPE_API_TEST_PRIV_KEY;
  const key = gibTKey();
  const ready = !!(key && token && process.env.MONGODB_CONNECTION_STRING && (!live ||
    (process.env.PRINTFUL_API_TOKEN && process.env.STRIPE_ENDPOINT_MUG_SECRET)));
  return createGibTHandler({ stripe:token && new Stripe(token), key, ready })(event);
}
