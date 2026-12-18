// Stripe delivers signed completions to /api/mug. This endpoint creates
// sessions and serves expiring artwork, and never initiates fulfillment.
import Stripe from 'stripe';
import { gibTKey, gibTicket, issueGibPhone, readGibPhone, phoneSeconds } from '../../../rax/gib-t-ticket.mjs';
import { gibT, product, validSize, printable, orderable } from '../../../rax/gib-t-product.mjs';
import { frames, printAsset, largeProof, beginCheckout, saveGibFrame, sizes, frameId, maxBytes,
  stripeURL, origin, productFields } from '../../backend/gib-t.mjs';

import { phonePage, shopPage } from '../../backend/gib-t-phone.mjs';

const headers = { 'Cache-Control':'private, no-store', 'X-Content-Type-Options':'nosniff',
  'Referrer-Policy':'no-referrer', 'X-Robots-Tag':'noindex, nofollow' };
function reply(statusCode, value, extra = {}) {
  return { statusCode, headers:{ ...headers, 'Content-Type':'application/json', ...extra },
    body:typeof value === 'string' ? value : JSON.stringify(value) };
}
function finish(paid) {
  const title = paid ? 'Thanks for your order.' : 'Checkout canceled.';
  return reply(200,shopPage(`<h1>${title}</h1><p>You can close this tab.</p><a class="ac-button" href="https://rax.ac/">Open raX</a>`),pageHeaders);
}

const pageHeaders = {
  'Content-Type':'text/html; charset=utf-8',
  'Content-Security-Policy':"default-src 'none'; style-src 'unsafe-inline'; img-src data: https://oven.aesthetic.computer/kidlisp-backdrop.webp https://art.aesthetic.computer/backdrop/; form-action 'self' https://pay.aesthetic.computer https://checkout.stripe.com; frame-ancestors 'none'; base-uri 'none'",
};
function choosePage(status, record, error) {
  return reply(status,phonePage(record,error),pageHeaders);
}

// A scan (including a scanner's link preview) only reads the proof.
// A size and an explicit form POST are required to contact Stripe.
async function onPhone(event, token, { stripe, key, collection, ready }) {
  const grant = readGibPhone(token,key);
  if (!grant) return choosePage(410);
  if (!['GET','HEAD','POST'].includes(event.httpMethod)) return reply(405,{error:'Method unavailable'});
  const store = await collection();
  const saved = await store.findOne({ _id:frameId(grant), expiresAt:{ $gt:new Date() } },
    { projection:{ hash:1, preview:1, checkout:1, ...productFields }, promoteBuffers:true });
  if (!saved?.preview) return choosePage(410);
  const item=product(saved.color ?? 'black');
  if (!orderable(item)) return choosePage(410,saved);
  if (event.httpMethod !== 'POST') return choosePage(200,saved);
  const type = event.headers?.['content-type']?.split(';')[0];
  const body = event.isBase64Encoded ? Buffer.from(event.body,'base64').toString() : String(event.body ?? event.rawBody ?? '');
  const form = new URLSearchParams(body);
  const size = form.get('size');
  if (type !== 'application/x-www-form-urlencoded' || body.length > 64 ||
      form.getAll('size').length !== 1 || !validSize(item,size) || !printable(item,saved)) return choosePage(400,saved,'Invalid selection.');
  if (ready) {
    try {
      const result = await beginCheckout({ store, stripe, grant, size, saved, direct:true });
      if (stripeURL(result.url)) return reply(303,'',{ Location:result.url });
      if (result.status === 409) return choosePage(409,saved,item.color?'Checkout closed for this size.':'Checkout closed for this item.');
    } catch { /* Never print a checkout URL, upload grant or phone token in the log. */ }
  }
  // Lith retains 5xx bodies for diagnostics. Keep the proof out of them.
  return choosePage(503,{color:saved.color,variant:saved.variant,printfile:saved.printfile,panels:saved.panels},'Checkout unavailable. Try again.');
}

export function createGibTHandler({ stripe, key, collection = frames, ready = true }) {
  return async event => {
    const { httpMethod:method, path = '' } = event;
    const route = path.replace(/^\/(?:api|\.netlify\/functions)\/gib-t(?=\/|$)/,'');
    const missing = () => reply(404,{ error:'Frame unavailable' });
    try {
      const phone = /^\/choose\/([\w-]+)$/.exec(route);
      if (phone) return await onPhone(event,phone[1],{ stripe, key, collection, ready });
      if (method === 'GET' || method === 'HEAD') {
        if (route === '/thanks' || route === '/back') return finish(route === '/thanks');
        if (!route) return reply(ready ? 200 : 503, { available:ready, cents:gibT.cents, sizes });
        const asset = /^\/(frame|preview|proof)\/([0-9a-f]{64})\.png$/.exec(route);
        const pay = /^\/pay\/([0-9a-f]{40})\/([A-Z0-9]{1,3})$/.exec(route);
        if (asset) {
          const [,kind,id] = asset;
          const field=kind==='preview'?'preview':'frame';
          const record = await (await collection()).findOne({ _id:id, expiresAt:{ $gt:new Date() } },
            { projection:{ [field]:1, ...productFields }, promoteBuffers:true });
          if (!record?.[field] || (field==='frame' && !printable(product(record.color ?? 'black'),record))) return missing();
          const bytes = kind==='proof' ? await largeProof(record) : kind==='frame' ? await printAsset(record) : record.preview;
          return { ...reply(200, Buffer.from(bytes).toString('base64'), { 'Content-Type':'image/png' }),
            isBase64Encoded:true };
        }
        if (pay) {
          const info = await (await collection()).findOne({ _id:frameId(pay[1]), expiresAt:{ $gt:new Date() } },
            { projection:{ checkout:1, ...productFields } });
          const item=product(info?.color ?? 'black');
          if (!info || !validSize(item,pay[2]) || !printable(item,info)) return missing();
          const bill = info?.checkout?.[pay[2]];
          if (bill?.state || !(bill?.expires > Date.now()) || (bill.color ?? 'black')!==item.sku || !stripeURL(bill.url)) return missing();
          return reply(303,'',{ Location:bill.url });
        }
        return missing();
      }
      if (method !== 'POST') return reply(405,{ error:'POST required' });
      if (!ready) return reply(503,{ error:'Gib Room checkout is offline.' });
      const ticket = gibTicket(/^Bearer (\S+)$/.exec(event.headers?.authorization)?.[1], key);
      if (!ticket) return reply(403,{ error:'Reopen the item in the Gib Room.' });
      const {grant,color} = ticket;
      const size = route.slice(1);
      const bytes = event.isBase64Encoded ? Buffer.from(event.body,'base64') : event.rawBody;
      if ((!validSize(product(color),size) && route !== '/phone') || event.headers?.['content-type'] !== 'image/png' ||
          !Buffer.isBuffer(bytes) || bytes.length > maxBytes) return reply(400,{ error:'Choose a size and a valid frame.' });
      if (route === '/phone') {
        const {error,status} = await saveGibFrame({ store:await collection(), grant, color, bytes });
        if (error) return reply(status,{error});
        return reply(200,{ url:origin+'/choose/'+issueGibPhone(grant,key), expiresIn:phoneSeconds });
      }
      const result = await beginCheckout({ store:await collection(), stripe, grant, color, size, bytes });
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
