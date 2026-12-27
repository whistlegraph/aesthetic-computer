// One visit to the Gib Room can upload one frame. Checkout and print files use
// different capabilities. Neither goes into the public +prints collection.
import { createHash } from 'node:crypto';
import sharp from 'sharp';
import { gibT, placement, proof, shirtFor, product, validSize, orderable, printable, gearWidth, panelKey } from '../../rax/gib-t-product.mjs';
import { connect } from './database.mjs';

export const origin = 'https://aesthetic.computer/api/gib-t';
export const productType = 'rax-gib-t';
export const day = 86400_000;
export const frameId = data => createHash('sha256').update(data).digest('hex');
export const sizes = Object.keys(gibT.variants);
export const stripeURL = url => typeof url === 'string' &&
  /^https:\/\/(?:pay\.aesthetic\.computer|checkout\.stripe\.com)\//.test(url);
export const maxBytes = 12 * 1024 * 1024;
// The persisted color field is the signed rack key. Legacy shirts default to black.
export const productFields = { color:1, variant:1, printfile:1, panels:1 };
const name = (size,item) => item.tee ? item.name+' · raX · '+item.shade+' / '+size : item.color ? 'Gib T · raX · '+item.name+' / '+size : item.name+' · raX · '+item.size;
const artURL = id => origin + '/frame/' + id + '.png';

// Stripe Tax distinguishes clothing, bedding and school supplies from
// general tangible goods (https://docs.stripe.com/tax/tax-codes).
function taxCode(item) {
  if (item.color || item.sku==='socks') return 'txcd_30011000';
  if (item.sku==='blanket' || item.sku==='pillow') return 'txcd_33080301';
  if (item.sku==='notebook') return 'txcd_37060012';
  return 'txcd_99999999';
}

let index;
export async function frames() {
  const { db } = await connect();
  const collection = db.collection('rax-gib-t');
  index ??= collection.createIndex({ expiresAt:1 }, { expireAfterSeconds:0 }).catch(err => {
    index = null;
    throw err;
  });
  await index;
  return collection;
}

export async function printFiles(bytes, color='black') {
  if (bytes.length > maxBytes || bytes.length < 33 ||
      bytes.toString('hex',0,8) !== '89504e470d0a1a0a') throw Error('Invalid PNG');
  const input = sharp(bytes, { limitInputPixels:2048*2048, failOn:'warning' });
  const { format, width, height, pages } = await input.metadata();
  if (format !== 'png' || pages > 1 || width < 48 || height < 48 ||
      width > 2048 || height > gibT.height-gibT.dpi || Math.max(width,height) > 5*Math.min(width,height)) throw Error('Invalid frame');
  const item=product(color);
  if (!item) throw Error('Unknown item');
  if(item.variant) {
    if(width!==gearWidth(item) || height!==Math.round(width/item.aspect)) throw Error('Invalid gear dimensions');
    // Upload only the approved composition. Rasterize at the placement size
    // when Printful fetches it, keeping even the 36-inch pad out of Mongo's
    // document limit. The source is intentionally pixel art.
    // A transparent gutter is the cut line. Flattening a sheet would turn
    // six stickers into a single rectangle.
    const frame=await (item.cut ? input.ensureAlpha() : input.removeAlpha()).png().toBuffer();
    const preview=await sharp(frame).resize(480,480,{fit:'contain',background:'#00000000'}).png().toBuffer();
    return {frame,preview,variant:item.variant,printfile:item.printfile,
      ...item.placements && {panels:panelKey(item)}};
  }
  const p = placement(width,height);
  // Preserve Rax pixels and the entire field of view. Strip uploaded metadata.
  const frame = await input.resize(p.width,p.height,
    { fit:'fill', kernel:'nearest' }).ensureAlpha()
    .extend({ left:p.left, top:p.top, right:gibT.width-p.width-p.left,
      bottom:gibT.height-p.height-p.top, background:'#00000000' })
    .png().toBuffer();
  const preview = await sharp(Buffer.from(shirtFor(color))).composite([{
    input:await sharp(frame).resize(proof.width,proof.height).png().toBuffer(),
    top:proof.top, left:proof.left,
  }]).png().toBuffer();
  return { frame, preview };
}

export async function printAsset(record) {
  const item=product(record.color ?? 'black');
  const bytes=Buffer.from(record.frame);
  if (!printable(item,record)) throw Error('Not a print file');
  if (item.color || item.width===gearWidth(item)) return bytes;
  return sharp(bytes).resize(item.width,item.height,{fit:'fill',kernel:'nearest'}).png().toBuffer();
}

// Keep the fast 480px thumbnail. The optional full-size proof is read-only
// and never renders the 60 megapixel production file for a wide mat.
export async function largeProof(record) {
  const item=product(record.color ?? 'black');
  const bytes=Buffer.from(record.frame);
  if (item.variant) return bytes;
  const scale=4;
  const shirt=sharp(Buffer.from(shirtFor(item.color)),{density:72*scale});
  const ink=await sharp(bytes).resize(proof.width*scale,proof.height*scale).png().toBuffer();
  return shirt.composite([{input:ink,top:proof.top*scale,left:proof.left*scale}]).png().toBuffer();
}

export function checkoutParams(id, size, color='black') {
  const item=product(color);
  if (!orderable(item)) throw Error('Item unavailable');
  if (!validSize(item,size)) throw Error('Unknown size');
  return {
    mode:'payment', payment_method_types:['card'],
    line_items:[{ quantity:1, price_data:{
      currency:'usd', unit_amount:item.cents, tax_behavior:'exclusive',
      product_data:{ name:name(size,item), images:[origin+'/preview/'+id+'.png'],
        description:(item.tee?'Their raX portrait on a Bella + Canvas 3001. ':item.color?'Your gib pic on a Bella + Canvas 3001. ':item.detail+'. ')+'Printed by Printful. US shipping included.',
        tax_code:taxCode(item) },
    }}],
    metadata:{ type:productType, frame:id, size, color },
    custom_text:{ submit:{ message:'[Enlarge product image]('+origin+'/proof/'+id+'.png)' } },
    shipping_address_collection:{ allowed_countries:['US'] },
    automatic_tax:{ enabled:true },
    success_url:origin+'/thanks', cancel_url:origin+'/back',
  };
}

// Bind the amount, artwork and size to the server-created Checkout Session.
// A browser redirect has no authority to place an order.
export async function saveGibFrame({ store, grant, bytes, color='black', now = Date.now() }) {
  const id = frameId(grant), hash = frameId(bytes);
  const projection = { hash:1, checkout:1, ...productFields };
  let saved = await store.findOne({ _id:id }, { projection });
  if (!saved) {
    let files;
    try { files = await printFiles(bytes,color); }
    catch { return { status:400, error:'That frame could not be printed.' }; }
    const doc = { _id:id, hash, color, ...files, expiresAt:new Date(now + 5*day) };
    try { await store.insertOne(doc); saved = doc; }
    catch (e) {
      if (e.code !== 11000) throw e;
      saved = await store.findOne({ _id:id }, { projection });
    }
  }
  if (saved?.hash !== hash || (saved.color ?? 'black') !== color) return { status:409, error:'This life already has a different frame.' };
  return { saved };
}

// Only the signed phone route may reuse a saved frame without another upload.
export async function beginCheckout({ store, stripe, grant, size, saved, bytes, color = saved?.color ?? 'black', direct = false, now = Date.now() }) {
  const item=product(color);
  if (!orderable(item)) return { status:410, error:'Item no longer for sale.' };
  if (!validSize(item,size)) return { status:400, error:'Choose a valid size.' };
  if (!saved) {
    const result = await saveGibFrame({ store, grant, bytes, color, now });
    if (result.error) return result;
    saved = result.saved;
  }
  const id = frameId(grant), hash = saved.hash;
  if (saved._id !== id || !hash || (saved.color ?? 'black') !== color) throw Error('Frame unavailable');
  if (!printable(item,saved)) return { status:409, error:'Reopen this item in the Gib Room.' };
  const previous = saved.checkout?.[size];
  let checkoutURL = previous?.url;
  if (!previous) {
    const session = await stripe.checkout.sessions.create(checkoutParams(id,size,color),
      { idempotencyKey:productType+':'+id+':'+size });
    if (!stripeURL(session.url)) throw Error('Checkout unavailable');
    checkoutURL = session.url;
    const updated = await store.updateOne({ _id:id, hash, ['checkout.'+size]:{ $exists:false } }, { $set:{
      ['checkout.'+size]:{ id:session.id, color, url:session.url, expires:session.expires_at*1000, cents:item.cents },
    }});
    if (!updated.matchedCount && !await store.findOne({ _id:id, ['checkout.'+size+'.id']:session.id },
        { projection:{ _id:1 } })) throw Error('Frame unavailable');
  } else if (previous.expires <= now || previous.state || previous.cents !== item.cents) {
    return { status:409, error:'Checkout closed for this size.' };
  }
  if (!stripeURL(checkoutURL)) throw Error('Checkout unavailable');
  return { url:direct ? checkoutURL : origin+'/pay/'+grant+'/'+size };
}

export function printfulOrder(session) {
  const { size, frame, color='black' } = session.metadata;
  const item=product(color);
  const shipping = session.collected_information?.shipping_details ?? session.shipping_details;
  const a = shipping?.address;
  if (!validSize(item,size) || !/^[a-f0-9]{64}$/.test(frame) || !shipping?.name ||
      a?.country !== 'US' || !a.line1 || !a.city || !a.state || !a.postal_code) throw Error('Missing order details');
  const recipient = { name:shipping.name, address1:a.line1, city:a.city,
    state_code:a.state, country_code:a.country, zip:a.postal_code,
    email:session.customer_details?.email };
  if (a.line2) recipient.address2 = a.line2;
  return {
    external_id:session.payment_intent, recipient,
    items:[{ variant_id:item.variant ?? item.variants[size], quantity:1, name:name(size,item),
      ...item.stitch && {options:[{id:'stitch_color',value:item.stitch}]},
      files:(item.placements ?? ['default']).map(type=>({type, url:artURL(frame), ...item.color && { position:{
        area_width:gibT.width, area_height:gibT.height, width:gibT.width, height:gibT.height, top:0, left:0,
      }}})),
    }],
  };
}

export function printfulClient(token, request = fetch) {
  return async (path, data) => {
    if (!token) throw Error('Printful unavailable');
    const response = await request('https://api.printful.com/orders'+path, {
      method:data ? 'POST' : 'GET', signal:AbortSignal.timeout(12000),
      headers:{ Authorization:'Bearer '+token, 'Content-Type':'application/json' },
      ...(data && { body:JSON.stringify(data) }),
    });
    const body = await response.json();
    if (!data && response.status === 404 && body.code === 404) return null;
    if (!response.ok || !body.result?.id) {
      // A timeout or provider outage is not a definite rejection.
      throw Object.assign(Error('Printful declined or unavailable'), {
        rejected:response.status === 400 && body.code === 400,
      });
    }
    return body.result;
  };
}

async function submitOrder(order, printful) {
  // Printful's unique external_id survives a lost HTTP response or a crash
  // between accepting an order and recording the result in Mongo.
  const find = () => printful('/@'+order.external_id);
  let placed = await find();
  if (!placed) {
    try { placed = await printful('?confirm=true',order); }
    catch (error) {
      if (!error.rejected) throw error;
      placed = await find();
      if (!placed) return null;
    }
  }
  if (placed.external_id !== order.external_id ||
      !['pending','inprocess','partial','fulfilled','onhold'].includes(placed.status)) {
    throw Error('Printful confirmation pending');
  }
  return placed;
}

export async function fulfillGibT(session, { store, stripe, printful, live, now = Date.now() }) {
  const m = session?.metadata;
  if (m?.type !== productType || session.payment_status !== 'paid') return 'ignored';
  if (session.mode !== 'payment' || session.livemode !== live || session.currency !== 'usd' ||
      !validSize(product(m.color ?? 'black'),m.size) || !/^[a-f0-9]{64}$/.test(m.frame) ||
      typeof session.id !== 'string' || !session.id.startsWith('cs_') ||
      !/^pi_[a-zA-Z0-9]{1,29}$/.test(session.payment_intent)) throw Error('Invalid payment');
  const key = 'checkout.'+m.size;
  const ref = { _id:m.frame, [key+'.id']:session.id, [key+'.cents']:session.amount_subtotal };
  const doc = await store.findOne(ref, { projection:{ checkout:1, ...productFields } });
  const bill = doc?.checkout?.[m.size];
  if (!bill || (bill.color ?? 'black') !== (m.color ?? 'black') || !Number.isSafeInteger(session.amount_subtotal) || !Number.isSafeInteger(session.amount_total) || session.amount_total < bill.cents) throw Error('No matching checkout');
  if (bill.state === 'ordered' || bill.state === 'refunded') return bill.state;
  // A catalog update between checkout and payment must never substitute a
  // different item or send a preview to the production endpoint.
  if (!printable(product(m.color ?? 'black'),doc)) throw Error('No matching print file');
  // Only one webhook delivery owns fulfillment. An abandoned lease can be
  // recovered by the next signed retry, even after a process restart.
  const claim = await store.updateOne({ ...ref,
    [key+'.state']:{ $nin:['ordered','refunded'] },
    $or:[{ [key+'.lease']:{ $exists:false } }, { [key+'.lease']:{ $lte:now } }],
  }, { $set:{ [key+'.lease']:now + 90_000, expiresAt:new Date(now + 30*day) } });
  if (!claim.modifiedCount) throw Error('Already processing');
  try {
    // Test sessions exercise the integration with fakes and must never place an order.
    if (!live) throw Error('Live payment required');
    const order = printfulOrder(session);
    let placed = null;
    if (bill.state !== 'refunding') placed = await submitOrder(order,printful);
    if (!placed) {
      await store.updateOne(ref, { $set:{ [key+'.state']:'refunding' } });
      await stripe.refunds.create({ payment_intent:session.payment_intent },
        { idempotencyKey:productType+':refund:'+session.payment_intent });
    }
    const state = placed ? 'ordered' : 'refunded';
    await store.updateOne(ref, { $set:{
      [key+'.state']:state, [key+'.printful']:placed?.id ?? null,
    }, $unset:{ [key+'.url']:'', [key+'.lease']:'' } });
    return state;
  } catch (error) {
    await store.updateOne(ref, { $unset:{ [key+'.lease']:'' } });
    throw error;
  }
}

// Called only after the existing print webhook has verified Stripe's signature.
export async function paidGibT(event, stripe) {
  if (event.type !== 'checkout.session.completed' || event.data.object.payment_status !== 'paid') return;
  const live = process.env.NODE_ENV === 'production' && process.env.CONTEXT !== 'dev';
  if (!live || !event.livemode) return;
  await fulfillGibT(event.data.object, {
    live, stripe, store:await frames(), printful:printfulClient(process.env.PRINTFUL_API_TOKEN),
  });
}
