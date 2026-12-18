import test from 'node:test';
import assert from 'node:assert/strict';
import { randomBytes, createHmac } from 'node:crypto';
import sharp from 'sharp';
import Stripe from 'stripe';
import { gibT, placement, shirts, rack, catalog, gearWidth, orderable, product } from '../../rax/gib-t-product.mjs';
import { gibTicket, gibTKey, issueGibT, readGibT, issueGibPhone, readGibPhone, phoneSeconds } from '../../rax/gib-t-ticket.mjs';
import { createGibTHandler } from '../netlify/functions/gib-t.mjs';
import { checkoutParams, beginCheckout, frameId, fulfillGibT, origin, printFiles, printfulClient, printfulOrder,
  productType, stripeURL } from '../backend/gib-t.mjs';

const key = randomBytes(32);
const swimmer = { drowned:true, midlife:{phase:'hall'}, life:3 };
const png = (width,height,color='#dce022')=>sharp({ create:{width,height,channels:3,background:color} }).png().toBuffer();
const id = 'c'.repeat(64);
const stripeLink = 'https://pay.aesthetic.computer/c/pay/cs_test_example';
const shipping = {name:'Test',address:{line1:'Street',line2:'Unit',city:'City',state:'CA',country:'US',postal_code:'94102'}};
const session = {
  id:'cs_example',payment_status:'paid',mode:'payment',livemode:true,amount_subtotal:gibT.cents,
  amount_total:gibT.cents+246, currency:'usd', payment_intent:'pi_example',
  metadata:{type:productType,size:'M',frame:id}, collected_information:{shipping_details:shipping},
  customer_details:{email:'example@example.invalid'},
};

// A single frame with conditional writes. No database or payment credentials.
function fixture(record = { _id:id, checkout:{ M:{id:session.id,cents:gibT.cents} } }) {
  function match(filter) {
    if (!record) return false;
    return Object.entries(filter).every(([field,condition])=>{
      if (field === '$or') return condition.some(match);
      const value = field.split('.').reduce((node,k)=>node?.[k],record);
      if (typeof condition !== 'object') return value === condition;
      if ('$exists' in condition) return (value !== undefined) === condition.$exists;
      if ('$nin' in condition) return !condition.$nin.includes(value);
      if ('$gt' in condition) return value > condition.$gt;
      if ('$lte' in condition) return value <= condition.$lte;
      throw Error('Unknown condition');
    });
  }
  const store = {
    async insertOne(doc) { assert.equal(record,null); record=doc; },
    async findOne(filter,{projection}={}) {
      if (!match(filter)) return null;
      if (!projection) return structuredClone(record);
      return structuredClone(Object.fromEntries(Object.entries(record)
        .filter(([key])=>key==='_id' || projection[key]===1)));
    },
    async updateOne(filter,update) {
      if (!match(filter)) return {matchedCount:0,modifiedCount:0};
      for (const [op,edits] of Object.entries(update)) for(const [key,value] of Object.entries(edits)) {
        const parts=key.split('.'), prop=parts.pop();
        const target=parts.reduce((obj,k)=>obj[k]??={},record);
        if(op==='$set') target[prop]=value;
        else if(op==='$unset') delete target[prop];
        else throw Error(op);
      }
      return {matchedCount:1,modifiedCount:1};
    },
  };
  const calls=[];
  const stripe = {
    checkout:{sessions:{create:async (params,opts)=>{
      calls.push({params,opts});
      return {id:session.id,url:stripeLink,expires_at:Math.floor(Date.now()/1000)+86400};
    }}},
    refunds:{create:async (payment,opts)=>calls.push({payment,opts})},
  };
  const printful=async (path,data)=>{
    calls.push({path,data});
    return data ? {id:91,external_id:data.external_id,status:'pending'} : null;
  };
  return {store, stripe, printful, live:true, calls};
}

test('a ticket is private to one Gib Room visit and expires',()=>{
  const member={}, now=Date.now();
  for(const phase of ['sink','pull','return',undefined]) {
    assert.equal(issueGibT(member,{...swimmer,midlife:{phase}},key),null);
  }
  assert.equal(issueGibT(member,null,key),null);
  assert.equal(issueGibT(member,swimmer,undefined),null);
  const ticket=issueGibT(member,swimmer,key,now), grant=readGibT(ticket,key);
  assert.ok(grant);
  assert.equal(readGibT(issueGibT(member,swimmer,key,now+5000),key),grant);
  assert.notEqual(readGibT(issueGibT({},swimmer,key),key),grant);
  assert.notEqual(readGibT(issueGibT(member,{...swimmer,life:4},key),key),grant);
  assert.equal(readGibT(ticket,key,now+600000),null);
  assert.equal(readGibT(ticket,randomBytes(32)),null);
  assert.equal(readGibT(ticket+'.',key),null);
  assert.equal(readGibT('x'+ticket.slice(1),key),null);
  assert.equal(gibTKey({}),undefined);
  assert.notEqual(gibTKey({RAX_BUILDER_TOKEN:'test'}),'test');
});

test('each color has a distinct signed proof for this life and the matching Printful variant',async()=>{
  const member={}, grants=new Set(), now=Date.now();
  for(const [color,variant] of Object.entries({royal:4172,ash:6949,red:4142,black:4017})) {
    const ticket=issueGibT(member,swimmer,key,now,color);
    const grant=readGibT(ticket,key);
    assert.deepEqual(gibTicket(ticket,key),{grant,color});
    assert.equal(readGibT(issueGibT(member,swimmer,key,now+1,color),key),grant);
    grants.add(grant);
    assert.deepEqual(Object.keys(shirts[color].variants),Object.keys(gibT.variants));
    const service=fixture(null);
    const handler=createGibTHandler({stripe:service.stripe,key,collection:async()=>service.store});
    const res=await handler({httpMethod:'POST',path:'/api/gib-t/M',rawBody:await png(100,100),
      headers:{authorization:'Bearer '+ticket,'content-type':'image/png'}});
    assert.equal(res.statusCode,200);
    const {metadata,line_items}=service.calls[0].params;
    assert.equal(metadata.color,color);
    assert.ok(line_items[0].price_data.product_data.name.includes(shirts[color].name));
    const other=color==='black'?'royal':'black';
    await assert.rejects(fulfillGibT({...session,metadata:{...metadata,color:other}},service),/matching checkout/);
    assert.equal(await fulfillGibT({...session,metadata},service),'ordered');
    assert.equal(service.calls.at(-1).data.items[0].variant_id,variant);
  }
  assert.equal(grants.size,4);
  const royal=issueGibT(member,swimmer,key,now,'royal');
  assert.equal(gibTicket(royal.replace('.royal.','.red.'),key),null);
  for (const color of ['constructor','__proto__','pad',null,[]])
    assert.equal(issueGibT(member,swimmer,key,now,color),null);
});

test('every accessory has a separate signed phone link with its own proof, price and checkout policy',async()=>{
  const grants=new Set();
  const member={};
  for(const item of rack.filter(item=>item.catalog)) {
    const service=fixture(null);
    const handler=createGibTHandler({stripe:service.stripe,key,collection:async()=>service.store});
    const ticket=issueGibT(member,swimmer,key,Date.now(),item.sku);
    const width=gearWidth(item), height=Math.round(width/item.aspect);
    const headers={'content-type':'image/png',authorization:'Bearer '+ticket};
    const post={httpMethod:'POST',path:'/api/gib-t/phone',headers,rawBody:await png(width,height)};
    assert.equal((await handler({...post,path:'/api/gib-t/M'})).statusCode,400);
    assert.equal((await handler({...post,rawBody:await png(200,200)})).statusCode,400);
    const result=await handler(post);
    assert.equal(result.statusCode,200);
    const path=new URL(JSON.parse(result.body).url).pathname;
    grants.add(path);
    const {body}=await handler({httpMethod:'GET',path});
    assert.ok(body.includes(item.name) && body.includes('$'+item.cents/100));
    assert.doesNotMatch(body,/type="radio"/);
    const submit={httpMethod:'POST',path,headers:{'content-type':'application/x-www-form-urlencoded'}};
    assert.equal((await handler({...submit,body:'size=M'})).statusCode,400);
    const response=await handler({...submit,body:'size=OS'});
    assert.equal(response.statusCode,303);
    const {metadata,line_items}=service.calls[0].params;
    assert.equal(line_items[0].price_data.unit_amount,item.cents);
    assert.equal(metadata.color,item.sku);
    const paid={...session,metadata,amount_total:item.cents,amount_subtotal:item.cents};
    assert.equal(await fulfillGibT(paid,service),'ordered');
    const [ordered]=service.calls.at(-1).data.items;
    assert.equal(ordered.variant_id,item.variant);
    assert.equal(ordered.files[0].position,undefined);
  }
  assert.equal(grants.size,2);
});

test('new sales are limited to the three displays and all four shirt colors',()=>{
  assert.deepEqual(rack.map(i=>i.sku),['royal','art','sleeve']);
  assert.deepEqual(catalog.filter(orderable).map(i=>i.sku).sort(),['art','ash','black','red','royal','sleeve']);
});

test('listed items and past purchases retain their approved artwork, placement and price',async()=>{
  // Checked against Printful's US variants, panel sizes and named placements.
  const expected={
    gaming:[14942,293,10950,5550,4000], desk:[22327,757,9921,5197,3500],
    holo:[16706,184,1200,1200,1200], sleeve:[10985,207,2325,1800,4500],
    mouse:[13097,265,2700,2250,2200], coaster:[15662,358,1181,1181,1500], art:[4464,12,3600,3600,2400],
    magnet:[16367,184,1200,1200,1200], sticker:[10164,184,1200,1200,1000],
    diecut:[24964,1297,600,600,1200,'front'], sheet:[12917,256,1750,2482,1400],
    pins:[16412,418,787,787,1900,'front first second third fourth'],
    postcard:[11513,226,1842,1240,900], card:[14457,226,1842,1240,1000,'front'],
    notebook:[12141,242,1725,2625,2400,'front back'], tag:[23889,1439,750,1237,2600],
    deck:[44154,1436,775,1125,2800,'front'], puzzle:[13431,276,4200,3300,2800],
    tin:[23245,1249,2953,2350,3500,'front'], mug:[1320,43,2700,1050,1800],
    blackmug:[9323,307,2250,925,2000], ornament:[20250,681,994,994,1800],
    clock:[46082,1967,3000,3000,5000,'front'], canvas:[19296,542,3900,3900,3200],
    pillow:[49853,1701,2250,2250,3200,'front back'], blanket:[22609,1034,6450,4950,4300],
    socks:[22788,842,1348,5595,1700,'leg_front_right leg_front_left leg_back_right leg_back_left'],
    pennant:[22791,850,2925,3450,3000,'front'], garden:[19211,612,4200,5700,1900,'front back'],
    flag:[12584,245,9150,5700,3800,'front'],
  };
  assert.deepEqual(catalog.filter(i=>i.catalog).map(i=>i.sku),Object.keys(expected));
  for(const [sku,[variant,printfile,width,height,cents,panels='default']] of Object.entries(expected)){
    const item=product(sku), service=fixture(null);
    const handler=createGibTHandler({stripe:service.stripe,key,collection:async()=>service.store});
    const ticket=issueGibT({},swimmer,key,Date.now(),sku);
    const source=gearWidth(item);
    const bytes=await png(source,Math.round(source/item.aspect));
    const upload={httpMethod:'POST',path:'/api/gib-t/OS',rawBody:bytes,
      headers:{authorization:'Bearer '+ticket,'content-type':'image/png'}};
    const get=url=>handler({httpMethod:'GET',path:new URL(url).pathname});
    if (!orderable(item)) {
      assert.equal(ticket,null);
      assert.throws(()=>checkoutParams(id,'OS',sku),/unavailable/);
      const grant=randomBytes(20).toString('hex'), frame=frameId(grant);
      const old=grant+'.'+(Date.now()+60000)+'.'+sku;
      const signed=old+'.'+createHmac('sha256',key).update(old).digest('hex');
      assert.equal(gibTicket(signed,key),null);
      upload.headers.authorization='Bearer '+signed;
      assert.equal((await handler(upload)).statusCode,403);
      const saved={_id:frame,hash:frameId(bytes),color:sku,...await printFiles(bytes,sku),
        expiresAt:new Date(Date.now()+60000)};
      await service.store.insertOne(structuredClone(saved));
      const path='/api/gib-t/choose/'+issueGibPhone(grant,key);
      const page=await handler({httpMethod:'GET',path});
      assert.equal(page.statusCode,410);
      assert.doesNotMatch(page.body,/Continue to Stripe|<form/);
      assert.equal((await handler({httpMethod:'POST',path,body:'size=OS',
        headers:{'content-type':'application/x-www-form-urlencoded'}})).statusCode,410);
      assert.equal((await beginCheckout({...service,grant,size:'OS',saved})).status,410);
      assert.equal(service.calls.length,0);
      // A session Stripe already opened at the previous price can still be paid.
      const bill={id:session.id,cents,color:sku,expires:Date.now()+60000,url:stripeLink};
      await service.store.updateOne({_id:frame},{$set:{'checkout.OS':bill}});
      const pay=origin+'/pay/'+grant+'/OS';
      assert.equal((await get(pay)).headers.Location,stripeLink);
      const paid={...session,metadata:{type:productType,frame,size:'OS',color:sku},amount_total:cents,amount_subtotal:cents};
      await verifyPrint(paid,saved,0,pay);
      continue;
    }
    const grant=readGibT(ticket,key);
    assert.equal((await handler({...upload,path:'/api/gib-t/XL'})).statusCode,400);
    assert.equal((await handler({...upload,rawBody:await png(960,Math.round(960/item.aspect))})).statusCode,400);
    assert.equal(service.calls.length,0);
    const result=await handler(upload);
    assert.equal(result.statusCode,200,sku);
    assert.deepEqual(await handler(upload),result);
    const pay=JSON.parse(result.body).url;
    assert.equal(pay,origin+'/pay/'+grant+'/OS');
    assert.equal((await get(pay.replace('/OS','/L'))).statusCode,404);
    assert.equal((await get(pay)).headers.Location,stripeLink);
    assert.equal(service.calls.length,1);
    const {metadata,line_items,automatic_tax,custom_text}=service.calls[0].params;
    assert.deepEqual(metadata,{type:productType,frame:frameId(grant),size:'OS',color:sku});
    const saved=await service.store.findOne({_id:metadata.frame},{projection:{variant:1,printfile:1,panels:1}});
    assert.deepEqual([saved.variant,saved.printfile],[variant,printfile],sku);
    assert.equal(line_items[0].price_data.unit_amount,cents);
    const tax={socks:'txcd_30011000',pillow:'txcd_33080301',blanket:'txcd_33080301',notebook:'txcd_37060012'};
    assert.equal(line_items[0].price_data.product_data.tax_code,tax[sku] ?? 'txcd_99999999');
    assert.ok(automatic_tax.enabled);
    assert.doesNotMatch(line_items[0].price_data.product_data.name,/Gib T|\bOS\b/);
    const proofUrl=origin+'/proof/'+metadata.frame+'.png';
    assert.equal(custom_text.submit.message,'[Enlarge product image]('+proofUrl+')');
    const proof=await get(proofUrl);
    assert.equal(proof.headers['Content-Type'],'image/png');
    assert.equal((await sharp(Buffer.from(proof.body,'base64')).metadata()).width,source);
    const paid={...session,metadata,amount_total:cents,amount_subtotal:cents};
    await verifyPrint(paid,saved,1,pay);

    async function verifyPrint(paid,saved,calls,pay) {
      const {metadata}=paid,proofUrl=origin+'/proof/'+metadata.frame+'.png';
      assert.equal((await get(proofUrl)).statusCode,200);
      assert.deepEqual([saved.variant,saved.printfile],[variant,printfile],sku);
      await assert.rejects(fulfillGibT({...paid,metadata:{...metadata,color:sku==='art'?'desk':'art'}},service),/matching checkout/);
      for(const field of saved.panels ? ['variant','printfile','panels'] : ['variant','printfile']) {
        await service.store.updateOne({_id:metadata.frame},{$set:{[field]:-1}});
        assert.equal((await get(pay)).statusCode,404);
        assert.equal((await get(proofUrl)).statusCode,404);
        assert.equal((await handler(upload)).statusCode,calls?409:403);
        await assert.rejects(fulfillGibT(paid,service),/matching print file/);
        assert.equal(service.calls.length,calls);
        await service.store.updateOne({_id:metadata.frame},{$set:{[field]:saved[field]}});
      }
      assert.equal(await fulfillGibT(paid,service),'ordered');
      assert.equal(await fulfillGibT(paid,service),'ordered');
      assert.equal(service.calls.filter(c=>c.data).length,1);
      const order=service.calls.at(-1).data.items[0];
      assert.equal(order.variant_id,variant);
      assert.deepEqual(order.files.map(f=>f.type),panels.split(' '),sku);
      assert.ok(order.files.every(f=>f.url===origin+'/frame/'+metadata.frame+'.png'));
      assert.deepEqual(order.options,['flag','pillow'].includes(sku) ? [{id:'stitch_color',value:'black'}] : undefined);
      const printed=await get(order.files[0].url);
      const raster=await sharp(Buffer.from(printed.body,'base64')).metadata();
      assert.deepEqual([raster.width,raster.height],[width,height],sku);
      assert.equal(raster.hasAlpha,!!item.cut,sku);
      assert.equal((await get(pay)).statusCode,404);
      await service.store.updateOne({_id:metadata.frame},{$set:{expiresAt:new Date(0)}});
      assert.equal((await get(proofUrl)).statusCode,404);
    }
  }
});

test('a saved preview from before sales cannot authorize an order',async()=>{
  const grant=randomBytes(20).toString('hex');
  const legacy={_id:frameId(grant),hash:id,color:'art',expiresAt:new Date(Date.now()+60000),
    preview:await png(480,480),frame:await png(960,960)};
  const {store,stripe,calls}=fixture(legacy);
  const handler=createGibTHandler({key,stripe,collection:async()=>store});
  const path='/api/gib-t/choose/'+issueGibPhone(grant,key);
  const page=await handler({httpMethod:'GET',path});
  assert.match(page.body,/Preview only/);
  assert.doesNotMatch(page.body,/Continue to Stripe|<form/);
  assert.equal((await handler({httpMethod:'POST',path,body:'size=OS',
    headers:{'content-type':'application/x-www-form-urlencoded'}})).statusCode,400);
  assert.equal((await handler({httpMethod:'GET',path:'/api/gib-t/frame/'+legacy._id+'.png'})).statusCode,404);
  assert.equal(calls.length,0);
});

test('the printer keeps transparent fabric between dots in a square print',async()=>{
  const pixels=Buffer.alloc(1800*1800*4,255);
  pixels[(90*1800+900)*4+3]=0;
  const png=await sharp(pixels,{raw:{width:1800,height:1800,channels:4}}).png().toBuffer();
  const {frame}=await printFiles(png,'red');
  const data=await sharp(frame).raw().toBuffer();
  const at=x=>data[((150+90)*1800+x)*4+3];
  assert.equal(at(900),0);
  assert.equal(at(901),255);
});

test('only a dead player inside either Gib Room can request a print for that visit',()=>{
  const member={seat:0,room:{key:'origin'}};
  const dry={alive:false,life:3,midlife:{kind:'air',phase:'hall',tick:98}};
  const grant=p=>readGibT(issueGibT(member,p,key),key);
  for(const phase of ['fall','enter','exit','return'])
    assert.equal(grant({...dry,midlife:{...dry.midlife,phase}}),null);
  assert.equal(grant({...dry,alive:true}),null);
  assert.equal(grant({...swimmer,alive:true}),null);
  assert.equal(grant({...dry,midlife:{phase:'hall'}}),null);
  const water=grant(swimmer),air=grant(dry);
  assert.ok(air && water && air!==water);
  assert.equal(grant(dry),air);
  member.room.key='street';
  const street=grant(dry);
  assert.notEqual(street,air);
  member.seat=1;
  assert.notEqual(grant(dry),street);
});

test('print file preserves all four corners and pads transparently, landscape and portrait',async()=>{
  for (const [w,h] of [[160,90],[90,160],[96,96],[1800,2250]]) {
    const data=Buffer.alloc(w*h*3,37);
    const corners=[[0,0],[w-1,0],[0,h-1],[w-1,h-1]];
    corners.forEach(([x,y],i)=>data[(y*w+x)*3]=90+30*i);
    const bytes=await sharp(data,{raw:{width:w,height:h,channels:3}}).png().toBuffer();
    const {frame,preview}=await printFiles(bytes);
    const p=placement(w,h);
    const {data:out,info}=await sharp(frame).raw().toBuffer({resolveWithObject:true});
    assert.deepEqual([info.width,info.height,info.channels],[1800,2400,4]);
    assert.equal(out[3],0);
    corners.forEach(([x,y],i)=>{
      const at=4*((p.top+(y?p.height-1:0))*info.width+p.left+(x?p.width-1:0));
      assert.equal(out[at],90+30*i);
      assert.equal(out[at+3],255);
    });
    assert.equal((await sharp(preview).metadata()).width,480);
  }
  for (const input of [Buffer.from('<svg/>'),await png(12,12),await png(2049,500),await png(900,2251)]) {
    await assert.rejects(()=>printFiles(input));
  }
});

test('checkout accepts only a valid ticket and binds a single frame to the chosen size',async()=>{
  const {store,stripe,calls}=fixture(null);
  const handler=createGibTHandler({stripe,key,collection:async()=>store});
  const ticket=issueGibT({},swimmer,key);
  const post={httpMethod:'POST',path:'/api/gib-t/M',headers:{'content-type':'image/png',authorization:'Bearer '+ticket},rawBody:await png(160,90)};
  assert.equal((await handler({...post,headers:{}})).statusCode,403);
  assert.equal((await handler({...post,path:'/api/gib-t/__proto__'})).statusCode,400);
  assert.equal((await handler({...post,rawBody:Buffer.from('not an image')})).statusCode,400);
  assert.equal(calls.length,0);
  const first=await handler(post), again=await handler(post);
  assert.equal(first.statusCode,200);
  assert.deepEqual(first,again);
  assert.equal(calls.length,1);
  assert.equal((await handler({...post,rawBody:await png(160,90,'#000')})).statusCode,409);
  const {params,opts}=calls[0];
  assert.equal(params.line_items[0].price_data.unit_amount,gibT.cents);
  assert.equal(params.line_items[0].quantity,1);
  assert.deepEqual(params.shipping_address_collection.allowed_countries,['US']);
  assert.deepEqual(params.payment_method_types,['card']);
  assert.ok(params.automatic_tax.enabled);
  assert.equal(params.metadata.frame,frameId(readGibT(ticket,key)));
  assert.ok(opts.idempotencyKey.includes(params.metadata.frame));
  const get=url=>handler({httpMethod:'GET',path:new URL(url).pathname});
  const redirect=await get(JSON.parse(first.body).url);
  assert.equal(redirect.statusCode,303);
  assert.equal(redirect.headers.Location,stripeLink);
  assert.equal(stripeURL('https://pay.aesthetic.computer.example/'),false);
  assert.equal(stripeURL('https://checkout.stripe.com/c/pay/test'),true);
  const preview=await get(params.line_items[0].price_data.product_data.images[0]);
  assert.equal(preview.statusCode,200);
  assert.equal(preview.headers['Content-Type'],'image/png');
  const proofUrl=origin+'/proof/'+params.metadata.frame+'.png';
  assert.equal(params.custom_text.submit.message,'[Enlarge product image]('+proofUrl+')');
  const large=await get(proofUrl);
  assert.equal(large.statusCode,200);
  assert.match(large.headers['Cache-Control'],/no-store/);
  assert.equal(large.headers['Referrer-Policy'],'no-referrer');
  assert.equal((await sharp(Buffer.from(large.body,'base64')).metadata()).width,1920);
  assert.equal((await get(origin+'/proof/'+readGibT(ticket,key)+'.png')).statusCode,404);
  assert.equal(calls.length,1);
  const paid={...session,metadata:params.metadata};
  const art=await get(printfulOrder(paid).items[0].files[0].url);
  assert.equal(art.statusCode,200);
  assert.equal(art.isBase64Encoded,true);
  assert.equal((await sharp(Buffer.from(art.body,'base64')).metadata()).height,2400);
  assert.equal((await get(origin+'/frame/'+id+'.png')).statusCode,404);
  assert.throws(()=>checkoutParams(id,'Invalid'));
});

test('only the matching paid live order can reach Printful',async()=>{
  const service=fixture();
  for (const override of [{payment_status:'unpaid'},{metadata:{type:'mug'}}]) {
    assert.equal(await fulfillGibT({...session,...override},service),'ignored');
  }
  for (const override of [{amount_subtotal:1},{currency:'eur'},{id:'cs_other'},{livemode:false},
      {metadata:{...session.metadata,size:'XL'}},{payment_intent:'pi_!'}]) {
    await assert.rejects(()=>fulfillGibT({...session,...override},service));
  }
  assert.equal(service.calls.length,0);
  assert.equal(await fulfillGibT(session,service),'ordered');
  assert.equal(await fulfillGibT(session,service),'ordered');
  assert.equal(service.calls.length,2);
  const {path,data}=service.calls[1];
  assert.equal(path,'?confirm=true');
  assert.equal(data.external_id,session.payment_intent);
  assert.equal(data.recipient.address2,'Unit');
  const [item]=data.items;
  assert.equal(item.quantity,1);
  assert.equal(item.variant_id,4017);
  assert.equal(item.files[0].type,'default');
  assert.equal(item.files[0].url,origin+'/frame/'+id+'.png');
  assert.deepEqual(printfulOrder({...session,collected_information:null,shipping_details:shipping}),data);
});

test('a lost confirmation is reconciled by external ID without resubmission or refund',async()=>{
  const service=fixture();
  let accepted=false;
  service.printful=async(path,data)=>{
    if (accepted) { assert.equal(path,'/@pi_example'); return {id:88,status:'pending',external_id:'pi_example'}; }
    if (data) { accepted=true; throw Error('timeout'); }
    return null;
  };
  await assert.rejects(()=>fulfillGibT(session,service),/timeout/);
  assert.equal(await fulfillGibT(session,service),'ordered');
  assert.deepEqual(service.calls,[]);
});

test('parallel deliveries submit once and a definite rejection refunds once',async()=>{
  const service=fixture();
  service.printful=printfulClient('test',async(url,req)=>{
    const status=req.method==='GET'?404:400;
    if(status===400) service.calls.push('attempt');
    return Response.json({code:status},{status});
  });
  const outcomes=await Promise.allSettled([fulfillGibT(session,service),fulfillGibT(session,service)]);
  assert.ok(outcomes.some(r=>r.value==='refunded'));
  assert.equal(await fulfillGibT(session,service),'refunded');
  assert.equal(service.calls.length,2);
  assert.equal(service.calls[0],'attempt');
  assert.equal(service.calls[1].opts.idempotencyKey,'rax-gib-t:refund:pi_example');
});

test('the registered mug webhook verifies signatures and the sticker handler ignores shirts',async()=>{
  const secret=randomBytes(24).toString('hex');
  process.env.CONTEXT='dev';
  process.env.STRIPE_API_TEST_PRIV_KEY='test_fixture';
  process.env.STRIPE_ENDPOINT_DEV_SECRET=secret;
  const stripe=new Stripe('test_fixture');
  const body=JSON.stringify({type:'checkout.session.completed',livemode:false,data:{object:{...session,livemode:false}}});
  const signature=stripe.webhooks.generateTestHeaderString({payload:body,secret});
  const event={httpMethod:'POST',body,headers:{'stripe-signature':signature},queryStringParameters:{}};
  for(const file of ['mug','print']){
    const {handler}=await import('../netlify/functions/'+file+'.js');
    assert.equal((await handler({...event,body:body+' '})).statusCode,400);
    assert.equal((await handler(event)).statusCode,200);
  }
});

test('the phone grant expires, cannot upload, and cannot be altered or reused with another key',()=>{
  const grant = '4a'.repeat(20), at = Date.UTC(2026,11,13);
  const code = issueGibPhone(grant,key,at);
  assert.equal(readGibPhone(code,key,at),grant);
  assert.equal(readGibPhone(code,key,at+phoneSeconds*1000),null);
  assert.equal(readGibPhone(code,randomBytes(32),at),null);
  assert.equal(readGibPhone('b'+code.slice(1),key,at),null);
  assert.equal(readGibPhone(code.slice(1),key,at),null);
  assert.equal(readGibPhone(code,null,at),null);
  assert.equal(readGibT(code,key,at),null);
  assert.equal(readGibPhone(issueGibT({},swimmer,key,at),key,at),null);
});

test('the TV saves once, the phone chooses the size, only an explicit POST starts Stripe',async()=>{
  const {store,stripe,calls}=fixture(null);
  const handler=createGibTHandler({stripe,key,collection:async()=>store});
  const ticket=issueGibT({},swimmer,key);
  const upload={httpMethod:'POST',path:'/api/gib-t/phone',
    headers:{'content-type':'image/png',authorization:'Bearer '+ticket},rawBody:await png(240,128)};
  assert.equal((await handler({...upload,headers:{}})).statusCode,403);
  const result=await handler(upload);
  assert.equal(result.statusCode,200);
  assert.equal((await handler({...upload,rawBody:await png(240,128,'#111')})).statusCode,409);
  const {url,expiresIn}=JSON.parse(result.body);
  assert.equal(expiresIn,600);
  assert.ok(url.startsWith(origin+'/choose/'));
  const path=new URL(url).pathname, token=path.split('/').pop();
  const scan={httpMethod:'GET',path};
  const phone=await handler(scan);
  assert.equal(phone.statusCode,200);
  assert.ok(phone.headers['Content-Type'].startsWith('text/html'));
  assert.equal(phone.headers['Referrer-Policy'],'no-referrer');
  assert.match(phone.headers['Cache-Control'],/no-store/);
  assert.ok(!phone.body.includes(ticket) && !phone.body.includes(token));
  assert.match(phone.body,/class="rax-band"/);
  assert.match(phone.body,/aria-label="raX.ac"/);
  assert.match(phone.body,/Your gib pic/);
  assert.doesNotMatch(phone.body,/death frame|<script/i);
  assert.match(phone.body,/data:image\/png;base64,/);
  assert.equal((phone.body.match(/type="radio"/g)||[]).length,9);
  assert.equal((await handler({...scan,httpMethod:'HEAD'})).statusCode,200);
  const expired=await handler({...scan,path:path.slice(0,-2)});
  assert.equal(expired.statusCode,410);
  assert.match(expired.body,/Get QR in the Gib Room/);
  assert.equal((await handler({...upload,headers:{...upload.headers,authorization:'Bearer '+token}})).statusCode,403);
  const submit={httpMethod:'POST',path,headers:{'content-type':'application/x-www-form-urlencoded'},body:'size=2XL'};
  for(const body of ['','size=XXS','size=S&size=L','size=__proto__','size=1%3Cscript%3E']) {
    assert.equal((await handler({...submit,body})).statusCode,400);
  }
  assert.equal((await handler({...submit,headers:{}})).statusCode,400);
  const offline=createGibTHandler({stripe,key,collection:async()=>store,ready:false});
  const retry=await offline(submit);
  assert.equal(retry.statusCode,503);
  assert.match(retry.body,/Checkout unavailable/);
  assert.match(retry.body,/form method="post"/);
  assert.doesNotMatch(retry.body,/data:image|<img/);
  assert.ok(!retry.body.includes(ticket) && !retry.body.includes(token));
  assert.equal(calls.length,0);
  const first=await handler(submit);
  assert.equal(first.statusCode,303);
  assert.deepEqual(await handler(submit),first);
  assert.equal(calls.length,1);
  assert.equal(calls[0].params.metadata.size,'2XL');
  assert.equal(calls[0].params.metadata.frame,frameId(readGibT(ticket,key)));
  assert.equal(calls[0].params.line_items[0].price_data.unit_amount,gibT.cents);
  assert.equal(first.headers.Location,stripeLink);
  await store.updateOne({_id:frameId(readGibT(ticket,key))},{$set:{expiresAt:new Date(0)}});
  assert.equal((await handler(scan)).statusCode,410);
  assert.equal((await handler(submit)).statusCode,410);
  assert.equal(calls.length,1);
});
