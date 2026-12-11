import test from 'node:test';
import assert from 'node:assert/strict';
import {paidCheckout,CREDIT_PACK,reservationSize,fulfillCheckout,reserve,settle,settleDurably,reconcileWallet,DAILY_PAID_BRAINCELL_CAP,refundCheckout,braincellRate,inputBraincellRate,holdBraincells} from '../backend/easel-paid-credits.mjs';
import {createHandler} from '../netlify/functions/easel-checkout.mjs';
const paid={id:'cs_test_123',mode:'payment',payment_status:'paid',status:'complete',livemode:false,amount_total:500,currency:'usd',client_reference_id:'user1',metadata:{type:'ac-credits',pack:CREDIT_PACK.id,userSub:'user1'}};
test('only a matching, confirmed server offer can grant credit',()=>{
 assert.equal(paidCheckout(paid,{live:false}).credits,1_000_000);
 assert.equal(paidCheckout({...paid,payment_status:'unpaid'}),null);
 for(const change of [{amount_total:1},{currency:'eur'},{client_reference_id:'other'},{metadata:{...paid.metadata,pack:'invented'}},{livemode:true}])assert.throws(()=>paidCheckout({...paid,...change},{live:false}));
});
test('reservation covers byte-heavy input and rejects unmetered media',()=>{
 assert.ok(reservationSize({messages:[{content:'é'.repeat(100)}]},100)>reservationSize({messages:[{content:'a'.repeat(100)}]},100));
 assert.throws(()=>reservationSize({messages:[{content:[{type:'image',source:{}}]}]},100));
 const image={type:'image',source:{type:'base64',media_type:'image/png',data:'iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mP8/x8AAwMCAO+aKxkAAAAASUVORK5CYII='}};
 const body={messages:[{role:'user',content:[image]}]};
 const withoutImageBytes=JSON.stringify(body,(_,v)=>v&&typeof v==='object'&&v.type==='image'?{type:'image'}:v);
 assert.equal(reservationSize(body,100),Math.ceil(Buffer.byteLength(withoutImageBytes)*1.25)+1026+100+4096,'image bytes are held by the PNG bound, not counted as text');
 assert.ok(reservationSize(body,100)<reservationSize({...body,messages:[{content:[{type:'text',text:'x'.repeat(2000)}]}]},100)+1026,'a 1x1 image costs about as much as a short sentence');
});
const event=body=>({httpMethod:'POST',headers:{authorization:'Bearer test'},body:JSON.stringify(body)});
function handler(options={}){return createHandler({stripe:{checkout:{sessions:{create:async()=>({id:'cs_test_new',url:'https://checkout.stripe.com/test'}),retrieve:async()=>paid}},webhooks:{constructEvent(){throw Error('invalid')}}},verifyUser:async()=>({sub:'user1'}),handleFor:async()=>'@tester',secret:'test',fulfill:async()=>true,...options});}
test('checkout requires sign in, known pack, and request ID',async()=>{
 assert.equal((await handler({verifyUser:async()=>null})(event({}))).statusCode,401);
 assert.equal((await handler()(event({pack:'made-up'}))).statusCode,400);
 assert.equal((await handler()(event({pack:CREDIT_PACK.id,requestId:'12345678-1234-1234-1234-123456789abc'}))).statusCode,200);
 assert.equal((await handler({enabled:false})(event({}))).statusCode,503);
});
test('invalid webhook signatures never fulfill; unpaid sessions do not grant',async()=>{
 let calls=0;const h=handler({fulfill:async()=>calls++});
 assert.equal((await h({...event({}),headers:{'stripe-signature':'bad'}})).statusCode,400);assert.equal(calls,0);
 assert.equal((await h({httpMethod:'GET'})).statusCode,200);assert.equal(calls,0);
});
test('another user cannot reconcile a checkout',async()=>{
 let calls=0;const h=handler({verifyUser:async()=>({sub:'other'}),fulfill:async()=>calls++});
 assert.equal((await h(event({sessionId:'cs_test_123'}))).statusCode,404);assert.equal(calls,0);
});
test('signed webhook fulfillment failure asks Stripe to retry',async()=>{
 const h=handler({stripe:{webhooks:{constructEvent:()=>({type:'checkout.session.completed',data:{object:paid}})}},fulfill:async()=>{throw Error('database unavailable');}});
 assert.equal((await h({...event({}),headers:{'stripe-signature':'valid'}})).statusCode,500);
});
// This same suite is run against a separate test collection in production Mongo
// to exercise the real conditional-update semantics and concurrent deliveries.
if(process.env.AC_CREDITS_TEST_MONGO==='true'){
 test('Mongo: concurrent grants, holds, settlement, and retries are atomic',async()=>{
  const {connect}=await import('../backend/database.mjs');const c=await connect();const w=c.db.collection('ac-credit-wallets-test');const user='test-'+crypto.randomUUID();const s={...paid,client_reference_id:user,metadata:{...paid.metadata,userSub:user}};
  try{
   await Promise.all(Array.from({length:10},()=>fulfillCheckout(s,w,{live:false})));
   assert.equal((await w.findOne({_id:user})).balance,1_000_000);
   const holds=await Promise.all(Array.from({length:10},()=>reserve(user,600_000,w)));
   assert.equal(holds.filter(Boolean).length,1);
   const hold=holds.find(Boolean);await Promise.all([settle(hold,100,w),settle(hold,100,w)]);
   assert.equal((await w.findOne({_id:user})).balance,999900);
   const weighted=await reserve(user,1000,w);await settle(weighted,100,w);
   assert.equal((await w.findOne({_id:user})).balance,999800);
   const canceled=await reserve(user,1000,w);await settle(canceled,0,w);assert.equal((await w.findOne({_id:user})).balance,999800);
   await Promise.all([refundCheckout(s,250,w,{live:false}),refundCheckout(s,250,w,{live:false})]);
   assert.equal((await w.findOne({_id:user})).balance,499800);
   await refundCheckout(s,500,w,{live:false});await refundCheckout(s,250,w,{live:false});
   assert.equal((await w.findOne({_id:user})).balance,-200);
   const now=new Date('2026-09-30T12:00:00Z');
   await w.updateOne({_id:user},{$set:{balance:10000000,holds:{},daily:{'2026-09-30':DAILY_PAID_BRAINCELL_CAP-100}}});
   const capped=await Promise.all(Array.from({length:10},()=>reserve(user,100,w,{now})));
   assert.equal(capped.filter(Boolean).length,1,'Mongo reserves remaining daily capacity only once');
   const last=capped.find(Boolean);
   await Promise.all([settleDurably(last,75,w,{now}),settleDurably(last,75,w,{now})]);
   const final=await w.findOne({_id:user});
   assert.equal(final.daily['2026-09-30'],DAILY_PAID_BRAINCELL_CAP-25);
   assert.equal(final.balance,10000000-75);
   assert.equal(await reconcileWallet(final,w,{now}),0);

  }finally{await w.deleteOne({_id:user});await c.disconnect();}
 });
}

test('braincells are one currency with model and long-context consumption rates',()=>{
 assert.equal(braincellRate('openai/gpt-5.6-luna'),1);
 assert.equal(braincellRate('anthropic/claude-opus-5'),25);
 assert.equal(braincellRate('openai/gpt-5.6-luna',300000),2);
 assert.throws(()=>braincellRate('invented'));
 assert.equal(paidCheckout({...paid,metadata:{...paid.metadata,pack:'luna-1m-v1'}}).credits,1_000_000);
});
test('a hold prices input as input and only the output allowance as output',()=>{
 assert.equal(braincellRate('anthropic/claude-sonnet-5.5'),4);
 assert.equal(inputBraincellRate('anthropic/claude-sonnet-5.5'),0.8);
 assert.equal(inputBraincellRate('openai/gpt-5.6-luna'),1,'a fixed tariff has no input price');
 assert.equal(inputBraincellRate('openai/gpt-5.6-luna',300000),2,'long context keeps its consumption rate');
 const body={system:'s'.repeat(10000),messages:[{role:'user',content:'x'.repeat(25000)}]};
 const input=reservationSize(body,0);
 assert.equal(holdBraincells({model:'anthropic/claude-sonnet-5.5',body,maxTokens:16384}),Math.ceil(input*0.8+16384*4));
 assert.ok(holdBraincells({model:'anthropic/claude-sonnet-5.5',body,maxTokens:16384})<reservationSize(body,16384)*4/2,'well under half the all-as-output hold');
 assert.equal(holdBraincells({model:'openai/gpt-5.6-luna',body,maxTokens:100}),reservationSize(body,100),'fixed tariff unchanged');
});

test('No Paint checkout has a fixed return route and shared wallet fulfillment',async()=>{
 const created=[];
 const h=handler({stripe:{checkout:{sessions:{create:async config=>{created.push(config);return {id:'cs_test_new',url:'https://checkout.stripe.com/test'};}}}}});
 const body={pack:CREDIT_PACK.id,requestId:'12345678-1234-1234-1234-123456789abc',surface:'nopaint',returnUrl:'https://evil.example'};
 assert.equal((await h(event(body))).statusCode,200);
 const config=created[0];
 assert.equal(config.success_url,'https://aesthetic.computer/nopaint.art/ai/signin.html?result=success&session_id={CHECKOUT_SESSION_ID}');
 assert.equal(config.cancel_url,'https://aesthetic.computer/nopaint.art/ai/signin.html?result=canceled');
 assert.deepEqual(config.payment_method_types,['card']); // Hosted Checkout can offer Apple Pay for card payments.
 assert.equal(config.metadata.surface,'nopaint');assert.equal(config.metadata.userSub,'user1');
 assert.equal(config.line_items[0].price_data.unit_amount,500);
 assert.equal((await h(event({...body,surface:'https://evil.example'}))).statusCode,400);
 await h(event({...body,surface:undefined}));
 assert.equal(created[1].success_url,'https://aesthetic.computer/api/easel-checkout?result=success');
 await h(event({...body,surface:'notepaint'}));
 assert.equal(created[2].success_url,'https://notepaint.art/?braincells=success&session_id={CHECKOUT_SESSION_ID}','notepaint returns to the studio, where the painter is signed in');
 assert.equal(created[2].cancel_url,'https://notepaint.art/?braincells=canceled');
 assert.equal(created[2].metadata.surface,'notepaint');
 await h(event({...body,surface:'braincells'}));
 assert.equal(created[3].success_url,'https://aesthetic.computer/braincells/?result=success&session_id={CHECKOUT_SESSION_ID}');
 assert.equal(created[3].cancel_url,'https://aesthetic.computer/braincells/?result=canceled');
 assert.equal(created[2].line_items[0].price_data.unit_amount,CREDIT_PACK.amount,'the same pack, no new price');
 for(const surface of ['aesel','NOTEPAINT','https://notepaint.art.evil.test'])assert.equal((await h(event({...body,surface}))).statusCode,400,surface);
});
