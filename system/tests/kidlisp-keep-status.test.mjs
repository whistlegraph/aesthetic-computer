// node --experimental-test-module-mocks --test system/tests/kidlisp-keep-status.test.mjs
import { mock, test } from 'node:test';
import assert from 'node:assert/strict';

const contract = 'KT1Q1irsjSZ7EfUN4qHzAB2t7xLBPsAWYwBB';
process.env.TEZOS_NETWORK = 'mainnet';
delete process.env.KEEP_MINT_EXPECTED_CONTRACT;
let open = 0;
let piece = {source:'wipe red', user:'author'};
const db = {
  collection(name) {
    assert.ok(['secrets','kidlisp'].includes(name));
    return {findOne:async query => name === 'secrets' ? null : query.code === 'roz' ? piece : null};
  },
};
mock.module('../backend/database.mjs', {exports:{
  connect:async () => { open++; return {db, disconnect:async()=>{open--;}}; },
}});
mock.module('../backend/authorization.mjs', {exports:{
  handleFor:async id => id === 'author' ? 'artist' : null,
  authorize:async () => ({sub:'author'}),
  hasAdmin:async () => false,
}});
mock.module('../backend/kidlisp-sidecar.mjs', {exports:{
  kidlispDatomicEnabled:()=>true,
  sidecar:{lookupByCode:async code=>code === 'newwork' ? {source:'ink red',user:'author'} : null},
}});
mock.module('../backend/kidlisp-analyzer.mjs', {exports:{analyzeKidLisp:()=>({}),ANALYZER_VERSION:'test'}});
mock.module('../backend/http.mjs', {exports:{respond:(status,body)=>({status,body})}});

const {handler} = await import('../netlify/functions/kidlisp-keep.mjs');
const read = (code = '$roz') => handler({httpMethod:'GET',queryStringParameters:{piece:code}});
const validate = () => handler({httpMethod:'POST',body:JSON.stringify({piece:'roz'}),headers:{}});
const key = '726f7a';
test.afterEach(() => assert.equal(open,0));

test('lookup follows the shared store and maps a v11 key to token zero or two', async t => {
  let value = '2';
  t.mock.method(globalThis,'fetch',async url=>{
    assert.equal(url,'https://api.tzkt.io/v1/contracts/'+contract+'/bigmaps/content_hashes/keys/'+key);
    return Response.json({key,active:true,value});
  });
  const {body,status} = await read();
  assert.equal(status,200);
  assert.equal(body.contract,contract);
  assert.equal(body.owner,'@artist');
  assert.equal(body.ownerSub,undefined);
  assert.equal(body.canMint,false);
  assert.equal(body.tokenId,'2');
  value = '0';
  assert.equal((await read()).body.tokenId,'0');
  assert.equal((await validate()).status,409);
});

test('a Datomic-only piece without a TzKT key is available, a missing piece is 404', async t => {
  t.mock.method(globalThis,'fetch',async()=>new Response(null,{status:204}));
  const {body,status}=await read('newwork');
  assert.equal(status,200);
  assert.equal(body.minted,false);
  assert.equal(body.canMint,true);
  assert.equal((await read('absent')).status,404);
});

test('an outage or malformed record prevents validation', async t => {
  let response;
  t.mock.method(globalThis,'fetch',async()=>response.clone());
  t.mock.method(console,'error',()=>{});
  for (response of [new Response(null,{status:503}), Response.json({}),
    Response.json({key,active:true}),Response.json({key,active:true,value:['2']}),
    Response.json({key:'other',active:false})]) {
    const {body,status}=await read();
    assert.equal(status,503);
    assert.equal(body.canMint,false);
    assert.equal((await validate()).status,503);
  }
});

test('public status never gives authorship to an unsigned piece', async t => {
  const saved = piece;
  t.after(()=>{piece=saved;});
  piece={source:'wipe blue'};
  t.mock.method(globalThis,'fetch',async()=>new Response(null,{status:204}));
  assert.equal((await read()).body.canMint,false);
  assert.equal((await validate()).status,403);
});
