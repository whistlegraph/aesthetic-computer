import { test } from 'node:test';
import assert from 'node:assert/strict';
import { V11, groupHoldings, matchSales, loadHoldings } from '../public/aesthetic.computer/lib/keeps/collection.mjs';

const row = (address, tokenId, balance = '1') => ({
  'account.address': address, 'account.alias': 'shared alias',
  'token.tokenId': tokenId, 'token.metadata.name': '$' + tokenId, balance,
});
const burn = 'tz1burnburnburnburnburnburnburjAYjjX';
test('TzKT uses dotted keys. Group by address across aliases, retain token zero', () => {
  const data = [row('a', 0), row('b', 1), row('a', 2), row('b', 0, '0'), row(burn, 66)];
  const groups = groupHoldings(data);
  assert.deepEqual(groups.map(g => [g.address, g.tokens.map(t => t.tokenId)]), [['a',['0','2']],['b',['1']]]);
  assert.equal(groups[0].tokens[1].name,'$2');
  assert.deepEqual(groupHoldings([]), []);
});
test('schema changes and duplicate holders cannot silently produce bad totals', () => {
  assert.throws(() => groupHoldings([{...row(null, 0), account:{address:'a'}}]), /Missing/);
  assert.throws(() => groupHoldings([row('a', 2), row('b','2')]), /Conflicting/);
});
test('read through a page boundary and reject an unavailable index', async t => {
  const requests = [];
  t.mock.method(globalThis, 'fetch', async url => {
    const offset = Number(new URL(url).searchParams.get('offset'));
    requests.push(offset);
    return Response.json(Array.from({length:offset ? 1 : 1000}, (_,i)=>row('a', i+offset)));
  });
  assert.equal((await loadHoldings())[0].tokens.length, 1001);
  assert.deepEqual(requests,[0,1000]);
  globalThis.fetch.mock.mockImplementation(async () => new Response('',{status:503}));
  await assert.rejects(loadHoldings(), /503/);
});
const market = {address:'KT1SwbTqhSKF6Pdokiu1K4Fpi17ahPPzmt1X'};
const sale = {hash:'op', counter:3, status:'applied', target:market, amount:2500000, parameter:{entrypoint:'fulfill_ask'}};
const tx = {hash:'op', counter:3, status:'applied', sender:market, target:{address:V11}, timestamp:'date',
  parameter:{entrypoint:'transfer', value:[{txs:[{amount:'1',token_id:'0',to_:'b'}]}]}};
test('a transfer alone or another call in the same operation is not a sale', () => {
  for (const change of [{status:'backtracked'}, {counter:4}, {hash:'other'}, {target:{address:'other'}}, {parameter:{entrypoint:'ask'}}]) {
    assert.deepEqual(matchSales([tx],[{...sale,...change}]),[]);
  }
  for (const change of [{status:'failed'},{sender:{address:'a'}},{target:{address:'other'}}]) {
    assert.deepEqual(matchSales([{...tx,...change}],[sale]),[]);
  }
  assert.deepEqual(matchSales([tx],[sale]),[{hash:'op',date:'date',buyer:'b',tokenId:'0',price:2.5}]);
});
test('never assign a batch total or offer call amount to a single work', () => {
  for (const entrypoint of ['fulfill_offer','fulfill_ask_bulk']) {
    assert.equal(matchSales([tx],[{...sale,parameter:{entrypoint}}])[0].price,null);
  }
  const batch = structuredClone(tx);
  batch.parameter.value[0].txs.push({amount:'1',token_id:'1',to_:'b'});
  assert.deepEqual(matchSales([batch],[sale]).map(s=>s.price),[null,null]);
});
