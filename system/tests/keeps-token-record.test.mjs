import test from 'node:test';
import assert from 'node:assert/strict';
import { loadTokenRecord, royaltyShares } from '../public/aesthetic.computer/lib/keeps/token-record.mjs';
import { V11 } from '../public/aesthetic.computer/lib/keeps/collection.mjs';

const artist = 'tz1gkf8EexComFBJvjtT1zdsisdah791KwBE';
const second = 'tz1fEjGQrEE2LXNKqcpTYAJV16pbbFpLeNyd';
const cid = 'QmagGdT6CDrEn4fMEdEQvgwRJfWaZX1Exg8kePhEgoP1J4';
const bytes = s => Buffer.from(s).toString('hex');
const royalty = (shares, decimals = 4) => bytes(JSON.stringify({decimals, shares}));
const fields = {artifactUri:bytes('ipfs://' + cid), royalties:royalty({[artist]:'900',[second]:'100'})};
const key = (token_info, id = '2') => ({active:true, key:id, value:{token_id:id, token_info}});

test('read the shares in the token, preserving recipients and fractional percentages', () => {
  assert.deepEqual(royaltyShares(fields.royalties), [
    {address:artist,percent:'9%'}, {address:second,percent:'1%'}
  ]);
  assert.deepEqual(royaltyShares(royalty({[artist]:125})), [{address:artist,percent:'1.25%'}]);
  assert.deepEqual(royaltyShares(royalty({[artist]:1}, 0)), [{address:artist,percent:'100%'}]);
  assert.deepEqual(royaltyShares(royalty({})), []);
  for (const invalid of [null, '8', 'gg', 'ff', bytes('broken'), royalty({bad:100}),
    royalty({[artist]:'-1'}), royalty({[artist]:1}, -2), royalty({[artist]:5001,[second]:5000})]) {
    assert.equal(royaltyShares(invalid), null);
  }
});

test('use matching active v11 keys, including token 0 and an explicit false lock', async t => {
  t.mock.method(globalThis, 'fetch', async url => {
    assert.ok(url.startsWith('https://api.tzkt.io/v1/contracts/' + V11 + '/bigmaps/'));
    assert.ok(url.endsWith('/keys/0'));
    return Response.json(url.includes('metadata_locked') ? {key:'0',active:true,value:false} : key(fields, '0'));
  });
  const r = await loadTokenRecord(0);
  assert.equal(r.locked, false);
  assert.equal(r.artifact.url, 'https://ipfs.aesthetic.computer/ipfs/' + cid);
  assert.equal(r.shares.length, 2);
  await assert.rejects(loadTokenRecord('../2'), /Invalid/);
});

test('a failed lock read never becomes unlocked, and a failed file read does not hide the lock', async t => {
  let lockFails = true;
  t.mock.method(globalThis, 'fetch', async url => {
    const lock = url.includes('metadata_locked');
    if (lock === lockFails) return new Response('', {status:503});
    return Response.json(lock ? {key:2,active:true,value:true} : key(fields));
  });
  const r = await loadTokenRecord(2);
  assert.equal(r.locked,null);
  assert.ok(r.artifact);
  lockFails = false;
  assert.deepEqual(await loadTokenRecord(2), {locked:true,shares:null,artifact:null});
});

test('ignore stale keys, mismatched tokens, previews and non-file URIs', async t => {
  let metadata;
  t.mock.method(globalThis, 'fetch', async url => Response.json(url.includes('metadata_locked')
    ? {key:2,active:false,value:false} : metadata));
  for (metadata of [key(fields, '3'), {...key(fields),active:false}, {...key(fields,'3'),key:'2'},
    key({displayUri:fields.artifactUri}), key({artifactUri:bytes('https://example.org')}),
    key({artifactUri:bytes('ipfs://' + cid + '/other')})]) {
    const record = await loadTokenRecord('2');
    assert.equal(record.artifact,null);
    assert.equal(record.locked,null);
  }
});
