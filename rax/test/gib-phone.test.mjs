import assert from 'node:assert/strict';
import test from 'node:test';
import { randomBytes } from 'node:crypto';
import { once } from 'node:events';
import { createServer } from 'node:http';
import { createRaxServer } from '../server.mjs';
import { issueGibT, readGibT, issueGibPhone } from '../gib-t-ticket.mjs';

test('TV handoff streams only a signed PNG and returns the phone link for that visit', async t => {
  const key = randomBytes(32);
  const ticket = issueGibT({seat:1}, {life:2,alive:false,midlife:{kind:'air',phase:'hall',tick:1}}, key);
  const grant = readGibT(ticket,key);
  const png = Buffer.concat([Buffer.from('89504e470d0a1a0a','hex'),randomBytes(160000)]);
  let count = 0, linkGrant = grant, route='phone', returnedSize='2XL';
  const upstream = createServer(async (req,res)=>{
    count++;
    assert.equal(req.method,'POST');
    assert.equal(req.url,'/api/gib-t/'+route);
    assert.equal(req.headers.authorization,'Bearer '+ticket);
    assert.equal(req.headers.cookie,undefined);
    assert.equal(req.headers['content-type'],'image/png');
    const chunks=[];
    for await (const chunk of req) chunks.push(chunk);
    assert.deepEqual(Buffer.concat(chunks),png);
    res.writeHead(200,{'Content-Type':'application/json'});
    if(route!=='phone') return res.end(JSON.stringify({url:'https://aesthetic.computer/api/gib-t/pay/'+linkGrant+'/'+returnedSize}));
    res.end(JSON.stringify({url:'https://aesthetic.computer/api/gib-t/choose/'+issueGibPhone(linkGrant,key),expiresIn:600}));
  });
  upstream.listen(0,'127.0.0.1');
  await once(upstream,'listening');
  const app = createRaxServer({prefix:'/rax', gibKey:key, listHandles:async()=>[],
    gibPhonePost:(url,options)=>{
      assert.equal(url,'http://127.0.0.1:8888/api/gib-t/'+route);
      return fetch('http://127.0.0.1:'+upstream.address().port+new URL(url).pathname, options);
    }});
  t.after(async()=>{ await app.close(); upstream.close(); });
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const post = (token=ticket,type='image/png',path='phone')=>fetch(
    'http://127.0.0.1:'+app.server.address().port+'/rax/gib-t/'+path,{
      method:'POST',body:png,headers:{authorization:'Bearer '+token,'Content-Type':type,cookie:'unrelated=1'}});
  assert.equal((await post('bad')).status,403);
  assert.equal((await post(ticket,'text/plain')).status,400);
  assert.equal((await post(ticket,'image/png','M')).status,404);
  assert.equal(count,0);
  const ok=await post();
  assert.equal(ok.status,200);
  assert.equal(ok.headers.get('cache-control'),'private, no-store');
  const result=await ok.json();
  assert.ok(result.url.startsWith('https://aesthetic.computer/api/gib-t/choose/'));
  assert.equal(result.expiresIn,600);
  linkGrant=randomBytes(20).toString('hex');
  const wrong=await post();
  assert.equal(wrong.status,502);
  assert.deepEqual(await wrong.json(),{});
  const checkout=(size='2XL',auth=ticket)=>post(auth,'image/png','checkout/'+size);
  const gear=issueGibT({seat:1},{life:2,alive:false,midlife:{kind:'air',phase:'hall',tick:1}},key,Date.now(),'art');
  assert.equal((await checkout('OS')).status,400);
  assert.equal(gear,null);
  assert.equal((await checkout('XL',gear)).status,403);
  assert.equal((await checkout('XL','bad')).status,403);
  assert.equal(count,2);
  route='2XL';
  assert.equal((await checkout()).status,502,'wrong grant');
  linkGrant=grant;
  returnedSize='S';
  assert.equal((await checkout()).status,502,'wrong size');
  returnedSize=route;
  assert.deepEqual(await (await checkout()).json(),{url:'https://aesthetic.computer/api/gib-t/pay/'+grant+'/2XL'});
  assert.equal(count,5);
});
