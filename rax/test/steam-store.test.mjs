import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { createRaxServer } from '../server.mjs';
import { steamAvailability, steamStore } from '../steam-store.mjs';

const details = (name='raX',id=5901310)=>Response.json({
  5901310:{success:true,data:{name,steam_appid:id}},
});
const product = ()=>new Response('<title>raX on Steam</title>');

test('a private app, a different app, a homepage or an outage keeps the playable preview',async()=>{
  for (const replies of [
    [Response.json({5901310:{success:false}})], [details('Wrong game')], [details('raX',2)],
    [details(),new Response('<title>Welcome to Steam</title>')],
    [details(),Response.redirect('https://store.steampowered.com/')],
    [details(),Response.redirect('https://store.steampowered.com/app/50/')],
    [details(),Response.redirect('https://example.org/app/5901310/raX/')],
    [details(),Response.redirect(steamStore+'raX/'),new Response('',{status:403})],
    [new Response('invalid')], [new Response('',{status:503})], [],
  ]) {
    const listed = steamAvailability(async()=>{
      if (!replies.length) throw Error('offline');
      return replies.shift();
    });
    assert.equal(await listed(),false);
    assert.equal(replies.length,0);
  }
});

test('a burst of visitors shares one check and a later visit can discover the listing',async()=>{
  const requests=[];
  let time=0;
  const replies=[Response.json({5901310:{success:false}}),details(),Response.redirect(steamStore+'raX/'),product(),
    details(),product()];
  const listed=steamAvailability(async(url,options)=>{
    requests.push(url);
    assert.ok(options.signal instanceof AbortSignal);
    assert.ok(['manual','error'].includes(options.redirect));
    return replies.shift();
  },()=>time);
  assert.deepEqual(await Promise.all([listed(),listed(),listed()]),[false,false,false]);
  assert.equal(requests.length,1);
  time+=181000;
  assert.equal(await listed(),true);
  assert.equal(await listed(),true);
  assert.deepEqual(requests.slice(2),[steamStore,steamStore+'raX/']);
  time+=181000;
  assert.equal(await listed(),true);
  assert.equal(replies.length,0);
});

test('a socket-only relay sends visitors to the main site without reading web assets',async t=>{
  const app=createRaxServer({prefix:'/rax',onlyRooms:['east'],listHandles:async()=>[],steamListed:async()=>assert.fail()});
  t.after(()=>app.close());
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const res=await fetch('http://127.0.0.1:'+app.server.address().port+'/rax/steam',{redirect:'manual'});
  assert.equal(res.status,302);
  assert.equal(res.headers.get('location'),'https://rax.ac/steam');
});

test('GET and HEAD serve a public preview until the same short link can open raX on Steam',async t=>{
  let listed=false;
  const app=createRaxServer({prefix:'/rax',listHandles:async()=>[],steamListed:async()=>listed});
  t.after(()=>app.close());
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const url='http://127.0.0.1:'+app.server.address().port+'/rax/steam';
  for (const method of ['HEAD','GET']) for (const live of [false,true]) {
    listed=live;
    const res=await fetch(url+(live?'/':'')+'?next=example.org',{method,redirect:'manual'});
    assert.equal(res.status,live?302:200);
    assert.equal(res.headers.get('referrer-policy'),'no-referrer');
    assert.equal(res.headers.get('cache-control'),'no-store');
    assert.equal(res.headers.get('location'),live?steamStore:null);
    const body=await res.text();
    if (method==='HEAD' || live) assert.equal(body,'');
    else {
      assert.match(body,/<video controls playsinline/);
      assert.match(body,/raX is coming to Steam/);
      assert.match(body,/href="https:\/\/rax\.ac\/">Play Rax/);
      assert.doesNotMatch(body,/play free|free multiplayer/i);
      assert.doesNotMatch(body,/wishlist|partner\.steamgames|review kit/i);
    }
  }
});
