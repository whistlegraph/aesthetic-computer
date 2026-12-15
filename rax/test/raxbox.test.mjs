import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { fileURLToPath } from 'node:url';
import { createRaxbox } from '../box/server.mjs';
import { walker, probe, step, fit, placed, pose, stats, benchmarkPose, duration, W, D, H } from '../box/space.mjs';
import { parseSource } from '../object-language.mjs';

async function serve(t,input) {
  const server=createRaxbox(input);
  server.listen(0,'127.0.0.1');
  await once(server,'listening');
  t.after(()=>server.close());
  return (path,options)=>fetch('http://127.0.0.1:'+server.address().port+path,options);
}
test('Raxbox bookmarks open the stand-alone studio and only expose its assets', async t=>{
  const get=await serve(t);
  for(const path of ['/','/raxbox','/~model','/~goo','/~pool','/raxbox~blocks']) {
    const response=await get(path);
    assert.equal(response.status,200);
    assert.match(response.headers.get('content-security-policy'),/default-src 'self'/);
    assert.match(await response.text(),/src="\/rax\/box\/client.mjs"/);
  }
  for(const path of ['/rax/client.mjs','/rax/server.mjs','/rax/box/server.mjs','/input.lisp','/ws','/package.json'])
    assert.equal((await get(path)).status,404,path);
  assert.equal((await get('/',{method:'POST'})).status,405);
  for(const name of ['hermit','goo','blocks']) {
    const text=await (await get('/rax/examples/'+name+'.lisp')).text();
    assert.ok(parseSource(text).boxes.length);
  }
});
test('a local input is served separately from the examples', async t=>{
  const get=await serve(t,fileURLToPath(new URL('../examples/hermit.lisp',import.meta.url)));
  const goo=await get('/rax/examples/goo.lisp');
  assert.ok(goo.headers.has('X-Raxbox-Input'));
  assert.match(await goo.text(),/Bubblegum/);
  assert.match(await (await get('/input.lisp')).text(),/Hermit/i);
});
test('the walker stops against the rotated model, jumps, lands and stays inside', ()=>{
  const part=[{x:4,y:1,z:-1,w:1,h:2,d:2}];
  const boxes=placed(part,pose(fit(part),Math.PI/2));
  const body=walker(), keys=new Set(['KeyW']);
  const run=n=>{while(n--)step(body,boxes,1/120,keys);};
  run(240);
  assert.ok(Math.abs(body.z+.5+body.radius)<1e-6);
  keys.add('Space'); run(30);
  assert.ok(!body.grounded && body.y>0);
  keys.clear(); run(200);
  assert.ok(body.grounded && body.y===0);
  keys.add('KeyS'); run(340);
  assert.equal(body.z,-D+body.radius);
});
test('the probe rebounds and the benchmark reports measured frame intervals', ()=>{
  const ball=probe();
  let bounced=false;
  for(let i=0;i<300;i++) {
    step(ball,[],1/120);
    if(ball.vy>0)bounced=true;
    assert.ok(ball.y>=0 && ball.y+ball.height<=H && Math.abs(ball.x)<=W && Math.abs(ball.z)<=D);
  }
  assert.ok(bounced);
  assert.equal(benchmarkPose(duration).turn,2*Math.PI);
  assert.deepEqual(stats([20,5,5,10]),{frames:4,mean:10,p95:20,worst:20,fps:100});
});
