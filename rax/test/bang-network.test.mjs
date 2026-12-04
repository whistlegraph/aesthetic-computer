import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL, STAGE } from '../world.mjs';

async function until(check) {
  const limit = Date.now() + 8000;
  while(Date.now() < limit) {
    const result = check();
    if (result) return result;
    await delay(8);
  }
  assert.fail('No authoritative bang snapshot');
}

test('two sockets agree on an ordinary bang throw, player damage, balloon pop and slot return', async () => {
  const dir = await mkdtemp(join(tmpdir(),'rax-bang-wire-'));
  const app = createRaxServer({guests:true,stateDir:dir,listHandles:async()=>[]});
  const sockets = [];
  try {
    await app.ready;
    app.server.listen(0,'127.0.0.1');
    await once(app.server,'listening');
    async function joinStage() {
      const ws = new WebSocket('ws://127.0.0.1:'+app.server.address().port+'/play?room='+STAGE+'&protocol='+PROTOCOL);
      sockets.push(ws);
      const peer = {ws,frames:new Map()};
      ws.on('message',raw=>{
        const msg=JSON.parse(raw);
        if(msg.type==='welcome') peer.seat=msg.seat;
        if(msg.type==='snapshot') peer.frames.set(msg.tick,msg);
      });
      await until(()=>peer.seat>=0 && peer.frames.size);
      return peer;
    }
    const one=await joinStage(), two=await joinStage(), m=app.rooms.get(STAGE).match;
    const bomb=m.items.get('house-nade-bang');
    Object.assign(m.seats[one.seat].player,{x:bomb.x,z:bomb.z+1.45});
    let seq=0;
    const use=(yaw,pitch)=>one.ws.send(JSON.stringify({type:'input',commands:[{seq:++seq,yaw,pitch,use:true,fwd:0,right:0,buttons:0}]}));
    use(180,-24);
    await until(()=>bomb.holder===one.seat);
    // Put the thrower within range of the dispenser and send a normal release there.
    Object.assign(m.seats[one.seat].player,{x:0,z:4.3,y:1.7});
    const balloon=await until(()=>m.balloons.balls.find(b=>b.tethered && b.r>.35));
    Object.assign(m.seats[two.seat].player,{x:1.5,z:8,y:1.7});
    use(0,-12);
    const frame=await until(()=>[...one.frames.values()].find(s=>two.frames.has(s.tick) && s.nadeEffects?.some(f=>f.effect==='bang') && s.events.some(e=>e.type==='balloonpop' && e.balloon===balloon.id)));
    const other=two.frames.get(frame.tick);
    assert.deepEqual(frame.nadeEffects,other.nadeEffects);
    assert.deepEqual(frame.events,other.events);
    assert.deepEqual(frame.players[two.seat],other.players[two.seat]);
    assert(frame.players[two.seat].health<100);
    assert(!frame.balloons.some(b=>b.id===balloon.id));
    const restored=await until(()=>[...one.frames.values()].find(s=>s.tick>frame.tick && s.items.some(i=>i.id===bomb.id && i.y===bomb.shelf && !i.away) && two.frames.has(s.tick)));
    assert.deepEqual(restored.items,two.frames.get(restored.tick).items);
  } finally {
    for(const ws of sockets) ws.terminate();
    await app.close();
    await rm(dir,{recursive:true,force:true});
  }
});
