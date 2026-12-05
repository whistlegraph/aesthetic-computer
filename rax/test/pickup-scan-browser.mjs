// Walk up to stock furniture and sight each loose item / vehicle over the normal client connection.
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {chromium} from 'playwright';
import {createRaxServer} from '../server.mjs';
import {STAGE} from '../world.mjs';
import {chalkFor,nadesFor} from '../armory.mjs';
import {WHEEL_BAYS} from '../monowheel.mjs';
const app=createRaxServer({guests:true,listHandles:async()=>[]});let browser;
try {
  await app.ready;app.server.listen(0,'127.0.0.1');await once(app.server,'listening');
  browser=await chromium.launch({channel:'chrome',args:['--enable-unsafe-webgpu']});
  const page=await browser.newPage({viewport:{width:760,height:460}});
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?debug&grain=0',{waitUntil:'domcontentloaded'});
  await page.waitForFunction(()=>window.raxDebug?.().player,null,{timeout:18000});
  const seat=await page.evaluate(()=>raxDebug().seat),match=app.rooms.get(STAGE).match;
  const stock=[...chalkFor(STAGE),...nadesFor(STAGE),...WHEEL_BAYS];
  for(const o of stock){
    const player=match.seats[seat].player,it=match.items.get(o.id),z=o.z+2.6;
    Object.assign(player,{x:o.x,y:1.7,z,vx:0,vy:0,vz:0,onGround:true});player.life++;
    await page.waitForFunction(({x,z})=>Math.hypot(raxDebug().player.x-x,raxDebug().player.z-z)<.15,{x:o.x,z});
    const center=(it?.y||0)+(o.item==='throw'?.14:o.item==='chalk'?.07:o.id.startsWith('monowheel')?.28:.14);
    await page.evaluate(pitch=>raxLook({yaw:180,pitch}),Math.atan2(center-1.7,2.6)*180/Math.PI);
    await page.waitForFunction(id=>raxDebug().focus===id,o.id,{timeout:5000}).catch(async err=>{
      throw Error(o.id+' '+JSON.stringify(await page.evaluate(()=>({focus:raxDebug().focus,pos:raxDebug().player})))+' '+err.message);
    });
    assert.equal(await page.evaluate(()=>raxDebug().focus),o.id);
  }
  console.log('Real approach scan: chalk, three grenades, both monowheels and skateboard.');
}finally{await browser?.close();await app.close();}
