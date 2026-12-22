// node rax/test/field-return-browser.mjs
// Exercise the real socket, voice file, mixer and group trip to Raxbowl.
// Only the score and the first shot of the result are set up on the host.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdir, mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { FOUNDRY, SILT } from '../partitions.mjs';
import { BLACKOUT } from '../battlefields.mjs';
import { STAGE, HZ, FRAG_LIMIT } from '../world.mjs';
import { FIELD_CALLS, FIELD_SECONDS } from '../field-calls.mjs';

const stateDir=await mkdtemp(join(tmpdir(),'rax-field-return-'));
const app=createRaxServer({stateDir,guests:false,defaultBowlMode:'focused-bowl',
  listHandles:async()=>['ivy','lee'],resolveHandleColors:async()=>null,steamListed:async()=>false,
  verifyIdentity:async token=>({handle:token,sub:'test:'+token})});
const capture=process.env.ART_CAPTURE, errors=[];
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base='http://127.0.0.1:'+app.server.address().port+'/';
  if (capture) await mkdir(capture,{recursive:true});
  browser=await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL,
    args:['--enable-gpu','--use-angle=gl','--ignore-gpu-blocklist','--autoplay-policy=no-user-gesture-required']});
  async function enter(handle,key) {
    const page=await browser.newPage({viewport:{width:960,height:540}});
    page.setDefaultTimeout(14000);
    page.on('pageerror',e=>errors.push(e.message));
    page.on('console',m=>{if (/stopped drawing|is not defined|TypeError|ReferenceError/.test(m.text())) errors.push(m.text().slice(0,165));});
    await page.route('**/*',r=>r.request().url().startsWith(base) ? r.continue() : r.abort());
    await page.addInitScript(({handle,calls,seconds})=>{
      window.acTOKEN=handle;
      window.RTCPeerConnection=undefined;
      window.calls=[];
      const start=AudioBufferSourceNode.prototype.start;
      AudioBufferSourceNode.prototype.start=function(...args) {
        const result=start.apply(this,args);
        if (Math.abs((this.buffer?.duration || 0)-calls.length*seconds)<.1 && args[2]===seconds) {
          const slot=Math.round(args[1]/seconds);
          const samples=this.buffer.getChannelData(0), rate=this.buffer.sampleRate;
          const speech=samples.subarray(slot*seconds*rate,(slot+1)*seconds*rate);
          if (speech.some(x=>Math.abs(x)>.1)) window.calls.push(calls[slot]);
        }
        return result;
      };
    },{handle,calls:Object.keys(FIELD_CALLS),seconds:FIELD_SECONDS});
    await page.goto(base+'~'+key+'?debug&grain=0&gl=1&fovea=0');
    await page.waitForFunction(()=>window.rax?.state()?.you.holding);
    await page.keyboard.press('KeyW');
    return page;
  }
  for(const [part,outcome] of [[FOUNDRY,'lost'],[SILT,'won'],[BLACKOUT,'lost'],[BLACKOUT,'won'],[FOUNDRY,'win'],[SILT,'win']]) {
    const team=outcome!=='win', key=team && part!==BLACKOUT ? part.name+'-zombies' : part.key;
    const page=await enter('ivy',key), peer=await enter('lee',key);
    const pages=[page,peer], room=app.rooms.get(key);
    await page.bringToFront();
    try {
      const m=room.match, w=m.survival;
      assert.equal(m.count,2);
      assert.equal(!!w,team);
      await page.waitForFunction(()=>window.calls.length);
      const seat=await page.evaluate(()=>window.raxDebug().seat);
      const other=seat===0 ? 1 : 0;
      if (team) {
        const players=m.seats.filter(Boolean).map(s=>s.player);
        w.wave=outcome==='won' ? 4 : 0;
        w.foes=[];
        w.start(m,players);
        await page.waitForFunction(cue=>window.calls.includes(cue),'wave'+w.wave);
        if (outcome==='lost') for(const p of players) m.damage(p.seat,100,-1);
        else for(const z of [...w.foes]) m.hitCreature(z,{...z,owner:seat,power:5},{x:0,y:0,z:1});
      } else {
        m.seats[seat].player.score=FRAG_LIMIT-1;
        await page.waitForFunction(()=>window.calls.includes('point'));
        m.damage(other,100,seat);
      }
      await page.waitForFunction(cue=>window.calls.includes(cue),outcome);
      assert.ok(m.fieldReturnAt>m.tick+HZ);
      await page.waitForTimeout(900);
      if (capture) await page.screenshot({path:join(capture,part.name+'-'+outcome+'.png')});
      await Promise.all(pages.map(p=>p.waitForFunction(key=>{
        const s=window.rax?.state();
        return s?.room===key && s.connected && s.you.seated && s.you.signedIn && !s.survival;
      },STAGE)));
      assert.equal(m.count,0);
      const bowl=app.rooms.get(STAGE).match;
      assert.equal(bowl.count,2);
      for (const {player:p} of bowl.seats.filter(Boolean)) {
        assert.ok(p.alive && p.health===100);
        assert.ok(Number.isFinite(p.x+p.y+p.z));
        assert.equal(bowl.held(p.seat)?.id?.startsWith('house-') ?? false,false);
      }
      const calls=await page.evaluate(()=>window.calls);
      assert.equal(calls.filter(name=>name===outcome).length,1);
      assert.equal(calls.at(-1),outcome);
      console.log(key,calls.join(', '),'both players back in Raxbowl');
    } catch(error) {
      console.error(key,outcome,errors,await page.evaluate(()=>[window.calls,window.rax?.state()?.room,window.raxDebug()?.audio,window.raxDebug()?.audible]));
      if (capture) await page.screenshot({path:join(capture,part.name+'-failed.png')});
      throw error;
    } finally {
      await Promise.all(pages.map(p=>p.context().close()));
    }
  }
  assert.deepEqual(errors,[]);
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}
