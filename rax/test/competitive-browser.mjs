// Visit the non-duel stones with real controls. For both duels run
// raxette-browser.mjs with RAX_COMPETITIVE=1 and toggle RAX_ROCKET_FIGHT.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { COMPETITIVE, STAGE } from '../world.mjs';
import { tide } from '../bowl-ship.mjs';

const clock = Date.now, shift = Math.round((78-tide(clock()/1000).age)*1000);
Date.now = () => clock()+shift;
const app = createRaxServer({
  guests:false, listHandles:async()=>[], resolveHandleColors:async()=>null,
  verifyIdentity:async handle=>({handle,sub:'test:'+handle}),
});
const errors = [];
let browser;
async function enter(name, game='', film=false) {
  const page = await browser.newPage({viewport:{width:800,height:450}});
  page.on('pageerror',e=>errors.push(e.message));
  await page.route('**/*',r=>r.request().url().startsWith('http://127.0.0.1:') ? r.continue() : r.abort());
  await page.addInitScript(token=>{ window.acTOKEN=token; },name);
  // The home page, plain game links and old court links all share Origin.
  const path = game ? '~'+game : name==='visitor' ? '~'+COMPETITIVE : '';
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/'+path+'?debug&grain=0&lens=0'+(film ? '&film' : ''));
  await page.waitForFunction(()=>window.rax?.state().connected && rax.state().court);
  assert.equal(await page.evaluate(()=>raxDebug().room),STAGE);
  await page.evaluate(()=>document.querySelector('#game').setAttribute('data-inspect-hud',''));
  return page;
}

try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  browser = await chromium.launch({args:['--disable-webgl']});
  const partner = await enter('rose');
  await partner.waitForFunction(()=>rax.state().you.seated);
  const idle = await partner.evaluate(()=>rax.state());
  assert.equal(idle.court.status,'waiting');
  assert.equal(idle.notice,null);
  for (const [word,game,hint] of [['raxball','soccer','serve'],['obby','obby','obby'], ['sad-campfire','obby','obby'],
    ['flower','flower','flower'],['flying-heads','flying-heads','heads']]) {
    const page = await enter('ice',word);
    // A flower can defeat both idle players during a cold browser launch.
    // Start that camera early. The other games exercise mid-round joins.
    let watch = game==='flower' ? await enter('visitor','',true) : null;
    try {
      await page.waitForFunction(id=>document.querySelector('#game').raxStats?.hudRegions?.some(r=>r.id===id),
        hint+'-hint',{timeout:18000});
      await page.keyboard.press('KeyF');
      for (const tab of [page,partner]) await tab.waitForFunction(game=>{
        const {court,bowlScheme}=rax.state();
        return court.status==='live' && court.game===game && bowlScheme===game;
      },game,{timeout:5000});
      watch ??= await enter('visitor');
      await watch.waitForFunction(()=>rax.state().court?.status==='live');
      const state = await watch.evaluate(()=>rax.state());
      assert.equal(state.you.seated,false);
      assert.equal(state.nearby.some(p=>p.kind==='person'),false);
      assert.equal(await watch.evaluate(()=>!!raxDebug().soccer),false);
      await watch.close();
      assert.deepEqual(errors,[]);
      console.log(word,'live, spectator waiting');
    } catch (e) {
      console.error(word,await page.evaluate(()=>[rax.describe(),rax.state().court,rax.state().you]));
      throw e;
    } finally { await page.close(); }
    await partner.waitForFunction(()=>rax.state().court?.status==='interrupted' && !rax.state().bowlScheme,
      null,{timeout:5000});
    assert.deepEqual(app.scores.standings(game),[]);
  }
  assert.deepEqual(errors,[]);
} finally {
  await browser?.close();
  await app.close();
}
