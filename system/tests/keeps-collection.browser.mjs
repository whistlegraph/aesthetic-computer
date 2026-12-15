// Opt-in Chrome check against public assets, using local HTML and fixed market data.
// Run with node system/tests/keeps-collection.browser.mjs from the repo root.
import assert from 'node:assert/strict';
import { existsSync, readFileSync } from 'node:fs';
import { spawnSync } from 'node:child_process';
import { homedir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';

// Opt in on the control Mac. Only the test and its local fixtures travel.
const shell = process.env.AC_HEADLESS_SHELL;
const chooser = fileURLToPath(new URL('../../toolchain/fleet/machine.py', import.meta.url));
if (!shell && existsSync(chooser) && existsSync(join(homedir(), '.config/ac-machine/remote-keeps'))) {
  const run = spawnSync('python3', [chooser, 'keeps'], { stdio: 'inherit' });
  if (run.error) throw run.error;
  process.exit(run.status ?? 1);
}
const { chromium } = await import('playwright');
const browser = await chromium.launch(shell
  ? { executablePath: shell }
  : { channel: process.env.PLAYWRIGHT_CHANNEL || 'chrome' });
const headers = { 'access-control-allow-origin':'*' };
const contract = 'KT1Q1irsjSZ7EfUN4qHzAB2t7xLBPsAWYwBB';
const cid = 'QmagGdT6CDrEn4fMEdEQvgwRJfWaZX1Exg8kePhEgoP1J4';
const htmlBytes = Buffer.from('<!DOCTYPE html>\r\n<title>$roz · token copy</title>\n');
const hex = str => Buffer.from(str).toString('hex');
const token_info = {
  artifactUri:hex('ipfs://' + cid),
  royalties:hex(JSON.stringify({decimals:4,shares:{tz1gkf8EexComFBJvjtT1zdsisdah791KwBE:'875'}})),
};
const balances = ['roz','abc','def','gone'].map((name, i) => ({
  'account.address': ['tz1A','tz1B','tz1A','tz1burnburnburnburnburnburnburjAYjjX'][i],
  'token.tokenId': String(2+i), balance:'1', 'token.metadata.name':'$'+name,
  'token.metadata.artifactUri':'ipfs://QmOldIndexValue',
}));
try {
  for (const width of [390,1280]) {
    const ctx = await browser.newContext({ viewport:{width,height:860},serviceWorkers:'block',isMobile:width===390,hasTouch:width===390 });
    let unavailable = false, downloadFails = false, keepWrites = 0;
    const errors = [];
    ctx.on('page', page => page.on('pageerror',e => errors.push(e.message)));
    await ctx.route('**/*', route => {
      const req = route.request();
      const { hostname, pathname } = new URL(req.url());
      const html = file => route.fulfill({contentType:'text/html',path:'system/public/kidlisp.com/'+file+'.html'});
      if (pathname.endsWith('/keeps/collection.mjs')) return route.fulfill({path:'system/public/aesthetic.computer/lib/keeps/collection.mjs',contentType:'text/javascript',headers});
      if (pathname.endsWith('/keeps/token-record.mjs') || pathname.endsWith('/keeps/token-record.css')) {
        return route.fulfill({path:'system/public'+pathname,contentType:pathname.endsWith('.css')?'text/css':'text/javascript',headers});
      }
      if (hostname === 'ipfs.aesthetic.computer' && pathname === '/ipfs/' + cid) {
        return route.fulfill({body:htmlBytes,contentType:'text/html',status:downloadFails ? 502 : 200,headers});
      }
      const key = pathname.match(/\/bigmaps\/(token_metadata|metadata_locked)\/keys\/(\d+)$/);
      if (key) {
        const id = key[2];
        const value = key[1] === 'metadata_locked' ? id === '3' : {token_id:id,token_info};
        return route.fulfill({json:{key:id,value,active:true},headers,status:id==='4' ? 503 : 200});
      }
      if (req.resourceType()==='document') {
        if (hostname==='keep.kidlisp.com') return html(pathname==='/technology'?'keeps-tech':'keeps');
        if (hostname==='buy.kidlisp.com') return html('buy');
        if (pathname==='/keeps.html') return html('keeps');
        if (pathname==='/$roz') return html('index');
      }
      if (pathname==='/api/keeps-config') return route.fulfill({json:{contractAddress:'KT1Q1irsjSZ7EfUN4qHzAB2t7xLBPsAWYwBB',network:'mainnet',profile:'v11'},headers});
      if (hostname==='cdn.auth0.com' && pathname.includes('auth0-spa-js')) {
        return route.fulfill({contentType:'text/javascript',headers,body:`
          const auth = {createAuth0Client:async()=>({
            isAuthenticated:async()=>false, getTokenSilently:async()=>{throw Error('signed out')}
          })};
          if(typeof define==='function' && define.amd) define([],()=>auth);
          else window.auth0=auth;
        `});
      }
      if (pathname==='/v1/tokens/balances') return route.fulfill({json:balances,status:unavailable ? 503 : 200,headers});
      if (hostname==='data.objkt.com') return route.fulfill({json:{data:{listing_active:[
        {id:1,bigmap_key:1,seller_address:'tz1A',price_xtz:5000000,token:{name:'$abc',token_id:'3'}}
      ]}},headers});
      if (pathname.endsWith('/store-kidlisp') && req.method()==='POST') {
        if (req.frame().url().includes('/keeps.html')) keepWrites++;
        return route.abort();
      }
      // The AC runtime imports analytics modules even when telemetry is off.
      // Let the modules load while blocking telemetry and all writes.
      if (req.method()!=='GET' || (/posthog|visit-tracker|analytics/.test(req.url()) && !pathname.endsWith('.mjs'))) return route.abort();
      return route.continue();
    });
    const page = await ctx.newPage();
    page.setDefaultTimeout(20000);
    const visit = path => page.goto('https://'+path,{waitUntil:'domcontentloaded'});
    const checkWidth = async () => assert.ok(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth));
    await visit('keep.kidlisp.com/technology');
    await page.locator('#keepers-board > div').nth(1).waitFor();
    assert.equal(await page.locator('#keepers-board > div').count(),2);
    await page.locator('#token-record').getByText('Unlocked',{exact:true}).waitFor();
    await page.locator('#token-record').getByText(/8.75%/).waitFor();
    await page.locator('#choose-token').selectOption('3');
    await page.locator('#token-record').getByText('Permanently locked').waitFor();
    assert.equal(await page.locator('#open-keep').getAttribute('href'),'/$abc');
    await page.locator('#choose-token').selectOption('4');
    await page.locator('#token-record').getByText('Unavailable').first().waitFor();
    assert.equal(await page.locator('#token-record button').count(),0);
    await ctx.grantPermissions(['clipboard-read','clipboard-write'], {origin:'https://keep.kidlisp.com'});
    await page.locator('#copy-contract').click();
    assert.equal(await page.evaluate(()=>navigator.clipboard.readText()),contract);
    await checkWidth();
    await visit('buy.kidlisp.com');
    assert.equal(await page.locator('.contract-tab').getAttribute('href'),'https://keep.kidlisp.com/technology');
    await page.getByText('Holders',{exact:true}).click();
    await page.locator('.album-row').nth(1).waitFor();
    assert.equal(await page.locator('.album-row').count(),2);
    await page.locator('.album-row').first().click();
    const work = page.locator('.album-thumb').filter({hasText:'$roz'}).first();
    await work.waitFor();
    assert.equal(await work.getAttribute('href'),'https://keep.kidlisp.com/$roz');
    await checkWidth();
    await visit('buy.kidlisp.com/$abc');
    await page.locator('#modal-price').filter({hasText:/5.*XTZ/}).waitFor();
    assert.equal(await page.locator('#modal-links').getByText('View Keep').getAttribute('href'),'https://keep.kidlisp.com/$abc');
    await visit('buy.kidlisp.com/$roz');
    await page.waitForURL('https://keep.kidlisp.com/$roz',{waitUntil:'domcontentloaded'});
    await page.locator('#keep-detail-title').filter({hasText:'$roz'}).waitFor();
    const content = page.locator('#keep-detail-content');
    assert.match(await content.innerText(),/#2/);
    assert.equal(await content.getByText(/Run token file/).getAttribute('href'),'https://ipfs.aesthetic.computer/ipfs/'+cid);
    assert.equal(await page.locator('.keep-detail-contract').getAttribute('href'),'https://keep.kidlisp.com/technology');
    const save = content.getByRole('button',{name:'Download HTML'});
    downloadFails = true;
    await save.click();
    await content.getByText(/Download failed/).waitFor();
    downloadFails = false;
    const pending = page.waitForEvent('download');
    await save.click();
    const file = await pending;
    assert.equal(file.suggestedFilename(),'$roz.html');
    assert.deepEqual(readFileSync(await file.path()),htmlBytes);
    assert.ok(page.url().endsWith('/$roz'));
    await checkWidth();
    await visit('keep.kidlisp.com/kept');
    await page.getByText('$roz · #2',{exact:true}).click();
    await page.waitForURL('https://keep.kidlisp.com/$roz');
    await page.goBack();
    await page.locator('#keep-detail-overlay').waitFor({state:'hidden'});
    assert.ok(page.url().endsWith('/kept'));
    await visit('keep.kidlisp.com/$missing');
    await page.getByText(/No current holding for this code/).waitFor();
    unavailable = true;
    await visit('keep.kidlisp.com/$roz');
    await page.getByText(/Collection unavailable/).waitFor();
    unavailable = false;
    for (const host of ['lab.kidlisp.com','kidlisp.com']) {
      await visit(host+'/$roz');
      await page.locator('.monaco-editor .view-lines').filter({hasText:/fade:red-blue-black-blue-red/}).first().waitFor();
      const css = await page.evaluate(() => Array.from(document.querySelectorAll('link[rel="stylesheet"][href*="/css/"]'))
        .filter(link => new URL(link.href).origin === location.origin)
        .map(link => [new URL(link.href).pathname, !!link.sheet]));
      assert.ok(css.length > 0 && css.every(([path, loaded]) => loaded && path.startsWith('/css/')), JSON.stringify(css));
      await page.locator('#keep-tab').click();
      const frame = page.frameLocator('iframe[src*="keeps.html"]');
      await frame.locator('body').filter({hasText:/#2/}).waitFor();
      assert.match(await frame.locator('body').innerText(), /@jeffrey/);
      await frame.getByRole('button',{name:'Download HTML'}).waitFor();
      const pane = await page.locator('#keeps-iframe').boundingBox();
      assert.ok(pane.x >= 0 && pane.x + pane.width <= width, 'Keep pane must fit the viewport');
      assert.equal(await frame.getByText('Open Keep ↗').getAttribute('href'),'https://keep.kidlisp.com/$roz');
      await page.locator('#send-button.playing').waitFor({ timeout:30000 });
      await page.frameLocator('#preview-iframe').locator('canvas').first().waitFor({ state:'attached' });
      assert.equal(keepWrites,0);
    }
    assert.deepEqual(errors,[]);
    await ctx.close();
    console.log('PASS',width,'holders, listings, lock, royalty, address, byte-exact save, Back, missing code, outage, editor styles and playback');
  }
} finally { await browser.close(); }
