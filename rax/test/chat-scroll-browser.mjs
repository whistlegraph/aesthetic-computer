// Send chat down a real local room socket, without generating speech.
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {chromium} from 'playwright';
import {createRaxServer} from '../server.mjs';

const app=createRaxServer({guests:true,listHandles:async()=>[],
  verifyIdentity:async handle=>({handle,sub:'local:'+handle}),resolveHandleColors:async()=>null});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  browser=await chromium.launch({args:['--disable-webgl','--host-resolver-rules=MAP * ~NOTFOUND, EXCLUDE 127.0.0.1']});
  const p=await browser.newPage({viewport:{width:840,height:540},hasTouch:true});
  p.setDefaultTimeout(8000);
  const errors=[];
  p.on('pageerror',e=>{ errors.push(e.message); console.error(e.stack?.slice(0,250)); });
  await p.addInitScript(()=>{
    Object.defineProperty(navigator,'gpu',{value:undefined});
    window.acTOKEN='sky';
  });
  await p.route(/\/view\.mjs\?v=/,async route=>{
    const res=await route.fetch();
    const body=(await res.text()).replace('if (!slot) chatVoxBoxes = [];',`
      window.chatFrame={shown:!!slot,open:chat.open,text:chat.text,cursor:chat.cursor,
        lines:page.map(r=>r.line.text), count:chat.scroll?.older.length};
      if (!slot) chatVoxBoxes = [];`);
    await route.fulfill({response:res,body});
  });
  await p.goto('http://127.0.0.1:'+app.server.address().port+'/?debug');
  await p.waitForFunction(()=>window.raxDebug?.().seat>=0 && raxDebug().player?.x!=null);
  const room=[...app.rooms.values()].find(r=>r.sessions.size);
  const {ws}=room.sessions.values().next().value;
  const say=n=>room.send(ws,{type:'said',seat:1,handle:n%2?'skyler':'bird',text:'Lap '+n+' at the bowl'});
  for(let i=1;i<=60;i++) say(i);
  const waitLine=n=>p.waitForFunction(n=>window.chatFrame?.shown && chatFrame.lines[0]==='Lap '+n+' at the bowl',n);
  const press=key=>p.keyboard.press(key);
  await waitLine(60);
  await press('Enter');
  await p.waitForFunction(()=>chatFrame.open && chatFrame.count===52 && chatFrame.shown);
  await p.mouse.wheel(0,-96);
  await waitLine(57);
  await p.keyboard.type('still here');
  await press('Home');
  await p.waitForFunction(()=>chatFrame.text==='still here' && chatFrame.cursor===0);
  say(61);
  await p.waitForFunction(()=>chatFrame.count===53);
  await waitLine(57);
  await press('PageUp');
  await p.waitForFunction(()=>chatFrame.lines[0]!=='Lap 57 at the bowl' && chatFrame.shown);
  if (process.env.CHAT_CAPTURE) await p.screenshot({path:process.env.CHAT_CAPTURE});
  await press('End');
  for (let i=0;i<10;i++) await press('Backspace');
  await press('Enter');
  await p.waitForFunction(()=>!chatFrame.open);
  await press('KeyT');
  await waitLine(61);
  await p.waitForFunction(()=>chatFrame.open);
  await press('Home');
  await p.waitForFunction(()=>chatFrame.shown && chatFrame.lines.at(-1)==='Lap 1 at the bowl');
  await press('End');
  await waitLine(61);
  await p.setViewportSize({width:390,height:700});
  await p.waitForFunction(()=>document.querySelector('#game').clientWidth===390 && chatFrame.shown);
  const cdp=await p.context().newCDPSession(p);
  for(const [type,y] of [['touchStart',220],['touchMove',348],['touchEnd',0]]) {
    await cdp.send('Input.dispatchTouchEvent',{type,touchPoints:y?[{x:84,y}]:[]});
  }
  await p.waitForFunction(()=>chatFrame.shown && chatFrame.open && chatFrame.lines[0]!=='Lap 61 at the bowl');
  await press('End');
  await waitLine(61);
  assert.deepEqual(errors,[]);
  console.log('Chat wheel, anchoring, text editing, paging, jump, reopen and touch passed.');
} finally {
  await browser?.close();
  await app.close();
}
