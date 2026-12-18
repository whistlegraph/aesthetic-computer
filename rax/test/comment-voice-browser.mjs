// Run with eSpeak NG installed. Use a loopback camera key and no external TTS.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { generateKeyPairSync, sign } from 'node:crypto';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { originQuery } from '../spectator-state.mjs';
import { localComments } from '../vox-comment.mjs';

const {privateKey,publicKey}=generateKeyPairSync('ed25519');
const readComment=localComments();
assert.ok(readComment,'install espeak-ng or set RAX_ESPEAK');
const calls=[], errors=[], clips=[], said=[], voiced=[];
const app=createRaxServer({
  guests:true, cameraKeys:[publicKey], listHandles:async()=>[], resolveHandleColors:async()=>null,
  verifyIdentity:async handle=>({handle,sub:'test:'+handle}), readComment,
  sayFetch:async()=>{calls.push('player');throw Error('No remote speech in test');},
});
let browser, camera;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const host='127.0.0.1:'+app.server.address().port;
  browser=await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL,args:['--disable-webgl']});
  const page=await browser.newPage({viewport:{width:640,height:360}});
  page.on('pageerror',e=>errors.push(e.message));
  page.on('response',r=>{if(r.url().includes('/vox/')) clips.push([r.status(),r.headers()['content-type'],r.headers()['cache-control']]);});
  await page.addInitScript(()=>{
    Object.defineProperty(navigator,'gpu',{value:undefined});
    window.acTOKEN='nova';
    window.localCount=0;
    speechSynthesis.speak=()=>window.localCount++;
  });
  await page.route('**/*',route=>route.request().url().startsWith('http://127.0.0.1:') ? route.continue() : route.abort());
  await page.goto('http://'+host+'/~origin?debug',{waitUntil:'domcontentloaded'});
  await page.waitForFunction(()=>window.raxDebug?.().seat>=0);
  await page.keyboard.press('Shift');
  await page.waitForFunction(()=>raxDebug().audible);
  await page.evaluate(()=>{
    const play=raxSfx.speech.bind(raxSfx);
    window.heard=[];
    raxSfx.speech=(buffer,mouth,options)=>{
      const voice=play(buffer,mouth,options);
      if (options?.spatial===false && options.volume===.65)
        heard.push({time:voice.began,duration:buffer.duration,mouth,peak:buffer.getChannelData(0).reduce((p,x)=>Math.max(p,Math.abs(x)),0)});
      return voice;
    };
  });
  camera=new WebSocket('ws://'+host+'/play?'+originQuery+'&camera=tiktok');
  const welcome=Promise.withResolvers();
  camera.on('message',bytes=>{
    const m=JSON.parse(bytes);
    if (m.type==='welcome') welcome.resolve(m);
    if (m.type==='said') said.push(m);
    if (m.type==='voiced') voiced.push(m);
  });
  const {cameraChallenge}=await welcome.promise;
  const proof=sign(null,Buffer.from('rax:tiktok:'+cameraChallenge),privateKey).toString('base64');
  const eye={type:'tv-eye',pose:[1,3,-2,45,-15],platforms:['tiktok']};
  function send(data) { camera.send(JSON.stringify(data)); }
  send({...eye,proof});
  send({type:'tv-chat',user:'Luna',text:'Take the blue ramp!',handle:'jeffrey',seat:1});
  await delay(780);
  send(eye);
  send({type:'tv-chat',user:'Scout',text:'Take the blue ramp!'});
  await page.waitForFunction(()=>heard.length===2,null,{timeout:12000});
  const result=await page.evaluate(()=>({heard,localCount}));
  assert.equal(result.localCount,0);
  assert.deepEqual(calls,[]);
  assert.deepEqual(errors,[]);
  assert.deepEqual(said.map(m=>m.name),['TikTok @Luna','TikTok @Scout']);
  assert.ok(said.every(m=>m.seat===-1 && !m.handle && m.source==='tiktok'));
  assert.deepEqual(voiced.map(m=>m.lineId),said.map(m=>m.lineId));
  assert.equal(new Set(voiced.map(m=>m.audio)).size,2);
  assert.deepEqual(clips,Array(2).fill([200,'audio/wav','private, no-store']));
  const [a,b]=result.heard;
  assert.ok(result.heard.every(v=>!v.mouth && v.peak>.01));
  assert.ok(b.time >= a.time+a.duration-.01);
  if(process.argv[2])await page.screenshot({path:process.argv[2]});
  console.log('Two tagged, centered, non-overlapping comments in game audio.',result.heard);
} finally {
  camera?.terminate();
  await browser?.close();
  await app.close();
}
