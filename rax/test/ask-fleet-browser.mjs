// Run with Chrome. Only loopback is allowed and all identities are fixtures.
import assert from "node:assert/strict";
import {createHash,randomBytes} from "node:crypto";
import {once} from "node:events";
import {mkdtemp,rm} from "node:fs/promises";
import {tmpdir} from "node:os";
import {join} from "node:path";
import {setTimeout as delay} from "node:timers/promises";
import {chromium} from "playwright";
import {createRaxServer} from "../server.mjs";
import {fleetWorker} from "../../aesel/src/fleet.mjs";

const dir = await mkdtemp(join(tmpdir(),"aesel-hud-"));
const token = randomBytes(32).toString("hex");
const sha256 = createHash("sha256").update(token).digest("hex");
const app = createRaxServer({guests:true,stateDir:dir,keeper:"owner",listHandles:async()=>[],
  verifyIdentity:async key=>key==="fixture" && {sub:"test:user",handle:"ada"},
  sayFetch:async()=>({ok:false}),fleet:{handles:["ada"],workers:[{name:"fixture",slots:2,sha256}]}});
let worker,running,browser;
const release = Promise.withResolvers();
try {
  await app.ready;
  app.server.listen(0,"127.0.0.1");
  await once(app.server,"listening");
  const origin = "http://127.0.0.1:"+app.server.address().port;
  const jobs = [],boards = [],outbound = [],errors = [];
  worker = fleetWorker({root:join(dir,"work"),slabHome:join(dir,"slab"),transcripts:join(dir,"logs"),slots:2,token,
    fetchImpl:(url,init)=>fetch(origin+new URL(url).pathname.slice(4),init),
    work:async job=>{
      jobs.push(job);
      await job.phase("reviewing");
      await Promise.race([release.promise,once(job.signal,"abort")]);
      await job.phase("testing");
      return {patch:"diff --git a/a b/a\n",base:"d".repeat(40),checks:4};
    }});
  running = worker.start();
  browser = await chromium.launch({channel:"chrome",args:["--enable-unsafe-swiftshader","--autoplay-policy=no-user-gesture-required"]});
  const page = await browser.newPage({viewport:{width:1050,height:640}});
  await page.route("**/*",r=>new URL(r.request().url()).origin===origin?r.continue():r.abort());
  page.on("pageerror",e=>errors.push(e.message));
  page.on("websocket",socket=>{
    socket.on("framesent",({payload})=>{
      if (typeof payload==="string" && payload.includes("private")) outbound.push(JSON.parse(payload));
    });
    socket.on("framereceived",({payload})=>{
      if (typeof payload!=="string" || !payload.includes("aesel-board")) return;
      boards.push(JSON.parse(payload).board);
    });
  });
  await page.addInitScript(()=>{
    if (window!==top) return;
    window.acTOKEN="fixture";
    sessionStorage.setItem("ac-density","2");
  });
  await page.goto(origin+"/?room=fleet-test&debug&gl=1&grain=0");
  await page.waitForFunction(()=>window.rax?.state().you?.handle?.replace(/^@/,"")==="ada",null,{timeout:15000});
  const wait = async (fn,message)=>{
    for (let n=0;n<100;n++) {
      if (fn()) return;
      await delay(60);
    }
    assert.fail(message+" "+JSON.stringify({outbound:outbound.map(o=>o.type),errors,board:boards.at(-1)}));
  };
  for (const [key,task] of [["t","aesel private radio"],["g","aesel ac private prompt"]]) {
    await page.locator("#game").focus();
    if (key==="g") await page.waitForFunction(()=>document.querySelector("#game").raxStats?.owner);
    await page.keyboard.press("Key"+key.toUpperCase());
    await page.keyboard.type(task);
    if (key==="g") await page.waitForFunction(t=>document.querySelector("#game").raxStats.promptText===t,task,{timeout:4000});
    await page.keyboard.press("Enter");
    await wait(()=>jobs.length===(key==="t"?1:2),"no private ask from "+key);
  }
  assert.deepEqual(outbound.map(o=>o.type),["aesel","aesel"]);
  assert.deepEqual(jobs.map(j=>[j.project,j.task]),[["rax","private radio"],["ac","private prompt"]]);
  await wait(()=>boards.at(-1)?.asks.filter(a=>a.status==="reviewing").length===2,"missing reviewing rows");
  assert.ok(boards.at(-1).asks.every(a=>a.prox && a.id.length===6));
  assert.doesNotMatch(JSON.stringify(boards),/private/);
  assert.doesNotMatch(await page.evaluate(()=>JSON.stringify(sessionStorage)),/private/);
  const capture = async label=>{
    await page.evaluate(()=>new Promise(done=>requestAnimationFrame(()=>requestAnimationFrame(()=>done()))));
    if (process.env.ART_CAPTURE) await page.screenshot({path:process.env.ART_CAPTURE+"."+label+".png"});
  };
  await capture("parallel");
  await page.setViewportSize({width:390,height:690});
  await capture("compact");
  release.resolve();
  await wait(()=>boards.at(-1)?.asks.filter(a=>a.status==="ready").length===2,"missing ready rows");
  await capture("ready");
  assert.deepEqual(errors,[]);
  console.log("Private RAX chat and build input, two live proxes, two ready patches.");
} finally {
  release.resolve();
  worker?.close();
  await running;
  await browser?.close();
  await app.close();
  await rm(dir,{recursive:true,force:true});
}
