// Run with Chrome. Serve the built input worker and real prompt from disk,
// supply a fixture session, and keep all other HTTP and socket traffic local.
import assert from "node:assert/strict";
import {readFile} from "node:fs/promises";
import {extname,join,resolve} from "node:path";
import {fileURLToPath} from "node:url";
import {chromium} from "playwright";
import {verifyDiskWorker} from "../scripts/disk-worker-integrity.mjs";

const system = fileURLToPath(new URL("../",import.meta.url));
const root = join(system,"public");
const {filename} = await verifyDiskWorker(system);
const origin = "https://aesthetic.computer";
const token = "fixture-code-0123456789";
const who = {handle:"ada",sub:"test:ada",email_verified:true};
const requests = [],leaks = [],errors = [];
const prefix = "fixture cursor";
const patch = "diff --git a/system/piece b/system/piece\n";
const other = {id:"1aad364efcb731c7",project:"rax",prox:"zomi",status:"reviewing"};
const ask = {id:"4904dfde3d1bd842",project:"ac",prox:"befino",status:"working"};
const browser = await chromium.launch({channel:"chrome",args:["--enable-unsafe-swiftshader","--disable-background-networking"]});
try {
  const page = await browser.newPage({viewport:{width:1000,height:650},serviceWorkers:"block"});
  page.setDefaultTimeout(15000);
  await page.routeWebSocket("**/*",socket=>socket.close());
  await page.route("**/*",async route=>{
    const request = route.request(),url=new URL(request.url()),path=url.pathname;
    const reply=(status,body,contentType="application/json")=>route.fulfill({status,body,contentType});
    if (url.origin===origin && path==="/rax/aesel/work") {
      assert.equal(request.headers().authorization,"Bearer "+token);
      const body = request.postDataJSON();
      requests.push(body?.line || "GET");
      const download = body?.line==="patch 4904df";
      const asks = requests.includes(prefix) ? [ask,other] : [other];
      return reply(200,JSON.stringify({board:{asks,online:2,active:asks.length,waiting:0},
        ...(body && {ask}),...(download && {patch})}));
    }
    if (decodeURIComponent(request.url()).replaceAll("+"," ").includes(prefix) || request.postData()?.includes(prefix))
      leaks.push(path);
    if (url.origin!==origin || path.startsWith("/api/")) return reply(404,"{}");
    if (path==="/prompt") return reply(200,await readFile(join(root,"index.html")),"text/html");
    const alias = /^\/(?:disks|lib|dep|fonts|cursors|art|systems)\//.test(path);
    const file = resolve(root,(alias?"./aesthetic.computer":".")+decodeURIComponent(path));
    if (!file.startsWith(root+"/")) return reply(404,"{}");
    const bytes = await readFile(file).catch(()=>null);
    const types={".mjs":"application/javascript",".js":"application/javascript",".svg":"image/svg+xml",".css":"text/css",
      ".woff2":"font/woff2",".woff":"font/woff",".html":"text/html",".json":"application/json",".png":"image/png",".wasm":"application/wasm"};
    return bytes ? reply(200,bytes,types[extname(file)]||"application/octet-stream") : reply(404,"{}");
  });
  page.on("pageerror",error=>errors.push(error.message));
  page.on("console",entry=>{if (entry.text().includes(token.slice(0,20))) leaks.push("login");});
  await page.goto(origin+"/prompt?workerbundle=1",{waitUntil:"domcontentloaded"});
  await page.waitForFunction(()=>window.acGetState?.()?.piece==="prompt" && window.acWORKER_BUNDLE?.ready);
  assert.equal(await page.evaluate(()=>window.acWORKER_BUNDLE.filename),filename);
  const current = page.waitForRequest(r=>r.url()===origin+"/rax/aesel/work" && r.method()==="GET");
  await page.evaluate(({who,token})=>{
    window.acTOKEN=token;
    window.acUSER=who;
    window.auth0Client={getUser:async()=>who,getTokenSilently:async()=>token};
    window.acDISK_SEND({type:"session:started",content:{user:who}});
  },{who,token});
  await current;
  const submit = async line=>{
    const response = page.waitForResponse(r=>r.url()===origin+"/rax/aesel/work" && r.request().method()==="POST");
    await page.keyboard.type("aesel "+line,{delay:18});
    await page.keyboard.press("Enter");
    assert.equal((await response).status(),200);
    await page.waitForTimeout(300);
  };
  await submit(prefix);
  assert.deepEqual(requests.filter(command=>command!=="GET"),[prefix]);
  assert.equal(await page.evaluate(word=>JSON.stringify([localStorage,sessionStorage]).includes(word),prefix),false);
  if (process.env.ART_CAPTURE) await page.screenshot({path:process.env.ART_CAPTURE+".desktop.png"});
  await page.setViewportSize({width:385,height:730});
  await page.waitForTimeout(500);
  if (process.env.ART_CAPTURE) await page.screenshot({path:process.env.ART_CAPTURE+".phone.png"});
  ask.status="ready";
  const capture = page.waitForEvent("download");
  await submit("patch 4904df");
  const download = await capture;
  assert.equal(download.suggestedFilename(),"aesel-ac-4904df.patch");
  assert.equal(await readFile(await download.path(),"utf8"),patch);
  assert.deepEqual(leaks,[]);
  assert.deepEqual(errors,[]);
  console.log("The bundled prompt submitted privately, showed both projects and downloaded the patch.");
} finally { await browser.close(); }
