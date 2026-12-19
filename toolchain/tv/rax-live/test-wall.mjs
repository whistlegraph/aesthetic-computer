// An isolated Chromium process and synthetic conversations. No live accounts,
// copied profiles, remote resources or requests to any platform.
import { chromium } from "playwright-core";
import { fileURLToPath } from "node:url";
import { resolve, join } from "node:path";
import { readFile, mkdir } from "node:fs/promises";
import assert from "node:assert/strict";
import { destinations, services } from "./wall/layout.mjs";

const directory=fileURLToPath(new URL("./wall/",import.meta.url));
const fixture=process.argv[2], out=process.argv[3];
if (!fixture) throw Error("Expected a local portrait MP4");
if (out) await mkdir(out,{recursive:true,mode:0o700});
const video=await readFile(resolve(fixture));
const context=await chromium.launchPersistentContext("",{
  executablePath:process.env.RAX_WALL_CHROMIUM || "/usr/bin/chromium-browser",
  headless:false,chromiumSandbox:true,viewport:null,
  args:["--ozone-platform=x11","--host-resolver-rules=MAP * ~NOTFOUND","--disable-background-networking","--disable-extensions-except="+directory,"--load-extension="+directory,
    "--autoplay-policy=no-user-gesture-required","--mute-audio","--disable-dev-shm-usage"]
});
const sample=[
 [["@moss","How do I get to the shop?"],["@robin","Follow the blue arch"]],
 [["@fern","I can see the whole Bowl"],["@echo","That landing!"]],
 [["@alba","Where are we going next?"],["@lark","Back to the water"]]
];
const input='<textarea data-e2e="comment-input" data-a-target="chat-input" placeholder="Chat from this account"></textarea>';
const chatCss='<style>body{margin:0;background:#101018;color:white;font:18px system-ui}textarea{width:90%;color:white;background:#222133;padding:12px}p{padding:10px}iframe{width:100%;height:400px}</style>';
const chat=chatCss+sample[0].map(([name,body])=>'<yt-live-chat-text-message-renderer><p><b id="author-name">'+name+'</b> <span id="message">'+body+'</span></p></yt-live-chat-text-message-renderer>').join("")+'<div role="textbox" id="input" contenteditable="true">Draft</div>';
const layouts=[
 '<div id="count"><span class="view-count">24 watching now</span></div><ytd-live-chat-frame id="chat" style="display:block"><iframe id="chatframe" src="/live_chat"></iframe></ytd-live-chat-frame>',
 '<span data-a-target="animated-channel-viewers-count">12</span><div class="stream-chat">'+sample[1].map(([name,body])=>'<p class="chat-line__message"><b class="chat-author__display-name">'+name+'</b> <span class="text-fragment">'+body+'</span></p>').join("")+input+'</div>',
 '<section><span>Viewers · 31</span><div data-e2e="live-chat-container">'+sample[2].map(([name,body])=>'<p data-e2e="chat-message"><b data-e2e="message-owner-name">'+name+'</b> <span data-e2e="message-content">'+body+'</span></p>').join("")+'</div>'+input+'</section>'
];
const paths=destinations("testvideo01");
const errors=[];
context.on("page",page=>page.on("pageerror",e=>errors.push(e.message.slice(0,120))));
await context.route("**/*",async route=>{
  const url=new URL(route.request().url());
  const index=paths.findIndex(path=>new URL(path).origin===url.origin);
  if(index<0)return route.abort();
  if(url.pathname==="/game.mp4")return route.fulfill({contentType:"video/mp4",body:video});
  const body=url.pathname==="/live_chat"?chat:
    '<!doctype html><meta charset="utf-8"><title>'+services[index]+' · local rehearsal</title>'+chatCss+
    '<main style="transform:translate(0,0);overflow:hidden"><video muted playsinline loop autoplay width=242 src="/game.mp4"></video></main>'+layouts[index];
  return route.fulfill({contentType:"text/html",body});
});
try {
  const worker=context.serviceWorkers()[0] || await context.waitForEvent("serviceworker",{timeout:9000});
  console.log("Installed extension",await worker.evaluate(()=>chrome.runtime.getManifest().name));
  const pages=[];
  for(const url of paths) {
    const open=context.waitForEvent("page",{timeout:6000});
    await worker.evaluate(url=>chrome.windows.create({type:"popup",width:578,height:978,url:"about:blank"}).then(()=>true),url);
    const page=await open;
    await page.goto(url,{waitUntil:"domcontentloaded"});
    pages.push(page);
  }
  for(const [i,page] of pages.entries()){
    const host=page.locator("#rax-live-wall");
    const rows=host.locator(".line");
    await page.waitForFunction(()=>document.querySelector("video")?.videoWidth || document.querySelector("video")?.error,null,{timeout:4500});
    console.log(services[i],await page.evaluate(()=>({video:document.querySelector("video")?.videoWidth,error:document.querySelector("video")?.error?.code, overlay:!!document.querySelector("#rax-live-wall")})));
    await host.locator("#reply").waitFor({state:"visible",timeout:3000});
    await page.waitForFunction(()=>document.getElementById("rax-live-wall")?.shadowRoot?.querySelectorAll(".line").length===2,null,{timeout:4000});
    assert.equal(await host.locator(".brand").textContent(),services[i]);
    assert.equal(await host.locator(".stat span").innerText(),["24","12","31"][i]);
    assert.equal(await rows.count(),2);
    assert.ok((await rows.last().innerText()).includes(sample[i][1][1]));
    assert.equal(await page.locator("[data-rax-video]").count(),1);
    const box=await page.locator("video").boundingBox();
    const [width,height]=await page.evaluate(()=>[innerWidth,innerHeight]);
    assert.ok(Math.abs(box.width-width)<2 && Math.abs(box.height-height)<2 && box.x===0 && box.y===0);
    if(out)await page.screenshot({path:join(out,services[i]+".png")});
    await host.locator("#reply").click();
    await page.locator("[data-rax-native]").waitFor({timeout:2200});
    const editor=i ? page.locator("textarea") : page.frameLocator("#chatframe").locator("#input");
    await editor.fill("Local unsent draft");
    await host.locator("#reply").click();
    assert.equal(await page.locator("[data-rax-native]").count(),0);
    await host.locator("#reply").click();
    assert.equal(await editor.evaluate(el=>el.value||el.innerText),"Local unsent draft");
    await host.locator("#page").click();
    assert.equal(await page.locator("[data-rax-video]").count(),0);
    await host.locator("#page").click();
    await page.locator("[data-rax-video]").waitFor();
    console.log(services[i],width,height,"native chat preserves draft");
  }
  const normal=await context.newPage();
  await normal.goto(paths[0].split('#')[0]);
  await normal.waitForTimeout(900);
  assert.equal(await normal.locator("#rax-live-wall").count(),0);
  console.log("Regular tabs unchanged");
  assert.deepEqual(errors,[]);
} catch(error) {
  console.error("Local test page errors",errors);
  throw error;
} finally {await context.close();}
