// Loopback only. Exercise the real game, signed control connection and HUD
// with an in-memory camera and synthetic public room and chat responses.
import assert from "node:assert/strict";
import { once, EventEmitter } from "node:events";
import { generateKeyPairSync, sign } from "node:crypto";
import { join } from "node:path";
import { setTimeout as sleep } from "node:timers/promises";
import { chromium } from "playwright-core";
import WebSocket from "ws";
import { createRaxServer } from "../../../rax/server.mjs";
import { originQuery } from "../../../rax/spectator-state.mjs";
import { connectStation, followStation } from "./follow.mjs";
import { followPlay } from "./live-presence.mjs";

const { publicKey, privateKey } = generateKeyPairSync("ed25519");
const proof = (nonce, domain) => sign(null, Buffer.from("rax:" + domain + ":" + nonce), privateKey).toString("base64");
const app = createRaxServer({
  cameraKeys: [publicKey], guests: true, oneRoom: true, listHandles: async () => [],
  resolveHandleColors: async () => null, sayFetch: async () => ({ok:false}),
  verifyIdentity: async handle => ({handle, sub: "test:" + handle}),
});
const folder = process.argv[2];
const errors = [], commands = [];
let browser, worker, camera, interval, frame, station;
try {
  await app.ready;
  app.server.listen(0, "127.0.0.1");
  await once(app.server, "listening");
  const address = "127.0.0.1:" + app.server.address().port;
  browser = await chromium.launch({channel:"chrome", args:["--autoplay-policy=no-user-gesture-required","--enable-gpu","--use-angle=gl"]});
  const page = await browser.newPage({viewport:{width:1000,height:660},hasTouch:true});
  page.on("pageerror", e => { errors.push(e.message); console.error(e.message.slice(0,150)); });
  page.on("response", response => {
    if (response.request().method() === "GET" && response.url().startsWith("http://" + address) &&
        response.status() >= 400 && response.url().includes(".mjs"))
      console.error("Missing browser module",new URL(response.url()).pathname);
  });
  await page.route("**/*", route => {
    const url = new URL(route.request().url());
    return url.host === address ? route.continue() : route.abort();
  });
  page.on("websocket", socket => socket.on("framesent", ({payload}) => {
    if (typeof payload !== "string" || !payload.startsWith("{")) return;
    const msg = JSON.parse(payload);
    if (["tv-control","say"].includes(msg.type)) commands.push(msg);
  }));
  await page.addInitScript(() => {
    window.centerURLs = [];
    window.open = url => { window.centerURLs.push(url); };
    document.addEventListener("DOMContentLoaded", () => document.getElementById("game")?.setAttribute("data-inspect-hud",""));
    const Native = WebSocket;
    window.WebSocket = class extends Native {
      constructor(url,...args) {
        super(url,...args);
        if (new URL(url).pathname.endsWith("/play")) window.gameSocket = this;
      }
    };
  });
  await page.goto("http://" + address + "/?debug", {waitUntil:"domcontentloaded"});
  await page.waitForFunction(() => window.rax?.state().connected && window.gameSocket?.readyState === 1);
  const status = text => page.waitForFunction(value => document.getElementById("rax-broadcast")?.textContent.startsWith("TikTok " + value), text, {timeout:22000});
  const shot = async (name) => {
    await page.evaluate(() => raxLook({yaw:20,pitch:0}));
    await page.waitForFunction(() => document.getElementById("game").raxStats?.hudRegions?.some(r => r.id === "tiktok"));
    await page.waitForTimeout(350);
    const region = await page.evaluate(() => {
      const {hudRegions, grid} = document.getElementById("game").raxStats;
      const r = hudRegions.find(r => r.id === "tiktok");
      return r && {...r, width:grid.width, height:grid.height};
    });
    assert.ok(region && region.x >= 0 && region.y >= 0 && region.x + region.w <= region.width && region.y + region.h <= region.height,
      JSON.stringify(region));
    if (folder) await page.screenshot({path:join(folder,name + ".png")});
    console.log(name, region.w, region.h);
  };
  const command = async text => {
    await page.keyboard.press("KeyT");
    await page.keyboard.type(text);
    await page.keyboard.press("Enter");
  };
  const point = row => page.evaluate(row => {
    const canvas = document.getElementById("game");
    const {hudRegions,grid} = canvas.raxStats;
    const box = hudRegions.find(r => r.id === "tiktok");
    const x = row === 'cancel' || row === 'open' ? box.w - 18 : box.w/2;
    const y = typeof row === 'number' && row ? box.h - (row === 2 ? 10 : 30) : 7;
    return [(box.x+x)*canvas.clientWidth/grid.width,(box.y+y)*canvas.clientHeight/grid.height];
  },row);
  const menu = opened => page.waitForFunction(opened => {
    const r = document.getElementById("game").raxStats?.hudRegions?.find(r => r.id === "tiktok");
    return r && (r.h > 30) === opened;
  },opened);
  assert.equal(await page.locator("#rax-broadcast").textContent(),"");
  let visible = false, stops = 0, launches = 0, orders = 0, releases = 0;
  const cameraStub = Object.assign(new EventEmitter(), {connected:true, send:() => {}, stop:() => { stops++; }});
  const boot = Promise.withResolvers(), installed = Promise.withResolvers(), publicCheck = Promise.withResolvers();
  let waitingForPreview = false;
  const gpu = {
    async acquire({signal,stage}) {
      orders++;
      stage("ordering");
      await sleep(2100,null,{signal});
      stage("booting");
      if (orders === 1) return sleep(30000,null,{signal});
      const aborted = new Promise((_,reject) => signal.addEventListener("abort",()=>reject(signal.reason),{once:true}));
      await Promise.race([boot.promise,aborted]);
      stage("preparing");
      await Promise.race([installed.promise,aborted]);
    },
    launch() { launches++; return cameraStub; },
    async release() { releases++; await sleep(1600); },
  };
  station = followStation({
    publish:true, gpu, demand:followPlay(),
    preflight:async () => {}, check:async () => waitingForPreview ? publicCheck.promise : visible, mark:async () => {},
  });
  worker = connectStation(station,{url:"ws://" + address + "/tv", sign:proof});
  interval = setInterval(() => station.update(),250);
  await page.evaluate(() => gameSocket.send(JSON.stringify({type:"account",accessToken:"jeffrey"})));
  await page.waitForFunction(() => rax.state().you.handle === "jeffrey" && raxDebug().player?.y < 3);
  await status("auto");
  await shot("armed");
  assert.equal(launches,0);
  await page.keyboard.down("w");
  await page.waitForTimeout(550);
  await page.keyboard.up("w");
  await status("Auto start");
  await shot("countdown");
  await status("Requesting GPU");
  await shot("ordering");
  await status("Booting GPU");
  await shot("boot-desktop");
  await page.mouse.click(...await point('cancel'));
  await status("Releasing GPU");
  await shot("release");
  await status("paused");
  assert.equal(releases,1);
  assert.equal(launches,0);
  await command("/tiktok on");
  await status("Booting GPU");
  await page.setViewportSize({width:390,height:844});
  await shot("boot-phone");
  await page.touchscreen.tap(...await point(0));
  await menu(true);
  await shot("boot-details");
  await page.touchscreen.tap(...await point(0));
  await menu(false);
  boot.resolve();
  await status("GPU setup");
  await shot("setup");
  installed.resolve();
  await status("Loading Rax");
  await shot("camera");
  assert.equal(launches,1);
  cameraStub.emit("message",{type:"encoding"});
  await status("Testing video");
  await shot("video");
  waitingForPreview = true;
  cameraStub.emit("message",{type:"feeding"});
  await status("Checking TikTok");
  await shot("checking");
  waitingForPreview = false;
  publicCheck.resolve(false);
  await status("Preview");
  await shot("preview");
  await page.touchscreen.tap(...await point('open'));
  await menu(false);
  assert.deepEqual(await page.evaluate(() => window.centerURLs),["https://livecenter.tiktok.com/producer"]);
  await page.setViewportSize({width:1000,height:660});
  await page.keyboard.press("w");
  await page.mouse.move(998,658);

  camera = new WebSocket("ws://" + address + "/play?" + originQuery + "&camera=tiktok");
  camera.on("message", raw => {
    const msg = JSON.parse(raw);
    if (!msg.cameraChallenge) return;
    const eye = {type:"tv-eye",pose:[2,3,-2,0,-15],proof:proof(msg.cameraChallenge,"tiktok")};
    camera.send(JSON.stringify(eye));
    delete eye.proof;
    frame = setInterval(() => camera.send(JSON.stringify(eye)),200);
  });
  await once(camera,"open");
  visible = true;
  cameraStub.emit("message",{type:"chat",state:"incoming"});
  await status("LIVE  chat in");
  camera.send(JSON.stringify({type:"tv-chat",user:"demo",text:"hello from TikTok"}));
  await page.waitForFunction(() => rax.state().said.some(line => line.text === "hello from TikTok"));
  await shot("live-desktop");
  await page.setViewportSize({width:390,height:844});
  await shot("live-phone");
  cameraStub.emit("message",{type:"quality",fps:21,audio:"gap"});
  const health = text => page.waitForFunction(value => document.getElementById("rax-broadcast").textContent.includes(value), text);
  await health("21 fps  Audio gap");
  await shot("live-warning");
  cameraStub.emit("message",{type:"quality",fps:30,audio:"ok"});
  await page.waitForFunction(() => !document.getElementById("rax-broadcast").textContent.includes("Audio gap"));
  await page.touchscreen.tap(...await point(0));
  await menu(true);
  await health("30 fps  Audio OK");
  await shot("controls");
  const [x,y] = await point(1);
  await page.mouse.move(x,y);
  await page.mouse.down();
  await page.mouse.move(x-12,y);
  await page.mouse.up();
  assert.equal(stops,0);
  await page.touchscreen.tap(x,y);
  await status("LIVE  /tiktok center");
  await shot("still-live");
  assert.equal(stops,1);
  visible = false;
  await status("paused");
  await shot("paused");
  assert.equal(stops,1);
  assert.equal(orders,2);
  assert.equal(releases,2);
  assert.deepEqual(commands,[false,true,false].map(enabled=>({type:"tv-control",enabled})));
  await command("/tiktok");
  await menu(true);
  await page.waitForFunction(() => document.getElementById("rax-broadcast").textContent.includes("/tiktok on"));
  app.rooms.get("origin").match.wristMode = "attached";
  await page.evaluate(() => gameSocket.send(JSON.stringify({type:"take-drone"})));
  await page.waitForFunction(() => raxDebug().seat < 0 && document.getElementById("rax-broadcast").textContent === "");
  assert.deepEqual(errors,[]);
  console.log("Private Rax broadcast controls passed");
} finally {
  clearInterval(interval);
  clearInterval(frame);
  worker?.terminate();
  camera?.terminate();
  await station?.close();
  await browser?.close();
  await app.close();
}
