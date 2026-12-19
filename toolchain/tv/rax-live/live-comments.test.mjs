import test from "node:test";
import assert from "node:assert/strict";
import { setImmediate } from "node:timers/promises";
import { runInNewContext } from "node:vm";
import { enterPublicRoom, incomingQueue, observeComments, roomBridge } from "./live-chat.mjs";
import { playComment, readComment } from "./live-voice.mjs";

const message = { type: "said", seat: -1, source: "tiktok", text: "hello" };

test("only filtered TikTok messages use local speech, with no forwarding, spam or retries", async () => {
  let t = 0;
  const calls = [],
    audio = [];
  const bridge = roomBridge({
    now: () => t,
    read: async (text) => {
      calls.push(text);
      return text;
    },
    comment: (clip) => audio.push(clip),
    decode: () => calls.push("host"),
    post: () => calls.push("post"),
    voice: () => calls.push("voice"),
  });
  for (const patch of [
    { source: undefined },
    { handle: "jeffrey" },
    { seat: 0 },
    { type: "voiced", audio: "ignore" },
    { seat: 0, type: "voiced", audio: "ignore" },
    { text: "https://example.org" },
    { text: "x".repeat(81) },
    { text: "[[x]]" },
    { text: "12345" },
    { text: "👋" },
    { text: "aaaaaa" },
  ])
    bridge({ ...message, ...patch }, 0);
  bridge(message, 0);
  await setImmediate();
  bridge({ ...message, text: "too soon" }, 0);
  t = 8500;
  bridge({ ...message, text: "Hello!" }, 0);
  bridge({ ...message, text: "hi there" }, -1);
  await setImmediate();
  assert.deepEqual(calls, ["hello", "hi there"]);
  assert.deepEqual(audio, calls);
});
test("a slow comment cannot block, overlap or follow a new host line", async () => {
  const clips = [];
  let finish;
  const bridge = roomBridge({
    read: () =>
      new Promise((resolve) => {
        finish = resolve;
      }),
    comment: (clip) => clips.push(clip),
    decode: async (url) => url,
    voice: (clip) => clips.push(clip),
  });
  bridge(message, 0);
  bridge({ type: "voiced", seat: 0, text: "line", audio: "host" }, 0);
  await setImmediate();
  assert.deepEqual(clips, []);
  finish("late");
  await setImmediate();
  assert.deepEqual(clips, []);
});
test("comments route through game output and yield to game speech", () => {
  let started = 0, stopped = 0, speaking = false;
  const output = {}, gain = { gain:{}, connect: target => assert.equal(target,output) };
  const source = { start(){ started++; }, stop(){ stopped++; }, connect: () => gain };
  const ctx = { atob, liveSpeaking: () => speaking, raxSfx: { ready: true, output, audio: {
    createBuffer: (n,len) => ({getChannelData: () => new Float32Array(len)}),
    createGain: () => gain, createBufferSource: () => source,
  } } };
  const play = runInNewContext(`(${playComment})`, ctx);
  play("AAE=");
  assert.equal(started, 1);
  speaking = true;
  play("AAE=");
  assert.equal(stopped, 1);
  assert.equal(started, 1);
});
test("the observer reads image emoji in names and comments, in order, once", () => {
  const rows = [],
    comments = [];
  let scan;
  const text = (textContent) => ({ nodeType: 3, textContent });
  const image = (alt) => ({ tagName: "IMG", alt });
  const context = {
    document: { querySelectorAll: () => rows, querySelector: () => ({}) },
    MutationObserver: class {
      constructor(fn) {
        scan = fn;
      }
      observe() {}
    },
    window: { comment: (x) => comments.push({ ...x }) },
  };
  runInNewContext(`(${observeComments})()`, context);
  const body = {
    contains: () => false,
    childNodes: [text("go "), image("🎨"), text("!")],
  };
  rows.push({
    querySelector: () => ({ childNodes: [image("🌱"), image("👋")] }),
    children: [{}, { children: [{}, body] }],
  });
  scan();
  scan();
  assert.deepEqual(comments, [{ user: "🌱👋", text: "go 🎨!" }]);
});
test("local speaker delivers nonempty bounded 48kHz PCM", async (t) => {
  try {
    const pcm = await readComment("A purple flower");
    assert.ok(
      pcm.length > 30000 && pcm.length < 576000 && pcm.length % 2 === 0,
    );
    assert.ok(pcm.some((x) => x));
  } catch (e) {
    if (e.code === "ENOENT")
      return t.skip("Local speech dependencies unavailable");
    throw e;
  }
});

test("incoming chat skips history and notices, keeps unverified names as guests and follows a new container", async (t) => {
  const { chromium } = await import("playwright-core");
  const browser = await chromium.launch({channel: "chrome", headless: true});
  t.after(() => browser.close());
  const page = await browser.newPage();
  const row = (user, body) =>
    `<div data-e2e="chat-message"><div></div><div><div data-e2e="message-owner-name">${user}</div><div>${body}</div></div></div>`;
  await page.setContent(`<main data-e2e="live-chat-container">${row("viewer","old")}</main>`);
  await page.evaluate(() => {
    window.received = [];
    window.comment = m => window.received.push(m);
  });
  await page.evaluate(observeComments);
  await page.locator("main").evaluate((root, html) => root.insertAdjacentHTML("beforeend", html),
    row("@Whistlegraph", "host") + '<div data-e2e="enter-message">joined</div>' + row("@test", ""));
  assert.equal(await page.evaluate(() => window.received.length), 1);
  await page.evaluate(() => {
    document.querySelector("main").lastElementChild.lastElementChild.lastElementChild.textContent = "hello";
  });
  await page.evaluate(html => {
    document.body.innerHTML = '<main data-e2e="live-chat-container">' + html + '</main>';
  }, row("second", "🌱".repeat(144)));
  assert.deepEqual(await page.evaluate(() => window.received), [
    {user: "Whistlegraph", text: "host"},
    {user: "test", text: "hello"},
    {user: "second", text: "🌱".repeat(140)},
  ]);
});

test("only a fresh TikTok account event supplies the host identity and its own words", () => {
  const rows = [], received = [];
  let scan;
  runInNewContext(`(${observeComments})()`, {
    document: { body: {}, querySelectorAll: () => rows },
    MutationObserver: class { constructor(fn) { scan = fn; } observe() {} },
    window: { comment: value => received.push({...value}) },
  });
  function row(id, isHistory = false, msgId = "1234567891234567890") {
    const event = {isHistory, method: "WebcastChatMessage", msgId,
      payload: {user: {id}, content: "real words"}};
    const author = {title: "rax.ac", __reactFiber$test: {return: {memoizedProps: {message:event}}}};
    const body = {contains: () => false, childNodes:[{nodeType:3, textContent:"displayed"}]};
    rows.push({querySelector: () => author, children:[{}, {children:[{},body]}]});
  }
  row("6747493538319287301", true);
  row("999");
  row("6747493538319287301");
  row("6747493538319287301"); // Same event, newly rendered row.
  row("7493858866959434757", false, "1234567891234567891");
  scan(); scan();
  assert.deepEqual(received, [
    {user:"rax.ac", text:"displayed"},
    {user:"whistlegraph", text:"real words", hostId:"6747493538319287301", commentId:"1234567891234567890"},
    {user:"rax.ac", text:"real words", hostId:"7493858866959434757", commentId:"1234567891234567891"},
  ]);
});

test("an ended room refreshes and picks up early host rows before guest markup exists", async t => {
  const { chromium } = await import("playwright-core");
  const browser = await chromium.launch({ channel: "chrome", headless: true });
  t.after(() => browser.close());
  const page = await browser.newPage();
  const events = [];
  await page.exposeFunction("comment", m => events.push(m));
  await page.addInitScript(observeComments);
  const live = "https://www.tiktok.com/@whistlegraph/live";
  let visits = 0, waits = 0;
  const ended = { LiveRoom: { liveRoomUserInfo: {
    user: { uniqueId: "whistlegraph" }, liveRoom: { status: 4 },
  } } };
  await page.route(live, route => route.fulfill({
    contentType: "text/html",
    body: ++visits === 1
      ? `<!doctype html><script id="SIGI_STATE" type="application/json">${JSON.stringify(ended)}</script>`
      : `<!doctype html><body><script>
      function row(id, msgId, isHistory, method = "WebcastChatMessage") {
        const r = document.createElement("div");
        r.dataset.e2e = "chat-message";
        const message = { isHistory, method, msgId, payload: { user: { id }, content: "verified words" } };
        r.__reactFiber$test = { memoizedProps: { message } };
        document.body.append(r);
      }
      row("6747493538319287301", "1234567890123456111", true);
      row("7493858866959434757", "1234567890123456222", false);
      row("6747493538319287301", "1234567890123456333", false);
      row("6747493538319287301", "1234567890123456444", undefined);
      row("6747493538319287301", "1234567890123456555", false, "WebcastMemberMessage");
      row("7493858866959434757", "bad-id", false);
    </script>`,
  }));
  await enterPublicRoom(page, live, async ms => {
    assert.equal(++waits, 1);
    assert.equal(ms, 4000);
  }, () => true);
  assert.equal(visits, 2);
  await page.evaluate(() => window.comment(null));
  assert.deepEqual(events, [
    { user: "rax.ac", text: "verified words", hostId: "7493858866959434757", commentId: "1234567890123456222" },
    { user: "whistlegraph", text: "verified words", hostId: "6747493538319287301", commentId: "1234567890123456333" },
    null,
  ]);
});

test("opening chat never reloads over a live socket or a stopped listener", async () => {
  let pending = true, visits = 0;
  const page = { goto: async () => { visits++; }, evaluate: async () => true };
  await enterPublicRoom(page, "local", async () => { pending = false; }, () => pending);
  assert.equal(visits, 1);
});

test("fresh join rows get one silent notice and never carry a host identity", async () => {
  const rows = [], received = [];
  let scan;
  runInNewContext(`(${observeComments})()`, {
    document:{querySelectorAll:()=>rows},
    MutationObserver:class { constructor(fn){scan=fn;} observe(){} },
    window:{comment:v=>received.push({...v})},
  });
  const enter = (id, history=false, action=1, method="WebcastMemberMessage", nickname="@Visitor") => {
    const message = {method, isHistory:history,msgId:String(9000000000000+rows.length),
      payload:{action,user:{id,nickname},content:"never read"}};
    rows.push({dataset:{e2e:"enter-message"},querySelector:()=>null,
      __reactFiber$test:{memoizedProps:{message}}});
  };
  enter("4",true);
  enter("5",false,2);
  enter("6",false,1,"WebcastChatMessage");
  enter("7",false,1,"WebcastMemberMessage",{});
  enter("8",false,1,"WebcastMemberMessage","  ");
  enter("6747493538319287301");
  enter("6747493538319287301");
  scan(); scan();
  assert.deepEqual(received,[{user:"Visitor",text:"+1 👋",join:true}]);
  let attempts=0;
  const speak = roomBridge({comment:()=>attempts++,read:()=>attempts++});
  speak({...message,text:received[0].text},0);
  await setImmediate();
  assert.equal(attempts,0);
});

test("host chat jumps the join queue without breaking the room pacing",async()=>{
  const calls=[];
  let now=0, ready=false;
  const push=incomingQueue(m=>calls.push([now,m.text]),{
    now:()=>now,enabled:()=>true,ready:()=>ready,
    wait:async ms=>{now+=ms;},
  });
  const draining=push({join:true,text:"first join"});
  push({text:"chat"});
  push({join:true,text:"next join"});
  push({hostId:"host",text:"host"});
  ready=true;
  await draining;
  assert.deepEqual(calls,[[150,"host"],[930,"chat"],[1710,"first join"],[2490,"next join"]]);
});

test("a camera outage and disabled chat discard stale notices",async()=>{
  let now=0,enabled=true;
  const push=incomingQueue(()=>assert.fail(),{now:()=>now,enabled:()=>enabled,ready:()=>now>=7000,wait:async ms=>{now+=ms;}});
  await push({join:true});
  assert.equal(now,6000);
  enabled=false;
  await push({hostId:"host",text:"no room"});
});

test("an unconfirmed join gets one spare slot, a host or confirmed arrival never repeats",async()=>{
  const calls = [];
  let now=0, submitted=false;
  const push = incomingQueue(m=>{
    calls.push(m.text);
    return () => m.text==="received";
  },{
    now:()=>now,enabled:()=>true,ready:()=>true,
    wait:async ms=>{
      now+=ms;
      if (!submitted) {
        submitted=true;
        push({hostId:"account",text:"host"});
        push({join:true,text:"received"});
      }
    },
  });
  await push({join:true,text:"lost"});
  assert.deepEqual(calls,["lost","host","lost","received"]);
});
