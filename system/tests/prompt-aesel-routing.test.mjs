import test from "node:test";
import assert from "node:assert/strict";
import { halt } from "../public/aesthetic.computer/disks/prompt.mjs";
import { boot } from "../public/aesthetic.computer/disks/aesel.mjs";

async function run(t, text, iframe = false) {
  const links = [];
  t.mock.method(globalThis, "fetch", async () => Response.json({}));
  const handled = await halt({
    text: { capitalize: word => word },
    system: { prompt: { input: { text } } },
    net: { iframe },
    store: {},
    jump: url => links.push(url),
    send(message) {
      if (message.type === "post-to-parent") links.push(message.content);
    },
    load: () => assert.fail("Aesel should open externally"),
  }, text);
  assert.equal(handled, true);
  return links;
}

for (const command of ["aesel", "Aesel", "aesel:hd", "aesel~tui", "cli", "terminal"]) {
  test(`${command} opens only the Aesel site`, async t => {
    assert.deepEqual(await run(t, command), ["out:https://aesel.app"]);
  });
}

test("embedded Aesel links open through the parent", async t => {
  assert.deepEqual(await run(t, "aesel", true), [
    { type: "openExternal", url: "https://aesel.app" },
  ]);
});

test("legacy piece jumps forward to the prompt without passing user text", () => {
  const jumps = [];
  boot({ params: ["hello"], colon: ["hd"], jump: url => jumps.push(url) });
  assert.deepEqual(jumps, ["prompt~aesel~!autorun"]);
});

test("the Aesel address only prefills a request", () => {
  const jumps = [];
  boot({ params: ["rax","repair","jump"], jump: url => jumps.push(url) });
  assert.deepEqual(jumps, ["prompt~aesel rax repair jump"]);
});

test("a signed-out request stays private and asks for sign-in", async t => {
  const notes = [];
  t.mock.method(globalThis,"fetch",()=>assert.fail("no network"));
  assert.equal(await halt({notice:note=>notes.push(note)}, "Aesel fix @amy's wheel"),true);
  assert.deepEqual(notes,["Sign in with an AC handle"]);
  assert.equal(fetch.mock.callCount(),0);
});

test("a prompt ask goes directly to the coordinator, skipping the helper and prompt log", async t => {
  const calls = [];
  const ask = {id:"1234567890abcdef",project:"ac",prox:"niki",status:"queued"};
  t.mock.method(globalThis,"fetch",async (url,options)=>{
    calls.push([url,options]);
    return Response.json({ask,board:{waiting:1,active:0,asks:[ask]}});
  });
  const input = {text:" Aesel fix @amy's ~ key ",blank(){this.text="";},clearUserText(){}};
  const api = {user:{sub:"person"},handle:()=>"amy",authorize:async()=>"token",system:{prompt:{input}}};
  assert.equal(await halt(api,input.text),true);
  assert.equal(calls.length,1);
  const [[url,options]] = calls;
  assert.equal(url,"/rax/aesel/work");
  assert.equal(options.headers.Authorization,"Bearer token");
  assert.equal(options.redirect,"error");
  assert.equal(options.cache,"no-store");
  const body = JSON.parse(options.body);
  assert.deepEqual(body,{line:"fix @amy's ~ key",request:body.request});
  assert.match(body.request,/^[a-f0-9]{32}$/);
  assert.equal(input.text,"");
});
