import assert from "node:assert/strict";
import { resolveFunctionName } from "../lith/route-resolution.mjs";

function run() {
  assert.equal(resolveFunctionName("news", undefined), "news");
  assert.equal(resolveFunctionName("news", "posts"), "news-api");
  assert.equal(resolveFunctionName("news", "submit"), "news-api");
  assert.equal(resolveFunctionName("news", "new"), "news");
  assert.equal(resolveFunctionName("news", "report"), "news");
  assert.equal(resolveFunctionName("news", "nwhh"), "news");
  assert.equal(resolveFunctionName("news", ["nwhh"]), "news");
  assert.equal(resolveFunctionName("news", "item/abcd"), "news");
  assert.equal(resolveFunctionName("news", "toll"), "news-toll");
  assert.equal(resolveFunctionName("chat", "messages"), "chat-messages");
  assert.equal(resolveFunctionName("verify-password"), "verify-builds-password");
  assert.equal(resolveFunctionName("ff1", "proxy/status", { "ff1-proxy": true }), "ff1-proxy");
  const aesel = { "aesel-inference": true, "aesel-checkout": true };
  assert.equal(resolveFunctionName("aesel-inference", undefined, aesel), "aesel-inference");
  assert.equal(resolveFunctionName("easel-inference", undefined, aesel), "aesel-inference");
  assert.equal(resolveFunctionName("easel-checkout", undefined, aesel), "aesel-checkout");
  assert.equal(resolveFunctionName("easel-nothing", undefined, aesel), "easel-nothing");

  console.log("✅ lith route resolution tests passed");
}

run();
