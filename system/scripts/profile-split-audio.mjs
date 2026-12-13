// Run against a playing AC split in the native app. Optionally pass seconds and a CDP target ID.
// node system/scripts/profile-split-audio.mjs 85
import {setTimeout as delay} from "node:timers/promises";

const seconds = Number(process.argv[2] || 85);
if (!Number.isFinite(seconds) || seconds <= 0) throw Error("Expected a positive duration in seconds");
const targets = await (await fetch((process.env.AC_CDP || "http://127.0.0.1:9222") + "/json/list")).json();
const target = targets.find(t => (t.type === "webview" || t.type === "page") && (process.argv[3] ? t.id === process.argv[3] : /^https?:.*\/(mo|split)/.test(t.url)));
if (!target) throw Error("Open the split song in the AC app first");
const ws = new WebSocket(target.webSocketDebuggerUrl);
await new Promise((resolve,reject) => {ws.onopen=resolve; ws.onerror=reject;});
const pending = new Map(), contexts = new Set();
let seq = 0;
ws.onmessage = ({data}) => {
  const message = JSON.parse(data);
  if (message.method === "WebAudio.contextCreated") contexts.add(message.params.context.contextId);
  if (message.method === "WebAudio.contextWillBeDestroyed") contexts.delete(message.params.contextId);
  if (!message.id) return;
  const request = pending.get(message.id);
  pending.delete(message.id);
  if (message.error) request.reject(Error(message.error.message));
  else request.resolve(message.result);
};
function call(method, params={}) {
  return new Promise((resolve,reject) => {
    pending.set(++seq, {resolve,reject});
    ws.send(JSON.stringify({method,params,id:seq}));
  });
}

// This tap has a silent output. The instrument buses keep their normal route to the device.
async function startProbe() {
  const bridge = window.__splitFrames;
  if (!bridge?.paneOutput) throw Error("A clock/tape split with instrument outputs must be running");
  const context = bridge.audio();
  if (context.state !== "running") throw Error("Audio device has not started");
  const name = "split-probe-" + crypto.randomUUID();
  function installProcessor(name) {
    class Probe extends AudioWorkletProcessor {
      expected = -1; frames = 0; blocks = 0; gaps = 0; skipped = 0; repeated = 0; invalid = 0; sounding = 0; finished = false;
      constructor() {
        super();
        this.port.onmessage = () => {
          this.finished = true;
          this.port.postMessage({frames:this.frames, blocks:this.blocks, discontinuities:this.gaps,
            skippedFrames:this.skipped, repeatedFrames:this.repeated, nonfinite:this.invalid, soundingBlocks:this.sounding});
        };
      }
      process(inputs, outputs) {
        if (this.finished) return false;
        const channel = inputs[0][0], length = outputs[0][0].length;
        if (this.expected !== -1 && this.expected !== currentFrame) {
          this.gaps++;
          this.skipped += Math.max(0,currentFrame-this.expected);
          this.repeated += Math.max(0,this.expected-currentFrame);
        }
        this.expected = currentFrame + length;
        this.frames += length;
        this.blocks++;
        let sounding = false;
        for (const value of channel || []) {
          if (!Number.isFinite(value)) this.invalid++;
          if (Math.abs(value) > .0001) sounding = true;
        }
        if (sounding) this.sounding++;
        return true;
      }
    }
    registerProcessor(name, Probe);
  }
  const source = "(" + installProcessor.toString() + ")(" + JSON.stringify(name) + ")";
  const url = URL.createObjectURL(new Blob([source], {type:"text/javascript"}));
  try { await context.audioWorklet.addModule(url); } finally { URL.revokeObjectURL(url); }
  const meter = new AudioWorkletNode(context, name);
  meter.connect(context.destination);
  const output = bridge.output;
  if (!output) throw Error("Update the app to a split with a shared output bus");
  output.connect(meter);
  const sections = [];
  let maxFrames = 0;
  function sample() {
    maxFrames = Math.max(maxFrames, document.querySelectorAll("#content .split-pane iframe").length);
    const section = bridge.frames.map(f => new URL(f.dataset.splitSource || f.src).pathname).join(" | ");
    if (section !== sections.at(-1)) sections.push(section);
  }
  sample();
  const changes = new MutationObserver(sample);
  changes.observe(document.querySelector("#content"),{subtree:true,childList:true,attributes:true,attributeFilter:["src","data-split-pane","data-split-source"]});
  return {finish:async () => {
    changes.disconnect();
    const stats = await new Promise(resolve => {meter.port.onmessage=e=>resolve(e.data); meter.port.postMessage("finish");});
    output.disconnect(meter);
    meter.disconnect(); meter.port.close();
    return {...stats, sampleRate:context.sampleRate, maxFrames, sections, sameGroup:window.__splitFrames===bridge};
  }};
}
try {
  await call("WebAudio.enable");
  const probe = await call("Runtime.evaluate",{expression:"("+startProbe.toString()+")()",awaitPromise:true});
  if (probe.exceptionDetails) throw Error(probe.exceptionDetails.exception?.description || "Probe failed");
  const capacities=[];
  let maxContexts=0;
  const deadline=performance.now()+seconds*1000;
  do {
    await delay(Math.min(500, Math.max(0,deadline-performance.now())));
    maxContexts=Math.max(maxContexts,contexts.size);
    for (const contextId of contexts) {
      const data=await call("WebAudio.getRealtimeData",{contextId}).catch(()=>null);
      if (data) capacities.push(data.realtimeData.renderCapacity);
    }
  } while (performance.now()<deadline);
  const result=await call("Runtime.callFunctionOn",{objectId:probe.result.objectId,
    functionDeclaration:"function(){return this.finish()}",awaitPromise:true,returnByValue:true});
  if (result.exceptionDetails) throw Error(result.exceptionDetails.exception?.description || "Probe was interrupted");
  capacities.sort((a,b)=>a-b);
  const stats=result.result.value;
  console.log(JSON.stringify({...stats,maxContexts,renderCapacityP95:capacities[Math.floor(capacities.length*.95)],
    maxObservedRenderCapacity:capacities.at(-1)},null,2));
  if (!stats.sameGroup || !stats.soundingBlocks || stats.discontinuities || stats.nonfinite) process.exitCode=1;
} finally { ws.close(); }
