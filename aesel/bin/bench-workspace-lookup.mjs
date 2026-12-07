// Compare the workspace tools on identical source lines. Neither path calls a model.
import { strict as assert } from "node:assert";
import { fileURLToPath } from "node:url";
import { runWorkspaceTool } from "../src/workspace-tools.mjs";

const cwd = fileURLToPath(new URL("../", import.meta.url));
const options = { cwd, approve: async () => true };
const packed = () => runWorkspaceTool("lookup_file", {
  path: "src/render.mjs", text: "export function proStatus", context: 2, limit: 1,
}, options);
const shell = () => runWorkspaceTool("bash", {
  command: "rg --no-heading --color never -n -F -m 1 -C 2 'export function proStatus' src/render.mjs",
}, options);
const lines = result => result.split("\n").filter(line => /^\d+[\t:-]/.test(line))
  .map(line => line.replace(/^(\d+)[\t:-]/, "$1 "));
const expected = lines(await shell());
assert.equal(expected.length, 5, "ripgrep must find the declaration with two context lines on either side");
for (const lookup of [packed,shell]) await lookup();
const samples = { packed: [], shell: [] };
for (let i=0; i<40; i++) {
  for (const [name, lookup] of (i % 2 ? [["shell",shell],["packed",packed]] : [["packed",packed],["shell",shell]])) {
    const start = performance.now();
    const result = await lookup();
    samples[name].push(performance.now()-start);
    assert.deepEqual(lines(result),expected);
  }
}
for (const [name, times] of Object.entries(samples)) {
  times.sort((a,b)=>a-b);
  console.log(`${name} · ${times.length} calls · p50 ${times[19].toFixed(2)} ms · p95 ${times[37].toFixed(2)} ms`);
}
