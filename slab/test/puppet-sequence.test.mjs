import test from "node:test";
import assert from "node:assert/strict";
import { mkdtemp, readFile, rm, writeFile } from "node:fs/promises";
import { join } from "node:path";
import { tmpdir } from "node:os";
import { remoteSequence } from "../lib/puppet-sequence.mjs";

test("one SSH process carries repeated calls and never replays a lost sequence", async t => {
  const dir = await mkdtemp(join(tmpdir(), "puppet-pipe-"));
  const path = process.env.PATH;
  t.after(async () => { process.env.PATH = path; await rm(dir,{recursive:true,force:true}); });
  await writeFile(join(dir,"ssh"), `#!/bin/sh
exec "${process.execPath}" "${dir}/fixture.mjs" "$@"
`, {mode:0o755});
  await writeFile(join(dir,"fixture.mjs"), `
    import { createInterface } from "node:readline";
    import { appendFileSync } from "node:fs";
    if(process.argv.join(" ").includes("private-value")) process.exit(2);
    for await (const line of createInterface({input:process.stdin})) {
      const {id,args} = JSON.parse(line);
      appendFileSync("${dir}/calls",process.pid+"\\n");
      if(args.target==="drop")process.exit(1);
      console.log(JSON.stringify({id, result:{target:args.target,ok:true}}));
    }
  `);
  process.env.PATH = dir + ":" + path;
  const run = target => remoteSequence("fixture", {target, steps:[
    {action:"fill",locator:{label:"Name"},value:"private-value",after:{locator:{text:"Ready"}}},
  ]});
  const first = run("one");
  await assert.rejects(run("busy"), /in progress/);
  assert.equal((await first).target,"one");
  assert.equal((await run("two")).target,"two");
  await assert.rejects(run("drop"),/unknown/);
  const calls = (await readFile(join(dir,"calls"),"utf8")).trim().split("\n");
  assert.equal(calls.length,3);
  assert.equal(new Set(calls).size,1);
});
