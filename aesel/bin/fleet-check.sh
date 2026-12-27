#!/bin/bash -p
# Install root-owned with no arguments allowed in sudoers. The root process
# never parses a job, names a user path or reads files from the worker.
set -euo pipefail
[[ $# == 0 ]] || exit 2
export PATH=/usr/sbin:/usr/bin:/bin
exec /usr/bin/systemd-run --wait --pipe --quiet --collect \
  -p DynamicUser=yes -p PrivateNetwork=yes -p NoNewPrivileges=yes \
  -p ProtectSystem=strict -p ProtectHome=tmpfs -p PrivateDevices=yes \
  -p PrivateTmp=yes -p ProtectProc=invisible -p PrivateIPC=yes \
  -p ProtectKernelTunables=yes -p ProtectControlGroups=yes -p RestrictSUIDSGID=yes \
  -p 'RestrictAddressFamilies=AF_UNIX' -p 'CapabilityBoundingSet=' \
  -p 'TemporaryFileSystem=/run:ro' -p 'TemporaryFileSystem=/tmp:size=96M' \
  -p 'InaccessiblePaths=-/opt -/mnt -/srv -/media -/var/lib -/var/log -/etc/aesthetic-computer -/etc/ssh' \
  -p MemoryMax=768M -p TasksMax=48 -p CPUQuota=150% -p RuntimeMaxSec=45 -p Nice=12 \
  -E HOME=/tmp -- /usr/local/bin/node --input-type=module -e '
import {spawnSync} from "node:child_process";
import {mkdirSync,writeFileSync} from "node:fs";
import {dirname} from "node:path";
let size = 0;
const chunks = [];
for await (const part of process.stdin) {
  if ((size+=part.length)>48*1024*1024) process.exit(2);
  chunks.push(part);
}
const {sources,test,changed,fixtures=[],project="ac"} = JSON.parse(Buffer.concat(chunks));
mkdirSync("/tmp/work");
process.chdir("/tmp/work");
const safe = path => typeof path==="string" && /^(?:(?:[a-z][a-z0-9.-]*|@akamfoad)\/)*[a-z0-9][a-z0-9.-]*\.mjs$/.test(path);
if (!["ac","rax"].includes(project) || !safe(test) || !Array.isArray(changed) ||
    changed.length>9 || !changed.every(safe)) process.exit(2);
const write = ([file,source]) => {
  if (!safe(file) || typeof source!=="string") process.exit(2);
  mkdirSync(dirname(file),{recursive:true});
  writeFileSync(file,source,{flag:"wx"});
};
for (const entry of fixtures) write(entry);
const root = project==="rax" ? "rax" : "system";
mkdirSync(root,{recursive:true});
process.chdir(root);
for (const entry of sources) write(entry);
const preload = project==="rax" && fixtures.some(([path])=>path==="rax/bin/ask-node.mjs") ?
  ["--import","./bin/ask-node.mjs"] : [];
const run = args => spawnSync(process.execPath,args,{
  timeout:25000,maxBuffer:1<<20,encoding:"utf8",env:{HOME:"/tmp",LANG:"C.UTF-8"},
});
for (const file of changed) {
  if (run(["--check",file]).status!==0) { console.log("syntax"); process.exit(0); }
}
const {status,stdout} = run(["--permission","--allow-fs-read=/tmp/work",...preload,"--test","--test-isolation=none",
  "--test-reporter=tap",test]);
const complete = /^# skipped 0$/m.test(stdout) && /^# todo 0$/m.test(stdout) && /^# cancelled 0$/m.test(stdout);
const failures = Number(/^# fail (\d+)$/m.exec(stdout)?.[1]);
// A test title, logging or an exception containing ERR_ASSERTION is not a
// regression. Require assertion metadata for every failing baseline test.
const assertions = stdout?.match(/^ +code: \x27ERR_ASSERTION\x27\n +name: \x27AssertionError\x27$/gm)?.length ?? 0;
if (status===0 && complete && /^# pass [1-9][0-9]*$/m.test(stdout) && failures===0)
  console.log("passed");
else if (status===1 && complete && failures>0 && assertions===failures)
  console.log("reproduced");
else console.log("inconclusive");
'
