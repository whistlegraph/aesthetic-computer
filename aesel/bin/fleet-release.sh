#!/usr/bin/env bash
# Run from the repository root. Both the runner and its source pack come
# from the same public commit. No .git, node_modules, dotfiles or secrets.
set -euo pipefail
umask 077
[[ $# == 1 || $# == 2 ]] || { echo 'fleet-release.sh OUTPUT.tgz [REVISION]' >&2; exit 2; }
[[ ! -e $1 && ! -L $1 && ${2:-HEAD} =~ ^(HEAD|[0-9a-f]{40})$ ]] || exit 2
rev=$(git rev-parse --verify "${2:-HEAD}^{commit}")
stage=$(mktemp -d)
trap 'rm -rf -- "$stage"' EXIT
git archive "$rev" -- aesel/package.json \
  aesel/bin/{fleet-worker.mjs,fleet-project.mjs,fleet-config.mjs,fleet-check.mjs,aesel-check.socket,aesel-check@.service,fleet-worker.service} \
  aesel/src/{ac-session,account-access,app-server,bridge-process,env,fleet,fleet-store,fleet-queue,keystroke-timing,names,paths,rax-coding,slab-session,source-index,source-ranges,source-stream,startup-trace,thread-code,tool-config,transcript,version}.mjs \
  aesel/test/fleet-rehearsal.mjs rax/{ask-code,ask-fleet,pairing,pair-number}.mjs \
  rax/bin/{ask-code,ask-codex,ask-node}.mjs | tar -xf - -C "$stage"
# Use the archived packer, even when the operator checkout has other edits.
# Import the offline rehearsal here too, so a missing dependency stops the build.
node --experimental-vm-modules --experimental-import-meta-resolve --disable-warning=ExperimentalWarning --input-type=module - "$stage" "$rev" <<'NODE'
import {pathToFileURL} from "node:url";
const [dir,rev] = process.argv.slice(2);
const {pack,verifyImports} = await import(pathToFileURL(dir+"/aesel/bin/fleet-worker.mjs"));
const {loadSnapshot} = await import(pathToFileURL(dir+"/aesel/bin/fleet-project.mjs"));
await import(pathToFileURL(dir+"/aesel/test/fleet-rehearsal.mjs"));
await pack(dir+"/pack.json",rev,process.cwd());
await verifyImports(await loadSnapshot(dir+"/pack.json"));
NODE
COPYFILE_DISABLE=1 tar -czf "$stage/release.tgz" -C "$stage" aesel rax pack.json
mv -n "$stage/release.tgz" "$1"
[[ ! -e $stage/release.tgz ]] || exit 2
node -e 'const fs=require("node:fs"),h=require("node:crypto").createHash("sha256");console.log(h.update(fs.readFileSync(process.argv[1])).digest("hex")+"  "+process.argv[1])' "$1"
