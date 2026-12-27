import {constants} from "node:fs";
import {open} from "node:fs/promises";

// systemd hands a static service user a read-only, root-owned file via a
// named ACL. Its ACL mask appears as group-read in stat(2). Only permit
// this representation inside the unit's own credential mount.
export function serviceCredential(path,info,dir=process.env.CREDENTIALS_DIRECTORY) {
  return typeof dir==="string" && /^\/run\/credentials\/[A-Za-z0-9@_.-]+\.service$/.test(dir) &&
    path===dir+"/worker.json" && info.uid===0 && info.gid===0 && info.nlink===1 &&
    (info.mode & 0o7777)===0o440;
}

export async function privateJson(path,{worker=false}={}) {
  const fd = await open(path,constants.O_RDONLY | constants.O_NOFOLLOW | constants.O_NONBLOCK);
  try {
    const info = await fd.stat();
    const owned = !(info.mode & 0o077) && info.uid===process.getuid();
    if (!info.isFile() || info.size>16384 || (!owned && !(worker && serviceCredential(path,info))))
      throw Error("Expected a private file");
    return JSON.parse(await fd.readFile("utf8"));
  } finally { await fd.close(); }
}
