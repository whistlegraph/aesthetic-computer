import { join } from "node:path";
import { chmodSync, existsSync, unlinkSync, lstatSync } from "node:fs";
import { Access } from "./access.mjs";
import { gateway, admin } from "./gateway.mjs";

const { PREVIEW_HOST, PREVIEW_NAME, STATE_DIRECTORY, RUNTIME_DIRECTORY, LISTEN_FDS, LISTEN_PID } =
  process.env;
if (LISTEN_FDS !== "1" || Number(LISTEN_PID) !== process.pid) throw Error("Use the preview socket unit");
process.umask(0o077);
const access = new Access(join(STATE_DIRECTORY, "access.sqlite"), PREVIEW_HOST);
const owner = join(RUNTIME_DIRECTORY, "owner.sock");
if (existsSync(owner) && lstatSync(owner).isSocket()) unlinkSync(owner);
admin(access).listen(owner, () => chmodSync(owner, 0o600));
gateway(access, PREVIEW_NAME).listen({ fd: 3 });
setInterval(() => access.purge(), 3600000).unref();
process.on("SIGTERM", () => {
  access.close();
  process.exit(0);
});
