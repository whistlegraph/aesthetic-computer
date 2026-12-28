// For the preview operator on the host. Only issue prints a bearer link.
import { request } from "node:http";
import { displayHost } from "./bar.mjs";

const [site, host, action, value, ...extra] = process.argv.slice(2);
if (
  !/^[a-z][a-z0-9-]{0,30}$/.test(site || "") ||
  !["issue", "revoke", "status"].includes(action) ||
  extra.length ||
  (action === "revoke" && !value) ||
  (action === "status" && value)
) {
  throw Error("Usage: node invite.mjs <instance> <staging-host> issue [path] | revoke <id> | status");
}
const payload = JSON.stringify({
  origin: "https://" + displayHost(host),
  action,
  ...(action === "issue" ? { destination: value } : { id: value }),
});
const req = request(
  {
    socketPath: "/run/ac-invite-" + site + "/owner.sock",
    path: "/",
    method: "POST",
    headers: { host: "owner.local", "content-type": "application/json" },
    timeout: 4000,
  },
  (res) => {
    if (res.statusCode !== 200) {
      res.resume();
      process.stderr.write("Preview operation rejected (" + res.statusCode + ").\n");
      process.exitCode = 1;
      return;
    }
    res.pipe(process.stdout);
    res.on("end", () => process.stdout.write("\n"));
  },
);
req.on("timeout", () => req.destroy());
req.on("error", () => {
  process.stderr.write("Preview operator socket unavailable.\n");
  process.exitCode = 1;
});
req.end(payload);
