// Private show controls. The station opens this socket only when configured by its operator.
import { chmodSync, lstatSync, realpathSync, unlinkSync } from "node:fs";
import { createServer, request } from "node:http";
import { pathToFileURL } from "node:url";

export function runDesk(socketPath, rundown, takeNext) {
  if (!socketPath) return;
  try {
    if (!lstatSync(socketPath).isSocket()) throw Error("ACJockey path is occupied");
    unlinkSync(socketPath);
  } catch (error) { if (error.code !== "ENOENT") throw error; }
  const server = createServer((req, res) => {
    const command = req.method + " " + req.url;
    if (command === "POST /next") takeNext();
    else if (command !== "GET /rundown") { res.writeHead(404).end(); return; }
    res.writeHead(200, { "Content-Type": "application/json" }).end(JSON.stringify(rundown()));
  });
  server.listen(socketPath, () => chmodSync(socketPath, 0o600));
  return server;
}

if (process.argv[1] && import.meta.url === pathToFileURL(realpathSync(process.argv[1])).href) {
  const [command = "rundown"] = process.argv.slice(2);
  if (!["rundown", "next"].includes(command)) throw Error("Use acjockey.mjs rundown or next");
  const req = request({ socketPath: process.env.AC_RADIO_CONTROL || "/run/ac-radio/control.sock",
    path: "/" + command, method: command === "next" ? "POST" : "GET" }, async res => {
    let body = "";
    for await (const chunk of res) body += chunk;
    console.log(JSON.stringify(JSON.parse(body), null, 2));
  });
  req.on("error", e => { console.error(e.message); process.exitCode = 1; });
  req.end();
}
