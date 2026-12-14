// browser-mcp.mjs — starts the carried Lightpanda as the `browser` MCP server.
//
// Engines get a fixed command at launch, so this wrapper finds or downloads
// Lightpanda on first use, then hands stdio to `lightpanda mcp`. If the
// browser cannot be had (an unsupported platform, no network), it exits and
// the engine runs without browser tools.
import { spawn } from "node:child_process";
import { browserArgs, browserEnv, lightpandaPath } from "./browser.mjs";

try {
  const path = await lightpandaPath();
  const child = spawn(path, browserArgs(), { stdio: "inherit", env: browserEnv() });
  for (const signal of ["SIGINT", "SIGTERM", "SIGHUP"]) process.on(signal, () => child.kill(signal));
  child.on("exit", (code, signal) => process.exit(signal ? 1 : code ?? 0));
} catch (error) {
  process.stderr.write(`aesel browser: ${error.message}\n`);
  process.exit(1);
}
