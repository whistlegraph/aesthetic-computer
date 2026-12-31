// Follow the cockpit in the local Mac app whose owner enabled Claude in.
import { readFile } from "node:fs/promises";
import { homedir } from "node:os";
import { join } from "node:path";
import { randomUUID } from "node:crypto";

const cards = [".ac-claude-in.json", "Library/Containers/aesthetic.computer/Data/.ac-claude-in.json"];

export async function enterRaxApp(handle, { home = homedir(), request = fetch } = {}) {
  if (!handle) return;
  const owner = JSON.stringify(randomUUID());
  const key = '"aesel:rax-cockpit"';
  const sameAccount = `location.origin === "https://aesthetic.computer" && window.acUSER?.handle === ${JSON.stringify(handle)}`;
  for (const file of cards) {
    try {
      const { port, secret } = JSON.parse(await readFile(join(home, file), "utf8"));
      if (!Number.isInteger(port) || port < 1 || port > 65535 || !secret) continue;
      const run = async body => {
        const response = await request(`http://127.0.0.1:${port}/eval`, {
          method: "POST", redirect: "error", headers: { Authorization: `Bearer ${secret}` },
          signal: AbortSignal.timeout(2500), body,
        });
        if (!response.ok) return false;
        const reply = await response.json();
        return reply.ok && reply.value === true;
      };
      if (!await run(`if (!(${sameAccount})) return false;
        sessionStorage.setItem(${key}, ${owner});
        if (!window.acRaxSheet?.up) {
          if (typeof window.acSEND === "function") window.acSEND({ type: "jump", content: { piece: "prompt~rax~!autorun" } });
          else location.assign("/prompt~rax~!autorun");
        }
        return true;`)) continue;
      return () => run(`if (location.origin !== "https://aesthetic.computer" || sessionStorage.getItem(${key}) !== ${owner}) return false;
        sessionStorage.removeItem(${key});
        if (window.acUSER?.handle && window.acUSER.handle !== ${JSON.stringify(handle)}) return false;
        if (history.state?.acRaxSheet) history.back();
        else if (window.acRaxSheet?.up || ["/", "/prompt", "/prompt~rax~!autorun"].includes(location.pathname)) location.replace("/prompt");
        return true;`).catch(() => false);
    } catch { /* The app may be closed or its local door disabled. */ }
  }
}
