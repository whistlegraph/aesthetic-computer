import { once } from "node:events";
import { ACSession } from "../../../aesel/src/ac-session.mjs";
import { RaxLink, RAX_AGENT_URL } from "../../../aesel/src/rax-link.mjs";
import { originSocket } from "../../../rax/spectator-state.mjs";

export function publicNote(text) {
  if (!text || !/^[ -~]+$/.test(text)) throw Error("Use a single line of printable ASCII.");
  const note = "Rax dev: " + text.trim().replace(/ +/g, " ");
  if (!text.trim() || note.length > 140) throw Error("Use 1 to 131 characters.");
  return note;
}

// A tab's say() only confirms it tried. Wait for the room's own echo.
export async function post(link, viewer, text, signal) {
  const state = await link.call("state");
  if (state?.room !== "origin" || !state.connected || !state.you?.seated ||
      !state.you.signedIn || state.you.handle !== "jeffrey")
    throw Error("Need @jeffrey seated in Origin.");
  signal.throwIfAborted();
  const echo = new Promise((resolve) => {
    viewer.addEventListener("message", ({ data }) => {
      if (typeof data !== "string" || !data.startsWith('{"type":"said"')) return;
      const line = JSON.parse(data);
      if (line.handle === state.you.handle && line.text === text) resolve(true);
    }, { signal });
    signal.addEventListener("abort", () => resolve(false), { once: true });
  });
  const result = await link.call("say", text);
  if (!result?.ok || !(await echo)) throw Error("Delivery unconfirmed. Check chat before retrying.");
}

async function main() {
  if (process.argv.length !== 3) throw Error("Use rax-tv note 'public update'");
  const text = publicNote(process.argv[2]);
  const session = new ACSession();
  if (session.handle !== "jeffrey") throw Error("Sign in as @jeffrey.");
  const link = new RaxLink({ name: "Rax dev", url: RAX_AGENT_URL, token: () => session.token(), callMs: 5000 });
  const viewer = new WebSocket(originSocket);
  const signal = AbortSignal.timeout(15000);
  try {
    await once(viewer, "open", { signal });
    link.connect();
    while (link.status !== "flying") {
      if (link.status === "ended") throw Error(link.reason);
      await once(link, "status", { signal });
    }
    await post(link, viewer, text, signal);
    console.log("Confirmed in Origin as @jeffrey.");
  } finally {
    link.end();
    viewer.close();
  }
}

if (import.meta.main) main().catch((e) => {
  console.error(e.name === "AbortError" ? "Timed out waiting for Rax." : e.message);
  process.exitCode = 1;
});
