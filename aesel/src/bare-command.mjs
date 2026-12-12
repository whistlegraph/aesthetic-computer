// A word typed alone that means the window, not a question for the model.
//
// "restart" and "reload now" used to go to the engine, which spent several
// inference rounds finding the setting that queues a reify. They are the slash
// command with the slash left off, so they run as it does: at once, for free.
const BARE = new Map([
  ["restart", "/restart"], ["restart now", "/restart"], ["restart aesel", "/restart"],
  ["reload", "/restart"], ["reload now", "/restart"], ["reload aesel", "/restart"],
  ["reify", "/reify"], ["reify now", "/reify"],
]);

export function bareCommand(text) {
  const words = String(text || "").trim().toLowerCase().replace(/[.!]+$/, "").replace(/\s+/g, " ");
  return BARE.get(words) || "";
}
