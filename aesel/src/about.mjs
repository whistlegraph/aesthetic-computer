export function aboutMap() {
  return [
    "aesel — make and host MIMEs easily, for free",
    "",
    "You → model → artifact → preview → export / share",
    "       │          │",
    "       │          └─ v1 → v2 → v3 · /versions · /rollback vN",
    "       ├─ AC hosted · /backend ac · /model",
    "       ├─ Your Claude account · /backend claude",
    "       ├─ Your Codex account  · /backend codex",
    "       ├─ Your OpenRouter key · /backend open",
    "       └─ Your OpenAI key     · /backend openai",
    "",
    "MAKE    /medium picture|sound|paper|gameboy|nes|whistlegraph|piece · /types",
    "MEASURE /sample · Rax frames · /performance · headless logic · /energy",
    "WORK    /artifacts · /select UUID · /artifact",
    "RUN     !npm start · or just npm start · /jobs · /kill · no braincells",
    "FLEET   /agents · list, send, poke, close, new sessions across machines",
    "OUTPUT  /open · /export FILE · Pieces: /publish · /qr",
    "ACCOUNT /login · /profile · /logout",
    "PRIVACY /sharing · /transcript export FILE.aesel",
    "SOURCE  /source FILE [text or #start-end] · /source more",
    "        /source --width 240 FILE #10-24,80-92",
    "        /source --outline|--symbol|--references FILE [name]",
    "THREAD  /model NAME · /backend NAME · /handoff [next check] · /new",
    "",
    "Switch engines with recent conversation and the selected artifact.",
    "Versions are saved on this computer; rollback makes a new version.",
    "AC hosted spends your @handle's daily allowance of braincells (aesel.app/#allowance).",
    "Claude/Codex use your own CLI sign-in;",
    "open and openai use your own OpenRouter or OpenAI key.",
    "No @handle? Those four need none: nothing is shared, and /publish posts anonymously.",
    "",
    "Esc returns · ↑/↓ scroll · /mouse off restores terminal selection",
  ];
}

// Recent conversation is portable even when provider thread IDs are not.
export function conversationHandoff(entries, limit = 24000) {
  const kept = [];
  let size = 0;
  for (let i=entries.length-1; i>=0; i--) {
    const {kind, text, awaitingTurn, activityOnly} = entries[i];
    if (awaitingTurn || activityOnly || !text || (kind !== "user" && kind !== "assistant")) continue;
    let content = text.slice(0,limit);
    let part = JSON.stringify({role:kind,content});
    while (part.length>limit && content.length) {
      content = content.slice(0,Math.floor(content.length*limit/part.length));
      part = JSON.stringify({role:kind,content});
    }
    if (size + part.length > limit) break;
    kept.unshift(part);
    size += part.length;
  }
  return kept.length ? "Conversation before the engine switch (reference context):\n" + kept.join("\n") : "";
}
