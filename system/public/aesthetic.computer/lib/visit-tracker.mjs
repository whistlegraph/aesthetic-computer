import { ACTIVE_BUCKETS, VISIT_ACTIONS, automatedVisit, visitProperty, visitSurface, visitReferrer, visitLinkAction, visitMediaStart, aeselVisitContext, notepatVisitContext } from "./visit-model.mjs?v=20261128-laklok-html";

const ENDPOINT = "https://aesthetic.computer/api/visit-track";

export function startVisitTracker(win = window, doc = document) {
  if (win.acVisits) return win.acVisits;
  const nav = win.navigator;
  const disabled = () => nav.doNotTrack === "1" || win.doNotTrack === "1" ||
    nav.globalPrivacyControl === true || win.acVisitTrackingDisabled === true;
  if (disabled() || win !== win.top || win.acPACK_MODE ||
      !visitProperty(win.location.hostname) || !win.crypto?.randomUUID) return null;

  let manualNotes = 0;
  let playMs = 0, playUntil = 0;
  let state, path, visibleMs = 0, lastTick = win.performance.now(), lastSent = "";
  let wasVisible = doc.visibilityState === "visible";
  let stopped = false, timer, recognition, failures = 0, retryAt = 0;
  const listeners = [];
  const on = (target, event, handler, options) => {
    target.addEventListener(event, handler, options);
    listeners.push(() => target.removeEventListener(event, handler, options));
  };
  const visible = () => doc.visibilityState === "visible";
  const reset = () => {
    path = win.location.pathname;
    const surface = visitSurface(path, win.location.hostname);
    const linkMeasured = surface !== "room" && ["whistlegraph.org", "whistlegraph.app", "nopaint.art"].includes(visitProperty(win.location.hostname)) &&
      [...doc.querySelectorAll("a[href]")].some(link => visitLinkAction(win.location.hostname, link.href));
    state = surface === null ? null : {
      version: 1, ...(linkMeasured ? { linkVersion: 1 } : {}), id: win.crypto.randomUUID(), surface,
      automated: automatedVisit(nav, win.location.search, win.acAutomation === true),
      interacted: false, activeSeconds: 0, inputs: [], actions: [],
      referrerHost: visitReferrer(doc.referrer),
      ...aeselVisitContext(win.location.hostname, path, win.location.search),
      ...notepatVisitContext(win.location.hostname, win.location.search),
    };
    manualNotes = 0;
    playMs = 0; playUntil = 0;
    visibleMs = 0; lastSent = ""; lastTick = win.performance.now();
    wasVisible = visible();
  };
  const syncRoute = () => {
    if (path === win.location.pathname) return;
    path = win.location.pathname;
    // Room/round URLs can change automatically. They are one page visit,
    // not new arrivals. Only crossing a private boundary resets measurement.
    const allowed = visitSurface(path, win.location.hostname) !== null;
    if (allowed !== Boolean(state)) reset();
  };
  const send = () => {
    if (!state || disabled() || stopped || win.performance.now() < retryAt) return;
    // Markers can be installed after the initial module by a render harness.
    state.automated ||= automatedVisit(nav, win.location.search, win.acAutomation === true);
    const body = JSON.stringify(state);
    if (body === lastSent) return;
    lastSent = body;
    // text/plain avoids preflight; omit credentials and referrer across sites.
    // No persistent retry queue or identifiers survive leaving this document.
    const failed = () => {
      if (lastSent !== body) return;
      lastSent = "";
      retryAt = win.performance.now() + Math.min(60000, 1000 * 2 ** Math.min(++failures, 6));
    };
    try {
      Promise.resolve(win.fetch(ENDPOINT, {
        method: "POST", body, credentials: "omit", referrerPolicy: "no-referrer",
        headers: { "Content-Type": "text/plain" }, keepalive: true,
      })).then(response => { if (!response.ok) failed(); else failures = 0; })
        .catch(failed);
    } catch { failed(); }
  };
  const tick = () => {
    if (stopped) return;
    syncRoute();
    const now = win.performance.now();
    // Estimated playing: visible time within five seconds of a manual note.
    // Chords share one clock; pauses, hidden tabs and suspension do not accrue.
    if (state?.notepatPlayVersion && !disabled()) {
      if (wasVisible) playMs += Math.max(0, Math.min(now, playUntil) - Math.max(lastTick, now - 2000));
      if (!visible()) playUntil = 0;
      playMs = Math.min(3600000, playMs);
      state.notepatPlaySeconds = Math.floor(playMs / 5000) * 5;
    }
    // Cap suspension gaps: a sleeping laptop is not engagement time.
    if (wasVisible) visibleMs += Math.min(2000, Math.max(0, now - lastTick));
    lastTick = now; wasVisible = visible();
    if (state) state.activeSeconds = ACTIVE_BUCKETS.filter(n => n * 1000 <= visibleMs).at(-1);
    if (visible() || lastSent) send();
  };
  const interact = input => {
    if (!visible() || disabled()) return;
    tick();
    if (!state) return;
    state.interacted = true;
    if (!state.inputs.includes(input)) state.inputs.push(input);
    send();
  };
  // `typed`: the page vouches for a trusted keystroke in one of its own fields
  // (notepaint's note). Field typing is never collected as interaction, so
  // this marks the visit interacted by keyboard; no text is ever passed.
  const action = (name, { typed = false } = {}) => {
    if (disabled() || stopped) return false;
    syncRoute();
    // Boot completion is load coverage, not evidence of human interaction.
    if (name === "notepat_ready") {
      if (!state?.notepatVersion) return false;
      state.notepatReady = true;
      if (visible()) send();
      return true;
    }
    if (!VISIT_ACTIONS.includes(name) || !visible()) return false;
    // Preserve generic runtime note counts on AC; the destination funnel is
    // scoped to notepat.com. Autopat never sends this manual-note signal.
    if (name === "notepat_note_played" && !state?.notepatVersion) name = "note_played";
    if (typed && state) {
      state.interacted = true;
      if (!state.inputs.includes("keyboard")) state.inputs.push("keyboard");
    }
    if (!state?.interacted) return false;
    if (name === "notepat_note_played") {
      tick();
      playUntil = win.performance.now() + 5000;
      manualNotes = Math.min(8, manualNotes + 1);
      if (!state.actions.includes("note_played")) state.actions.push("note_played");
      if (manualNotes === 8 && !state.actions.includes("notepat_eight_notes")) state.actions.push("notepat_eight_notes");
    }
    win.acAccountActivity?.action(name === "notepat_note_played" ? "note_played" : name);
    if (!state.actions.includes(name)) state.actions.push(name);
    send(); return true;
  };
  reset();
  for (const [event, input] of [["pointerdown", "pointer"], ["touchstart", "touch"], ["keydown", "keyboard"], ["wheel", "scroll"]]) {
    on(win, event, e => {
      if (!e.isTrusted) return;
      // Typing in account/contact/editor fields is not collected as interaction.
      if (e.target?.closest?.("input,textarea,select,[contenteditable], [data-ac-no-track]")) return;
      interact(e.pointerType === "touch" ? "touch" : input);
      // AC renders through pointer-transparent canvases. Only count contact
      // inside its marked display, not DOM controls laid over it or prompt keys.
      if (event === "pointerdown" || event === "touchstart") {
        const point = e.touches?.[0] || e;
        const display = doc.querySelector("canvas[data-ac-visit-canvas]");
        const rect = display?.getBoundingClientRect();
        const background = e.target === doc.body || e.target === doc.documentElement ||
          e.target?.id === "aesthetic-computer";
        if (e.target?.tagName === "CANVAS" || (background && rect &&
            point.clientX >= rect.left && point.clientX < rect.right &&
            point.clientY >= rect.top && point.clientY < rect.bottom)) action("canvas_interacted");
      }
    }, true);
  }
  const followLink = e => {
    if (!e.isTrusted || e.target?.closest?.("[data-ac-no-track]")) return;
    if (e.type === "auxclick" && e.button !== 1) return;
    const link = e.target?.closest?.("a[href]");
    if (!link) return;
    interact(e.detail === 0 ? "keyboard" : "pointer");
    let url;
    try { url = new URL(link.href, win.location.href); } catch { return; }
    const milestone = visitLinkAction(win.location.hostname, url.href);
    if (milestone) action(milestone);
    if (!/^https?:$/.test(url.protocol)) return;
    action(milestone?.startsWith("aesel_") || link.hasAttribute("download") || /\.(?:dmg|zip|pdf|amxd|exe|apk)$/i.test(url.pathname)
      ? "download_clicked" : "link_followed");
  };
  on(win, "click", followLink, true);
  on(win, "auxclick", followLink, true);
  on(doc, "playing", e => {
    for (const name of visitMediaStart(e.target)) action(name);
  }, true);
  on(doc, "visibilitychange", tick);
  on(win, "pagehide", tick);
  // One slow poll covers SPA navigation, visible time and real gamepad presses.
  timer = win.setInterval(() => {
    tick();
    if (!visible() || !doc.hasFocus()) return;
    try {
      if ([...(nav.getGamepads?.() || [])].some(pad =>
        pad?.buttons?.some(button => button.pressed) ||
        pad?.axes?.slice(0, 4).some(axis => Math.abs(axis) > 0.5))) interact("gamepad");
    } catch { /* unavailable in some embedded browsers */ }
  }, 1000);
  const api = { action, stop() { stopped = true; recognition?.stop(); win.clearInterval(timer); listeners.forEach(remove => remove()); if (win.acVisits === api) delete win.acVisits; } };
  win.acVisits = api;
  if (visible()) send();
  // Independent aggregate session checks on Sotce only. Keep the integration
  // here so its server-rendered shell can be refactored without another hook.
  if (visitProperty(win.location.hostname) === "sotce.net") {
    import("./network-recognition.mjs").then(({ startNetworkRecognition }) => {
      if (!stopped && !disabled()) recognition = startNetworkRecognition(win, doc);
    }).catch(() => {});
  }
  return api;
}

if (typeof window !== "undefined") startVisitTracker();
