// Public property and event allowlists. No wildcard hosts or arbitrary labels.
export const CLIENT_VISIT_PROPERTIES = Object.freeze(["false.work", "danzballet.studio", "regarde.io", "drvkforlife.com"]);
export const VISIT_PROPERTIES = Object.freeze({
  "false.work": ["www.false.work"],
  "danzballet.studio": ["www.danzballet.studio"],
  "regarde.io": ["www.regarde.io"],
  "drvkforlife.com": ["www.drvkforlife.com"],
  "aesthetic.computer": ["www.aesthetic.computer", "p5.aesthetic.computer"],
  "oskiewar.com": ["www.oskiewar.com", "midi.oskiewar.com"],
  "nopaint.art": ["www.nopaint.art"],
  "notepaint.art": ["www.notepaint.art"],
  "shop.aesthetic.computer": [],
  "whistlegraph.org": ["www.whistlegraph.org", "tv.whistlegraph.org"],
  "whistlegraph.app": ["www.whistlegraph.app"],
  "jas.life": ["www.jas.life", "rdp.jas.life"],
  "kidlisp.com": ["www.kidlisp.com", "learn.kidlisp.com", "keep.kidlisp.com", "buy.kidlisp.com", "pj.kidlisp.com", "top.kidlisp.com", "calm.kidlisp.com"],
  "notepat.com": ["www.notepat.com"],
  "laklok.com": ["www.laklok.com"],
  "sotce.net": ["www.sotce.net"],
  // rax.ac is absent on purpose: the world counts its walkers over its own
  // socket (rax-audience.mjs, read with rax/walks-cli.mjs), not page by page.
  "choir.ac": ["www.choir.ac"],
  "prompt.ac": ["www.prompt.ac", "l5.prompt.ac", "p5.prompt.ac", "processing.prompt.ac"],
  "menuband.app": ["www.menuband.app"],
  "aesel.app": ["www.aesel.app"],
  "mime.ac": ["www.mime.ac"],
  "justanothersystem.org": ["www.justanothersystem.org"],
  "quiltnet.org": ["www.quiltnet.org"],
  "wipppps.world": ["www.wipppps.world"],
  "aesthetic.direct": ["www.aesthetic.direct"],
  "digitpain.com": ["www.digitpain.com"],
  "papers.aesthetic.computer": ["papers.prompt.ac"],
  "give.aesthetic.computer": [],
  "bills.aesthetic.computer": [],
  "pop.aesthetic.computer": [],
  "nft.aesthetic.computer": [],
  "rdp.aesthetic.computer": [],
  "l5.aesthetic.computer": [],
  "processing.aesthetic.computer": [],
});

export const VISIT_ACTIONS = Object.freeze([
  "aesel_signin_completed", "aesel_creation_published", "aesel_source_export_requested",
  "aesel_mac_download_clicked", "aesel_windows_download_clicked",
  "link_followed", "download_clicked", "canvas_interacted", "media_started",
  "audio_started", "video_started", "live_preview_started",
  "round_started", "round_completed", "match_completed",
  "mime_interact", "mime_scroll_feed", "mime_original_open",
  "note_played", "painting_edited", "recording_started",
  "painting_saved", "painting_signed", "piece_made", "tape_saved",
  "whistlegraph_app_clicked", "whistlegraph_access_clicked", "whistlegraph_mime_clicked",
  "notepaint_opened", "notepaint_ad_shown",
  "braincells_sheet_shown", "braincells_limit_reached", "braincells_checkout_opened", "braincells_purchased",
  "painting_viewed",
  "ac_opened", "ac_ad_shown",
  "rax_entered",
  "dool_entered", // its name until 2026-11-18; pages loaded before then still send it
  "note_written", "paint_pressed", "paint_signin_asked", "paint_failed", "painting_rejected",
  "teacher_note_opened", "teacher_note_sent",
  "notepat_opened", "notepat_ad_shown", "notepat_note_played", "notepat_eight_notes",
  "notepat_recording_started", "notepat_recording_completed",
  "notepat_playback_requested", "notepat_amxd_requested",
  "notepat_menuband_clicked", "notepat_os_clicked", "notepat_nopaint_clicked",
]);

// Reviewed link milestones only; never retain destinations or mailto contents.
export function visitLinkAction(hostname, href) {
  let url;
  try { url = new URL(href); } catch { return null; }
  const property = visitProperty(hostname);
  if (property === "aesel.app" && url.origin === "https://aesthetic.computer" &&
      !url.username && !url.password && url.pathname === "/api/download" &&
      url.searchParams.get("app") === "aesel") {
    const file = url.searchParams.get("file") || "";
    if (/^aesel-[0-9]+\.[0-9]+\.[0-9]+-arm64\.dmg$/.test(file)) return "aesel_mac_download_clicked";
    if (/^aesel-[0-9]+\.[0-9]+\.[0-9]+-windows-x64-setup\.exe$/.test(file)) return "aesel_windows_download_clicked";
  }
  if (property === "whistlegraph.org" && url.protocol === "https:" &&
      !url.port && !url.username && !url.password && visitProperty(url.hostname) === "whistlegraph.app")
    return "whistlegraph_app_clicked";
  if (property === "whistlegraph.org" && url.protocol === "https:" &&
      !url.port && !url.username && !url.password && visitProperty(url.hostname) === "mime.ac")
    return "whistlegraph_mime_clicked";
  if (property === "nopaint.art" && url.protocol === "https:" &&
      !url.port && !url.username && !url.password && visitProperty(url.hostname) === "notepaint.art")
    return "notepaint_opened";
  if (property === "nopaint.art" && url.protocol === "https:" &&
      !url.port && !url.username && !url.password && visitProperty(url.hostname) === "notepat.com")
    return "notepat_opened";
  // The other arm of No Paint's sticker test: the same sticker, pointing at AC.
  if (property === "nopaint.art" && url.protocol === "https:" &&
      !url.port && !url.username && !url.password && visitProperty(url.hostname) === "aesthetic.computer")
    return "ac_opened";
  if (property === "whistlegraph.app" && url.protocol === "mailto:" &&
      url.pathname.toLowerCase() === "mail@aesthetic.computer")
    return "whistlegraph_access_clicked";
  return null;
}
// Exact public paths and campaign labels only; never pass through arbitrary URL data.
export const AESEL_ROUTES = Object.freeze({ "/": "home", "/index.html": "home",
  "/try/": "app", "/try/index.html": "app", "/support.html": "support", "/privacy.html": "privacy" });
export const AESEL_CAMPAIGNS = Object.freeze(["instagram-reel", "tiat-qr", "menu-band"]);
export function aeselVisitContext(hostname, pathname, search = "") {
  if (visitProperty(hostname) !== "aesel.app") return {};
  const tag = new URLSearchParams(search).get("ac_campaign");
  return { aeselVersion: 1, route: AESEL_ROUTES[pathname] || "other",
    campaign: AESEL_CAMPAIGNS.includes(tag) ? tag : null };
}
export function notepatVisitContext(hostname, search = "") {
  if (visitProperty(hostname) !== "notepat.com") return {};
  return { notepatVersion: 1, notepatReady: false, notepatPlayVersion: 1, notepatPlaySeconds: 0,
    campaign: new URLSearchParams(search).get("ac_campaign") === "nopaint-music" ? "nopaint-music" : null };
}
// Which kind of element began playing, never which file: no source, title or
// track label is read. A live MediaStream (camera, microphone or screen
// preview, or a call) is capture, so it is not counted as a media start.
export function visitMediaStart(element) {
  const tag = element?.tagName;
  if (tag !== "AUDIO" && tag !== "VIDEO") return [];
  if (typeof element.srcObject?.getTracks === "function") return ["live_preview_started"];
  return ["media_started", tag === "AUDIO" ? "audio_started" : "video_started"];
}
export const VISIT_DEPTHS = Object.freeze([30, 60, 180, 600]);
// Public upload milestones require a returned record code, never a click.
export function visitMediaAction(extension, result) {
  if (result?.error || typeof result?.code !== "string" || !result.code) return null;
  if (extension === "png") return "painting_saved";
  if (["zip", "mp4", "webm"].includes(extension)) return "tape_saved";
  return null;
}
export const ACTIVE_BUCKETS = Object.freeze([0, 10, 30, 60, 180, 600]);
export const SURFACES = Object.freeze(["home", "play", "gallery", "read", "support", "other", "room", "laklok-html"]);
export const INPUTS = Object.freeze(["pointer", "touch", "keyboard", "scroll", "gamepad"]);
export const RETENTION_DAYS = 35;
export const VISIT_COLLECTION = "network-visits";

// Referral site only. Paths, credentials, searches and fragments never survive.
export function visitReferrer(value) {
  if (!value) return null;
  try {
    const url = new URL(value.includes("://") ? value : `https://${value}`);
    const host = url.hostname.toLowerCase().replace(/^www\./, "");
    if (!["http:", "https:"].includes(url.protocol) || url.username || url.password ||
        host.length > 253 || !/^[a-z0-9-]+(?:\.[a-z0-9-]+)+$/.test(host) ||
        /^[\d.]+$/.test(host) || /\.(?:local|internal|localhost)$/.test(host)) return null;
    return host;
  } catch { return null; }
}

export function visitGroup(property) {
  return CLIENT_VISIT_PROPERTIES.includes(property) ? "clients" : "studio";
}

export function visitScopeMatch(scope = "studio") {
  if (!["studio", "clients", "all"].includes(scope)) throw new Error("Use --scope studio, clients, or all");
  return { property: { $in: Object.keys(VISIT_PROPERTIES).filter(property =>
    scope === "all" || visitGroup(property) === scope) } };
}

export function visitProperty(hostname) {
  const host = String(hostname || "").toLowerCase();
  return Object.entries(VISIT_PROPERTIES).find(([name, aliases]) =>
    name === host || aliases.includes(host))?.[0] || null;
}

const roomHost = hostname => hostname === "whistlegraph.org" || hostname === "www.whistlegraph.org";

const laklokHtmlHost = hostname => ["laklok.com", "www.laklok.com", "aesthetic.computer", "www.aesthetic.computer"].includes(hostname);

export function visitSurface(pathname = "/", hostname) {
  if (laklokHtmlHost(hostname) && ["/html", "/html/", "/html/index.html"].includes(pathname)) return "laklok-html";
  if (roomHost(hostname) && (pathname === "/chat" || pathname === "/chat/" || pathname === "/chat.html")) return "room";
  let path;
  try { path = decodeURIComponent(pathname).toLowerCase(); } catch { return null; }
  // Private tools, chats, account/payment forms and explicit opt-out pages.
  if (/(?:^|\/)(?:admin|desk|mail|email|chat|aa|auth|login|signin|account|callback|checkout|wallet|device|crm|help|machines|session|consent)(?:[/.~:_-]|$)/.test(path)) return null;
  if (path === "/" || path === "/index.html") return "home";
  if (/privacy|support|terms/.test(path)) return "support";
  if (/gallery|painting|stars|wild/.test(path)) return "gallery";
  if (/paper|about|learn|read/.test(path)) return "read";
  if (/oskiewar|nopaint|notepat|kidlisp|laer-klokken|wipe|play|workshop/.test(path)) return "play";
  return "other";
}

export function automatedVisit(navigator, search = "", marker = false) {
  const params = new URLSearchParams(search);
  return Boolean(marker || navigator.webdriver ||
    /bot|crawler|spider|googleother|webindexer|externalagent|externalhit|headless|lighthouse|curl|python|wget|monitor/i.test(navigator.userAgent || "") ||
    ["social-preview", "offline-render", "jev-vs-jev", "ac-automation"].some(key => params.has(key)));
}

// A cumulative snapshot makes retries and out-of-order delivery idempotent.
export function validateVisit(body, origin, userAgent = "") {
  let url;
  try { url = new URL(origin); } catch { return null; }
  const property = visitProperty(url.hostname);
  if (!property || url.protocol !== "https:" || url.port ||
      !body || body.version !== 1 ||
      !/^[a-f0-9]{8}-[a-f0-9]{4}-4[a-f0-9]{3}-[89ab][a-f0-9]{3}-[a-f0-9]{12}$/i.test(body.id || "") ||
      !SURFACES.includes(body.surface) || (body.surface === "room" && !roomHost(url.hostname)) ||
      (body.surface === "laklok-html" && !laklokHtmlHost(url.hostname)) || !ACTIVE_BUCKETS.includes(body.activeSeconds) ||
      typeof body.interacted !== "boolean" || typeof body.automated !== "boolean" ||
      (body.aeselVersion !== undefined && (body.aeselVersion !== 1 || property !== "aesel.app" ||
        ![...Object.values(AESEL_ROUTES), "other"].includes(body.route) ||
        !(body.campaign === null || AESEL_CAMPAIGNS.includes(body.campaign)))) ||
      (body.notepatVersion !== undefined && (body.notepatVersion !== 1 || property !== "notepat.com" ||
        typeof body.notepatReady !== "boolean" || !(body.campaign === null || body.campaign === "nopaint-music"))) ||
      ((body.notepatPlayVersion !== undefined || body.notepatPlaySeconds !== undefined) &&
        (body.notepatPlayVersion !== 1 || body.notepatVersion !== 1 ||
          !Number.isInteger(body.notepatPlaySeconds) || body.notepatPlaySeconds < 0 ||
          body.notepatPlaySeconds > 3600 || body.notepatPlaySeconds % 5 !== 0 ||
          (body.notepatPlaySeconds > 0 && (!Array.isArray(body.actions) || !body.actions.includes("notepat_note_played"))))) ||
      (body.linkVersion !== undefined && body.linkVersion !== 1) ||
      !Array.isArray(body.inputs) || body.inputs.length > INPUTS.length ||
      body.inputs.some(value => !INPUTS.includes(value)) ||
      !Array.isArray(body.actions) || body.actions.length > VISIT_ACTIONS.length ||
      body.actions.some(value => !VISIT_ACTIONS.includes(value))) return null;
  if (!body.interacted && (body.inputs.length || body.actions.length)) return null;
  return {
    id: body.id.toLowerCase(), property, surface: body.surface,
    activeSeconds: body.activeSeconds, interacted: body.interacted,
    automated: body.automated || automatedVisit({ userAgent }),
    inputs: [...new Set(body.inputs)], actions: [...new Set(body.actions)],
    referrerHost: typeof body.referrerHost === "string" ? visitReferrer(body.referrerHost) : null,
    ...(body.aeselVersion === 1 ? { aeselVersion: 1, route: body.route, campaign: body.campaign } : {}),
    ...(body.notepatVersion === 1 ? { notepatVersion: 1, notepatReady: body.notepatReady, campaign: body.campaign } : {}),
    ...(body.notepatPlayVersion === 1 ? { notepatPlayVersion: 1, notepatPlaySeconds: body.notepatPlaySeconds } : {}),
    ...(body.linkVersion === 1 ? { linkVersion: 1 } : {}),
  };
}

export function visitUpdate(visit, now = new Date()) {
  const max = { activeSeconds: visit.activeSeconds, interacted: visit.interacted,
    automated: visit.automated, engaged: visit.interacted && visit.activeSeconds >= 10 };
  if (visit.notepatVersion === 1) max.notepatReady = visit.notepatReady;
  if (visit.notepatPlayVersion === 1) {
    max.notepatPlayVersion = 1;
    max.notepatPlaySeconds = visit.notepatPlaySeconds;
  }
  if (visit.linkVersion === 1) max.linkVersion = 1;
  for (const input of visit.inputs) max[`inputs.${input}`] = true;
  for (const action of visit.actions) max[`actions.${action}`] = true;
  return {
    $setOnInsert: { property: visit.property, group: visitGroup(visit.property), surface: visit.surface, referrerHost: visit.referrerHost,
      ...(visit.aeselVersion === 1 ? { aeselVersion: 1, route: visit.route, campaign: visit.campaign } : {}),
      ...(visit.notepatVersion === 1 ? { notepatVersion: 1, campaign: visit.campaign } : {}),
      expiresAt: new Date(now.getTime() + RETENTION_DAYS * 86400000) },
    $min: { startedAt: now }, $max: { ...max, lastSeenAt: now },
  };
}

export function visitReportPipeline(start, end, byPeriod = false, scope = "studio") {
  const count = field => ({ $sum: { $cond: [`$${field}`, 1, 0] } });
  return [
    { $match: { ...visitScopeMatch(scope), startedAt: { $gte: start, $lt: end } } },
    { $group: {
      _id: { property: "$property", automated: "$automated", ...(byPeriod
        ? { period: { $floor: { $divide: [{ $subtract: ["$startedAt", start] }, 86400000] } } }
        : { surface: "$surface" }) },
      visits: { $sum: 1 }, interacted: count("interacted"), engaged: count("engaged"),
      activeSecondsLowerBound: { $sum: "$activeSeconds" },
      actionVisits: { $sum: { $cond: [{ $or: VISIT_ACTIONS.map(action => ({ $eq: [`$actions.${action}`, true] })) }, 1, 0] } },
      ...Object.fromEntries(VISIT_DEPTHS.map(seconds => [`interacted${seconds}`, {
        $sum: { $cond: [{ $and: ["$interacted", { $gte: ["$activeSeconds", seconds] }] }, 1, 0] },
      }])),
      ...Object.fromEntries(VISIT_ACTIONS.map(action => [action, count(`actions.${action}`)])),
    } },
    { $sort: { "_id.property": 1, "_id.automated": 1, visits: -1 } },
  ];
}

// Landing cohorts: no visitor IDs, accounts, full paths or query strings.
export function aeselVisitReportPipeline(start, end) {
  const count = field => ({ $sum: { $cond: [`$${field}`, 1, 0] } });
  return [
    { $match: { property: "aesel.app", startedAt: { $gte: start, $lt: end } } },
    { $group: { _id: { automated: "$automated", measured: { $ifNull: ["$aeselVersion", 0] },
      route: { $ifNull: ["$route", "unmeasured"] }, campaign: { $ifNull: ["$campaign", null] },
      referrerHost: { $ifNull: ["$referrerHost", null] } },
      visits: { $sum: 1 }, interacted: count("interacted"), engaged: count("engaged"),
      signins: count("actions.aesel_signin_completed"),
      creationsPublished: count("actions.aesel_creation_published"),
      sourceExportsRequested: count("actions.aesel_source_export_requested"),
      downloads: count("actions.download_clicked"),
      macDownloads: count("actions.aesel_mac_download_clicked"),
      windowsDownloads: count("actions.aesel_windows_download_clicked") } },
    { $sort: { visits: -1 } },
  ];
}
