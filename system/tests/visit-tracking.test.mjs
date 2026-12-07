import test from "node:test";
import assert from "node:assert/strict";
import { randomUUID } from "node:crypto";
import { validateVisit, visitUpdate, visitProperty, visitSurface, automatedVisit, visitMediaAction, visitLinkAction, aeselVisitContext, aeselVisitReportPipeline, VISIT_ACTIONS } from "../public/aesthetic.computer/lib/visit-model.mjs";
import { handler } from "../netlify/functions/visit-track.mjs";

const snapshot = () => ({ version: 1, id: randomUUID(), surface: "home",
  activeSeconds: 10, interacted: true, automated: false,
  inputs: ["pointer"], actions: ["link_followed"] });

test("Whistlegraph link milestones retain only reviewed actions and measurement coverage", () => {
  assert.equal(visitProperty("www.whistlegraph.app"), "whistlegraph.app");
  assert.equal(visitLinkAction("www.whistlegraph.org", "https://mime.ac/"), "whistlegraph_mime_clicked");
  assert.equal(visitLinkAction("whistlegraph.org", "https://www.mime.ac/"), "whistlegraph_mime_clicked");
  for (const href of ["https://mime.ac.evil.test", "http://mime.ac", "https://mime.ac:1234", "https://secret@mime.ac"])
    assert.equal(visitLinkAction("whistlegraph.org", href), null);
  assert.equal(visitLinkAction("jas.life", "https://mime.ac/"), null);
  const mime = validateVisit({ ...snapshot(), actions: ["whistlegraph_mime_clicked"] }, "https://whistlegraph.org");
  assert.equal(visitUpdate(mime).$max["actions.whistlegraph_mime_clicked"], true);
  assert.equal(visitLinkAction("www.whistlegraph.org", "https://whistlegraph.app/"), "whistlegraph_app_clicked");
  assert.equal(visitLinkAction("whistlegraph.app", "mailto:mail@aesthetic.computer?body=private"), "whistlegraph_access_clicked");
  for (const href of ["https://whistlegraph.app.evil.test", "http://whistlegraph.app", "https://whistlegraph.app:1234", "https://secret@whistlegraph.app", "https://aesthetic.computer/", "invalid"])
    assert.equal(visitLinkAction("whistlegraph.org", href), null);
  assert.equal(visitLinkAction("jas.life", "https://whistlegraph.app"), null);
  assert.equal(visitLinkAction("whistlegraph.app", "mailto:other@example.com"), null);
  const visit = validateVisit({ ...snapshot(), linkVersion: 1, actions: ["whistlegraph_access_clicked"] }, "https://whistlegraph.app");
  assert.equal(visitUpdate(visit).$max.linkVersion, 1);
  assert.equal(visitUpdate(visit).$max["actions.whistlegraph_access_clicked"], true);
  assert.equal(visitUpdate(validateVisit(snapshot(), "https://whistlegraph.org")).$max.linkVersion, undefined,
    "old visits without link measurement must not enter a click-rate denominator");
  assert.equal(validateVisit({ ...snapshot(), linkVersion: 2 }, "https://whistlegraph.app"), null);
});

test("No Paint's notepaint link records a reviewed milestone and measurement coverage", () => {
  assert.equal(visitLinkAction("nopaint.art", "https://notepaint.art/"), "notepaint_opened");
  assert.equal(visitLinkAction("www.nopaint.art", "https://www.notepaint.art/?private=1"), "notepaint_opened");
  for (const href of ["https://notepaint.art.evil.test", "http://notepaint.art", "https://notepaint.art:1234", "https://secret@notepaint.art", "https://nopaint.art/"])
    assert.equal(visitLinkAction("nopaint.art", href), null);
  assert.equal(visitLinkAction("jas.life", "https://notepaint.art/"), null);
  const visit = validateVisit({ ...snapshot(), linkVersion: 1, actions: ["notepaint_opened"] }, "https://nopaint.art");
  assert.equal(visitUpdate(visit).$max.linkVersion, 1);
  assert.equal(visitUpdate(visit).$max["actions.notepaint_opened"], true);
});

test("Braincells funnel and the No Paint sticker are reviewed per-visit milestones", () => {
  const funnel = ["notepaint_ad_shown", "braincells_sheet_shown", "braincells_limit_reached",
    "braincells_checkout_opened", "braincells_purchased"];
  for (const action of funnel) assert.ok(VISIT_ACTIONS.includes(action), action);
  const visit = validateVisit({ ...snapshot(), actions: funnel.slice(1) }, "https://notepaint.art");
  for (const action of funnel.slice(1)) assert.equal(visitUpdate(visit).$max[`actions.${action}`], true, action);
  const ad = validateVisit({ ...snapshot(), linkVersion: 1, actions: ["notepaint_ad_shown", "notepaint_opened"] }, "https://nopaint.art");
  assert.equal(visitUpdate(ad).$max["actions.notepaint_ad_shown"], true);
  // A milestone never arrives without interaction evidence, so a sticker
  // shown to a visit that never interacts is not in the click-rate denominator.
  assert.equal(validateVisit({ ...snapshot(), interacted: false, actions: ["notepaint_ad_shown"] }, "https://nopaint.art"), null);
  assert.equal(validateVisit({ ...snapshot(), actions: ["braincells_bought_maybe"] }, "https://notepaint.art"), null,
    "unreviewed purchase labels are rejected");
});

test("notepaint's read-only painting view is a reviewed milestone", () => {
  assert.ok(VISIT_ACTIONS.includes("painting_viewed"));
  const visit = validateVisit({ ...snapshot(), actions: ["painting_viewed"] }, "https://notepaint.art");
  assert.equal(visitUpdate(visit).$max["actions.painting_viewed"], true);
  assert.equal(validateVisit({ ...snapshot(), interacted: false, actions: ["painting_viewed"] }, "https://notepaint.art"), null,
    "no milestone without interaction evidence");
});

test("creation milestones require a confirmed media record and carry no content", () => {
  for (const result of [null, {}, { slug: "upload-only" }, { code: "" }, { code: 123 }, { code: "abc", error: "failed" }])
    assert.equal(visitMediaAction("png", result), null);
  assert.equal(visitMediaAction("png", { code: "abc", slug: "private-name" }), "painting_saved");
  for (const ext of ["zip", "mp4", "webm"])
    assert.equal(visitMediaAction(ext, { code: "abc" }), "tape_saved");
  assert.equal(visitMediaAction("mjs", { code: "abc" }), null);
  const value = snapshot();
  value.actions = [...VISIT_ACTIONS];
  assert.ok(Buffer.byteLength(JSON.stringify(value)) < 2048, "all action flags fit the collector limit");
  const visit = validateVisit(value, "https://aesthetic.computer");
  assert.ok(visit);
  assert.equal(visitUpdate(visit).$max["actions.painting_saved"], true);
  assert.equal(visitUpdate(visit).$max["actions.painting_signed"], true, "No Paint signatures are an allowlisted action");
  assert.equal(validateVisit({ ...value, interacted: false }, "https://aesthetic.computer"), null);
});

test("property identity comes from a reviewed HTTPS origin, not submitted data", () => {
  const value = snapshot();
  assert.equal(validateVisit({ ...value, property: "jas.life" }, "https://nopaint.art").property, "nopaint.art");
  for (const origin of ["null", "http://nopaint.art", "https://nopaint.art:8888", "https://nopaint.art.evil.test", "https://mail.aesthetic.computer"])
    assert.equal(validateVisit(value, origin), null);
  assert.equal(visitProperty("www.whistlegraph.org"), "whistlegraph.org");
  assert.equal(validateVisit(value, "https://notepaint.art").property, "notepaint.art");
  assert.equal(visitProperty("www.notepaint.art"), "notepaint.art");
  assert.equal(validateVisit(value, "https://shop.aesthetic.computer").property, "shop.aesthetic.computer");
  assert.equal(validateVisit(value, "https://choir.ac").property, "choir.ac");
  assert.equal(visitProperty("www.choir.ac"), "choir.ac");
  // rax.ac counts walkers over the world's socket, so the page tracker stays off.
  for (const host of ["rax.ac", "p2.rax.ac"]) assert.equal(visitProperty(host), null);
});

test("only the public Laklok HTML interface gets its own landing count", () => {
  for (const host of ["laklok.com", "www.laklok.com", "aesthetic.computer", "www.aesthetic.computer"]) {
    for (const path of ["/html", "/html/", "/html/index.html"]) assert.equal(visitSurface(path, host), "laklok-html");
    assert.equal(visitSurface("/html/mail/", host), null);
    assert.equal(visitSurface("/", host), "home");
    assert.equal(validateVisit({ ...snapshot(), surface: "laklok-html" }, "https://" + host).surface, "laklok-html");
  }
  assert.equal(visitSurface("/html/", "p5.aesthetic.computer"), "other");
  assert.equal(validateVisit({ ...snapshot(), surface: "laklok-html" }, "https://jas.life"), null);
});

test("the public Whistlegraph room has a distinct surface on its own hosts", () => {
  for (const host of ["whistlegraph.org", "www.whistlegraph.org"]) {
    assert.equal(visitSurface("/chat", host), "room");
    assert.equal(visitSurface("/chat.html", host), "room");
    assert.notEqual(visitSurface("/", host), "room");
    assert.equal(visitSurface("/desk", host), null);
    assert.equal(validateVisit({ ...snapshot(), surface: "room" }, "https://" + host).surface, "room");
  }
  for (const host of ["tv.whistlegraph.org", "aesthetic.computer"]) {
    assert.equal(visitSurface("/", host), "home");
    assert.equal(visitSurface("/chat.html", host), null);
    assert.equal(validateVisit({ ...snapshot(), surface: "room" }, "https://" + host), null);
  }
});

test("private routes are excluded and arbitrary URLs never enter stored data", () => {
  for (const path of ["/mail", "/admin.html", "/chat~private", "/wallet/index.html", "/%61dmin", "/account/reset"])
    assert.equal(visitSurface(path), null, path);
  const value = validateVisit({ ...snapshot(), email: "private", path: "/secret", text: "private" }, "https://jas.life");
  assert.ok(!JSON.stringify(visitUpdate(value)).includes("private"));
});

test("only bounded signals pass and bot evidence cannot be cleared", () => {
  const value = snapshot();
  for (const bad of [{ actions: ["anything"] }, { inputs: ["password"] }, { activeSeconds: 999 }, { interacted: false }, { id: "not-a-uuid" }])
    assert.equal(validateVisit({ ...value, ...bad }, "https://oskiewar.com"), null);
  const bot = validateVisit(value, "https://oskiewar.com", "HeadlessChrome");
  assert.equal(bot.automated, true);
  assert.equal(visitUpdate(bot).$max.automated, true);
  assert.equal(automatedVisit({}, "?offline-render"), true);
  assert.equal(automatedVisit({ userAgent: "Mozilla/5.0 AppleWebKit/537.36 (KHTML, like Gecko; compatible; GoogleOther) Chrome/153.0.8010.52 Safari/537.36" }), true);
  assert.equal(automatedVisit({ userAgent: "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/145.0.0.0 Safari/537.36 (compatible; meta-webindexer/1.1)" }), true);
});

test("cumulative updates preserve milestones and expire after 35 days", () => {
  const now = new Date("2026-09-23T00:00:00Z");
  const update = visitUpdate(validateVisit(snapshot(), "https://jas.life"), now);
  assert.equal(update.$max.engaged, true);
  assert.equal(update.$max["actions.link_followed"], true);
  assert.equal(+update.$setOnInsert.expiresAt - +now, 35 * 86400000);
  assert.equal(update.$min.startedAt, now);
  assert.equal(update.$set, undefined);
});

test("collector rejects invalid requests before opening the database", async () => {
  for (const event of [
    { httpMethod: "GET" },
    { httpMethod: "POST", body: "{" },
    { httpMethod: "POST", body: "x".repeat(2049) },
    { httpMethod: "POST", body: JSON.stringify(snapshot()), headers: { origin: "https://evil.test" } },
  ]) assert.ok((await handler(event)).statusCode >= 400);
});

test("report defaults to studio and client identity cannot be spoofed", async () => {
  const { visitScopeMatch, visitGroup, visitReportPipeline, CLIENT_VISIT_PROPERTIES } = await import("../public/aesthetic.computer/lib/visit-model.mjs");
  const studio = visitScopeMatch().property.$in;
  for (const property of CLIENT_VISIT_PROPERTIES) {
    assert.ok(!studio.includes(property));
    assert.equal(visitGroup(property), "clients");
    const visit = validateVisit({ ...snapshot(), group: "studio" }, `https://${property}`);
    assert.equal(visitUpdate(visit).$setOnInsert.group, "clients");
  }
  assert.deepEqual(visitScopeMatch("clients").property.$in, [...CLIENT_VISIT_PROPERTIES]);
  assert.ok(visitScopeMatch("all").property.$in.includes("jas.life"));
  assert.throws(() => visitScopeMatch("typo"));
  for (const byPeriod of [false, true]) {
    const pipeline = visitReportPipeline(new Date(0), new Date(), byPeriod);
    assert.deepEqual(pipeline[0].$match.property.$in, studio);
  }
  for (const host of ["labs.regarde.io", "draft.regarde.io", "builds.false.work", "xbq1m1-qa.myshopify.com"])
    assert.equal(visitProperty(host), null);
});

test("Shopify tracking follows analytics consent, including revocation during loading", async () => {
  const { startShopifyVisits } = await import("../public/aesthetic.computer/lib/visit-shopify.mjs");
  let allowed = false, starts = 0, stops = 0, resolve;
  const doc = new EventTarget();
  const win = { Shopify: { customerPrivacy: { analyticsProcessingAllowed: () => allowed } } };
  const module = { startVisitTracker() { starts++; win.acVisits = { stop() { stops++; delete win.acVisits; } }; } };
  let pending = new Promise(r => { resolve = r; });
  startShopifyVisits(win, doc, () => pending);
  const tick = () => new Promise(r => setImmediate(r));
  assert.equal(win.acVisitTrackingDisabled, true);
  allowed = true; doc.dispatchEvent(new Event("visitorConsentCollected"));
  allowed = false; doc.dispatchEvent(new Event("visitorConsentCollected"));
  resolve(module); await tick(); assert.equal(starts, 0);
  allowed = true; doc.dispatchEvent(new Event("visitorConsentCollected"));
  await tick(); assert.equal(starts, 1); assert.equal(win.acVisitTrackingDisabled, false);
  allowed = false; doc.dispatchEvent(new Event("visitorConsentCollected"));
  assert.equal(stops, 1); assert.equal(win.acVisitTrackingDisabled, true);
  allowed = true; doc.dispatchEvent(new Event("visitorConsentCollected"));
  await tick(); assert.equal(starts, 2);
});

test("MIME controls record only reviewed visit milestones", () => {
  const visit = validateVisit({ ...snapshot(), actions: ["mime_interact", "mime_scroll_feed", "mime_original_open"] }, "https://mime.ac");
  assert.ok(visit);
  const update = visitUpdate(visit);
  assert.equal(update.$max["actions.mime_interact"], true);
  assert.equal(update.$max["actions.mime_scroll_feed"], true);
  assert.equal(update.$max["actions.mime_original_open"], true);
});

test("Aesel attribution retains only reviewed routes/campaigns and rejects spoofed context", () => {
  assert.deepEqual(aeselVisitContext("aesel.app", "/try/", "?ac_campaign=tiat-qr&code=secret"),
    { aeselVersion: 1, route: "app", campaign: "tiat-qr" });
  assert.deepEqual(aeselVisitContext("aesel.app", "/private-name", "?ac_campaign=secret"),
    { aeselVersion: 1, route: "other", campaign: null });
  assert.deepEqual(aeselVisitContext("jas.life", "/", "?ac_campaign=tiat-qr"), {});
  const body = { ...snapshot(), ...aeselVisitContext("aesel.app", "/", "?ac_campaign=instagram-reel") };
  const update = visitUpdate(validateVisit(body, "https://aesel.app"));
  assert.equal(update.$setOnInsert.route, "home");
  assert.equal(update.$setOnInsert.campaign, "instagram-reel");
  for (const bad of [{ route: "/private" }, { campaign: "secret" }, { aeselVersion: 2 }])
    assert.equal(validateVisit({ ...body, ...bad }, "https://aesel.app"), null);
  assert.equal(validateVisit(body, "https://jas.life"), null);
  assert.equal(visitUpdate(validateVisit(snapshot(), "https://aesel.app")).$setOnInsert.aeselVersion, undefined);
  assert.equal(aeselVisitReportPipeline(new Date(), new Date())[1].$group._id.route.$ifNull[1], "unmeasured");
});

test("Aesel download milestones recognize real query-based installers without retaining filenames", () => {
  for (const [file, action] of [["aesel-0.8.19-arm64.dmg", "aesel_mac_download_clicked"],
    ["aesel-0.8.19-windows-x64-setup.exe", "aesel_windows_download_clicked"]]) {
    const url = "https://aesthetic.computer/api/download?app=aesel&file=" + file;
    assert.equal(visitLinkAction("aesel.app", url), action);
    assert.equal(visitLinkAction("jas.life", url), null);
    assert.equal(visitLinkAction("aesel.app", url.replace("https:", "http:")), null);
    assert.equal(visitLinkAction("aesel.app", url.replace("app=aesel", "app=other")), null);
  }
});

test("No Paint's sticker split: the aesthetic.computer arm records its own reviewed milestones", () => {
  assert.equal(visitLinkAction("nopaint.art", "https://aesthetic.computer/"), "ac_opened");
  assert.equal(visitLinkAction("www.nopaint.art", "https://www.aesthetic.computer/prompt"), "ac_opened");
  for (const href of ["https://aesthetic.computer.evil.test", "http://aesthetic.computer", "https://aesthetic.computer:1234", "https://secret@aesthetic.computer"])
    assert.equal(visitLinkAction("nopaint.art", href), null);
  assert.equal(visitLinkAction("jas.life", "https://aesthetic.computer/"), null);
  const ac = validateVisit({ ...snapshot(), linkVersion: 1, actions: ["ac_ad_shown", "ac_opened"] }, "https://nopaint.art");
  assert.equal(visitUpdate(ac).$max["actions.ac_ad_shown"], true);
  assert.equal(visitUpdate(ac).$max["actions.ac_opened"], true);
});

test("notepaint funnel steps are allowlisted actions and carry no text", () => {
  const steps = ["note_written", "paint_pressed", "paint_signin_asked", "paint_failed", "painting_rejected"];
  for (const step of steps) assert.ok(VISIT_ACTIONS.includes(step), step);
  const visit = validateVisit({ ...snapshot(), inputs: ["keyboard"], actions: steps }, "https://notepaint.art");
  assert.deepEqual(visit.actions, steps);
  assert.equal(validateVisit({ ...snapshot(), actions: ["note_written:a fox"] }, "https://notepaint.art"), null);
});

test("media starts record their kind and a camera preview is not a media start", async () => {
  const { visitMediaStart } = await import("../public/aesthetic.computer/lib/visit-model.mjs");
  const { startVisitTracker } = await import("../public/aesthetic.computer/lib/visit-tracker.mjs");
  const live = { tagName: "VIDEO", srcObject: { getTracks: () => [] }, src: "blob:secret", title: "secret" };
  assert.deepEqual(visitMediaStart({ tagName: "AUDIO", src: "https://example.org/secret.mp3" }), ["media_started", "audio_started"]);
  assert.deepEqual(visitMediaStart({ tagName: "VIDEO", srcObject: null }), ["media_started", "video_started"]);
  assert.deepEqual(visitMediaStart(live), ["live_preview_started"]);
  assert.deepEqual(visitMediaStart({ tagName: "CANVAS" }), []);
  for (const action of ["audio_started", "video_started", "live_preview_started"]) assert.ok(VISIT_ACTIONS.includes(action));

  const target = () => {
    const listeners = new Map();
    return { addEventListener(type, fn) { listeners.set(type, [...(listeners.get(type) || []), fn]); },
      removeEventListener() {}, emit(type, event) { for (const fn of listeners.get(type) || []) fn(event); } };
  };
  const sent = [], doc = { ...target(), visibilityState: "visible", querySelectorAll: () => [], querySelector: () => null,
    referrer: "", hasFocus: () => true };
  const win = { ...target(), navigator: {}, crypto: { randomUUID }, performance: { now: () => 0 },
    location: { hostname: "sotce.net", pathname: "/write", search: "" },
    fetch: async (_url, options) => { sent.push(options.body); return { ok: true }; },
    setInterval: () => 1, clearInterval() {} };
  win.top = win;
  const api = startVisitTracker(win, doc);
  doc.emit("playing", { target: live });
  assert.deepEqual(JSON.parse(sent.at(-1)).actions, [], "nothing counts before interaction");
  win.emit("keydown", { isTrusted: true, target: {} });
  doc.emit("playing", { target: live });
  assert.deepEqual(JSON.parse(sent.at(-1)).actions, ["live_preview_started"]);
  doc.emit("playing", { target: { tagName: "AUDIO", src: "https://example.org/secret.mp3" } });
  assert.deepEqual(JSON.parse(sent.at(-1)).actions, ["live_preview_started", "media_started", "audio_started"]);
  assert.ok(!sent.join("").includes("secret"));
  assert.ok(validateVisit(JSON.parse(sent.at(-1)), "https://sotce.net"));
  api.stop();
});
