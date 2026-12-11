// Where an Aesthetic Computer address opens. A piece or a profile belongs in
// the AC app when this machine has one: the Mac app and the Linux desktop app
// both answer `aesthetic://piece`, the same string that follows
// `aesthetic.computer/` on the web. Without an app the address stays https and
// opens in the browser, as it always did.
import { execFile } from "node:child_process";

// Pages that are web pages, not pieces: checkout, sign-in, documents, the API.
const WEB_ONLY = new Set(["api", "aesel", "braincells", "authorize", "login", "logout", "assets", "media", "papers"]);

/** `aesthetic://…` for an AC piece or profile address, or null when it should stay on the web. */
export function appLink(url) {
  let parsed;
  try { parsed = new URL(url); } catch { return null; }
  if (parsed.protocol !== "https:" || !["aesthetic.computer", "www.aesthetic.computer"].includes(parsed.hostname)) return null;
  if (parsed.port || parsed.username || parsed.password || parsed.search || parsed.hash) return null;
  const piece = parsed.pathname.replace(/^\/+|\/+$/g, "");
  if (!piece) return "aesthetic://prompt";
  const first = piece.split("/")[0];
  // A file name (privacy-policy.html, a .pdf, an image) is a document.
  if (WEB_ONLY.has(first.toLowerCase()) || /\.[a-z0-9]{2,5}$/i.test(piece)) return null;
  if (!/^[@$]?[\w~:.^%+,!*'()-]+(?:\/[\w~:.^%+,!*'()-]+)*$/.test(piece)) return null;
  return `aesthetic://${piece}`;
}

const ask = (command, args) => new Promise((resolve) => {
  execFile(command, args, { timeout: 4000 }, (error, stdout) => resolve(error ? "" : String(stdout).trim()));
});

/** The app registered for aesthetic:// on this machine: its path or desktop entry, '' when there is none. */
export function schemeHandler(platform = process.platform, run = ask) {
  if (platform === "darwin")
    return run("/usr/bin/osascript", ["-l", "JavaScript", "-e",
      'ObjC.import("AppKit"); const u=$.NSWorkspace.sharedWorkspace.URLForApplicationToOpenURL($.NSURL.URLWithString("aesthetic://prompt")); u.isNil()?"":ObjC.unwrap(u.path)']);
  if (platform === "linux") return run("xdg-mime", ["query", "default", "x-scheme-handler/aesthetic"]);
  return Promise.resolve("");
}

let answers = false;
let asked = null;
/** Ask once whether an AC app answers aesthetic://. Links stay on the web until it says yes. */
export function findApp(options = {}) {
  asked ??= schemeHandler(options.platform, options.run).then((handler) => {
    answers = Boolean(handler) && !process.env.AESEL_AC_LINKS_WEB;
    return answers;
  }, () => false);
  return asked;
}
export const appAnswers = () => answers;
/** Test seam: forget what was learned about this machine. */
export function forgetApp(value = false) { answers = value; asked = null; }

/** The address to hand the operating system: the app's when it answers, the given one otherwise. */
export const preferApp = (url, has = answers) => (has && appLink(url)) || url;
