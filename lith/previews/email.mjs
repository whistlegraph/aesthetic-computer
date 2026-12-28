// Compose AC mail draft fields locally. This command has no sending capability.
// Pipe the private issue response on stdin, never through process arguments.
import { readFileSync } from "node:fs";
import { resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { displayHost } from "./bar.mjs";

export function invitationDraft(stagingHost, site, pass, now = Date.now()) {
  const origin = "https://" + displayHost(stagingHost);
  const name = displayHost(site);
  const { link, expires } = pass || {};
  const base = origin + "/_preview/open#";
  if (
    typeof link !== "string" ||
    !link.startsWith(base) ||
    !/^[A-Za-z0-9_-]{43}$/.test(link.slice(base.length))
  )
    throw Error("Invitation must be for the configured preview");
  if (
    !Number.isSafeInteger(expires) ||
    expires * 1000 <= now ||
    expires * 1000 - now > 24 * 60 * 60 * 1000 + 60000
  )
    throw Error("Check the expiry of the newly issued invitation");
  const date = new Date(expires * 1000);
  const timeZone = "America/New_York";
  const day = date.toLocaleDateString("en-US", { month: "long", day: "numeric", timeZone }).toLowerCase();
  const time = date
    .toLocaleTimeString("en-US", { hour: "numeric", minute: "2-digit", timeZone })
    .toLowerCase()
    .replaceAll("\u202f", " ");
  return {
    from_account: "ac-mail",
    subject: name + " · private preview",
    body: [
      "[open your preview of " + name + "](" + link + ")",
      "this link works once, until " +
        day +
        " at " +
        time +
        " et. you’ll stay signed in for 7 days in the browser you use to open it.",
      "please don’t forward this link.",
    ].join("\n\n"),
  };
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  try {
    const [host, site] = process.argv.slice(2);
    process.stdout.write(
      JSON.stringify(invitationDraft(host, site, JSON.parse(readFileSync(0, "utf8")))) + "\n",
    );
  } catch {
    process.stderr.write("Expected a fresh private invitation and matching preview and display hosts.\n");
    process.exitCode = 1;
  }
}
