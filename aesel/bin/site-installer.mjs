#!/usr/bin/env node
// site-installer.mjs — makes aesel.app's home page the installer too.
//
//   curl -fsSL https://aesel.app | sh
//
// The page opens with an HTML comment holding system/public/aesel.sh. A
// browser reads the comment and moves on; a comment before <!doctype html>
// leaves the page in standards mode. sh, bash and zsh read the same bytes as
// a script: the first line, `<!--`, is a redirection from a file that does not
// exist (one "No such file" line, wiped on a terminal), the installer runs,
// and `: <<'AESEL_PAGE'` reads the rest of the page as a heredoc nobody uses,
// so the shell consumes the whole download and curl never sees a closed pipe.
// fish parses all of its input before running any of it and stops at `<!--`;
// typed in fish, `curl … | sh` still works, since sh is what reads it.
//
// node bin/site-installer.mjs          copy aesel.sh into the page
// node bin/site-installer.mjs --check  exit 1 when the page's copy is stale
//
// Edit the installer in system/public/aesel.sh, never in the page.

import { readFileSync, writeFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

const repo = join(dirname(fileURLToPath(import.meta.url)), "..", "..");
const scriptFile = join(repo, "system/public/aesel.sh");
const pageFile = join(repo, "system/public/aesel/index.html");
const END = "AESEL_PAGE";

const HEAD = `<!--
# aesel.app is this page and the Aesel installer at once. In a terminal:
#
#   curl -fsSL https://aesel.app | sh
#
# A browser reads everything from here to the closing comment mark as a
# comment. sh, bash and zsh read it as the installer below, then pass over the
# page as a heredoc. The first line costs one harmless "No such file" message,
# which the next line wipes on a terminal. The installer is
# system/public/aesel.sh, copied here by aesel/bin/site-installer.mjs.
[ -t 2 ] && printf '\\033[1A\\033[2K' >&2
AESEL_VIA=page
`;
const OPEN = `: <<'${END}'\n-->\n`;
const TAIL = `<!--\n${END}\nexit 0\n-->\n`;

// The page without any installer: from its doctype to its last </html>.
export function bare(page) {
  const start = page.search(/<!doctype html>/i);
  const close = page.lastIndexOf("</html>");
  if (start < 0 || close < 0) throw new Error("aesel.app's page has no <!doctype html> … </html>");
  return page.slice(start, close + "</html>".length) + "\n";
}

export function build(script, page) {
  const body = script.replace(/^#!.*\n/, "");
  for (const mark of ["-->", "--!>", "<!--"]) {
    if (body.includes(mark)) throw new Error(`aesel.sh contains ${mark}, which would end the page's comment`);
  }
  const html = bare(page);
  if (new RegExp(`^${END}$`, "m").test(html + body)) throw new Error(`a line reading ${END} would end the heredoc early`);
  return HEAD + body + OPEN + html + TAIL;
}

if (import.meta.url === `file://${process.argv[1]}`) {
  const page = readFileSync(pageFile, "utf8");
  const next = build(readFileSync(scriptFile, "utf8"), page);
  if (process.argv.includes("--check")) {
    if (page !== next) {
      console.error("aesel.app's installer is stale: run node aesel/bin/site-installer.mjs");
      process.exit(1);
    }
    console.log("aesel.app's installer matches system/public/aesel.sh.");
  } else if (page !== next) {
    writeFileSync(pageFile, next);
    console.log(`aesel.app now carries system/public/aesel.sh (${next.length} bytes).`);
  } else {
    console.log("aesel.app's installer was already current.");
  }
}
