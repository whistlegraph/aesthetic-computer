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
// It also stamps the installer's masthead. TITLE and LEDE in aesel.sh are
// written from system/public/aesel/masthead.json, the name and slogan aesel.app
// broadcasts (the TUI reads the same file over the network: src/masthead.mjs),
// and easel.sh, the installer under its old name, is aesel.sh with the older
// tarball.
//
// node bin/site-installer.mjs          stamp aesel.sh, write easel.sh, copy into the page
// node bin/site-installer.mjs --check  exit 1 when any of the three is stale
//
// Edit the installer in system/public/aesel.sh, never in the page or easel.sh;
// edit the masthead in masthead.json.

import { readFileSync, writeFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { validMasthead } from "../src/masthead.mjs";

const repo = join(dirname(fileURLToPath(import.meta.url)), "..", "..");
const scriptFile = join(repo, "system/public/aesel.sh");
const pageFile = join(repo, "system/public/aesel/index.html");
const easelFile = join(repo, "system/public/easel.sh");
const mastheadFile = join(repo, "system/public/aesel/masthead.json");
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

// The installer's colours by ink name (aesel.sh's look section).
const SHELL_INK = { purple: "PURPLE", pink: "PINK", green: "GREEN", red: "RED", orange: "ORANGE" };
const quoted = text => text.replace(/[\\"$`]/g, "\\$&");

// aesel.sh with its TITLE, LEDE and ASTERISK written from the masthead: the
// title bold in its ink, the sup straight after it in its own and spelled out
// after that in gray, as the TUI draws them; the slogan with its asterisk in
// pink; and the fine print as an address without its https://.
export function stamp(script, masthead) {
  const m = validMasthead(masthead);
  if (!m) throw new Error("masthead.json is not a masthead the installer can draw");
  const lines = {
    TITLE: `TITLE="\${BOLD}\${${SHELL_INK[m.ink.title]}}${quoted(m.title)}\${OFF}\${${SHELL_INK[m.ink.sup]}}${quoted(m.sup)}\${OFF}${m.spelled ? `\${DIM} ${quoted(m.spelled.sup)}\${OFF}` : ""}"`,
    LEDE: `LEDE="${quoted(m.slogan).replace("*", "${PINK}*${OFF}")}"`,
    ASTERISK: `ASTERISK="${quoted((m.asterisk || "").replace(/^https:\/\//, ""))}"`,
  };
  for (const [name, line] of Object.entries(lines)) {
    const at = new RegExp(`^${name}=.*$`, "m");
    if (!at.test(script)) throw new Error(`aesel.sh has no ${name}= line to stamp`);
    script = script.replace(at, () => line);
  }
  return script;
}

// The installer under its old name fetches the tarball under its old name.
export const easel = script => script.replace(/^TARBALL=aesel\.tar\.gz$/m, "TARBALL=easel.tar.gz");

if (import.meta.url === `file://${process.argv[1]}`) {
  const script = stamp(readFileSync(scriptFile, "utf8"), JSON.parse(readFileSync(mastheadFile, "utf8")));
  const wanted = [[scriptFile, script], [easelFile, easel(script)], [pageFile, build(script, readFileSync(pageFile, "utf8"))]];
  const stale = wanted.filter(([file, text]) => readFileSync(file, "utf8") !== text);
  const name = file => file.slice(repo.length + 1);
  if (process.argv.includes("--check")) {
    if (stale.length) {
      console.error(`Stale: ${stale.map(([file]) => name(file)).join(", ")}. Run node aesel/bin/site-installer.mjs`);
      process.exit(1);
    }
    console.log("aesel.sh, easel.sh and aesel.app's page agree with masthead.json and each other.");
  } else if (stale.length) {
    for (const [file, text] of stale) writeFileSync(file, text);
    console.log(`Wrote ${stale.map(([file]) => name(file)).join(", ")}.`);
  } else {
    console.log("aesel.sh, easel.sh and aesel.app's page were already current.");
  }
}
