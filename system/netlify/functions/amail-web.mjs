// amail-web — the public `/amail` route on lith.
//
// A Gmail-style webmail for Amail: folders, a message list and a reading pane,
// in plain HTML. It signs in with the same Auth0 session the prompt keeps in
// localStorage, and talks only to /api/mail. The `mail` piece stays the
// canvas version. The page is system/public/amail.aesthetic.computer/index.html.

import { readFile } from "node:fs/promises";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const HERE = dirname(fileURLToPath(import.meta.url));
const PAGE = resolve(HERE, "../../public/amail.aesthetic.computer/index.html");

export async function handler() {
  return {
    statusCode: 200,
    headers: {
      "content-type": "text/html; charset=utf-8",
      "cache-control": "no-cache",
      "x-frame-options": "DENY",
      "referrer-policy": "no-referrer",
    },
    body: await readFile(PAGE, "utf8"),
  };
}
