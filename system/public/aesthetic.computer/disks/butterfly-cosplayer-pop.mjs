// butterfly-cosplayer-pop, 26.12.07.14.08
// Play butterfly cosplayer pop! by Whistlegraph Dot Org.
// The same piece as `butterfly-cosplayer-pop!` (the spelled name), for links
// that lose the trailing "!".

import * as pop from "../lib/pop.mjs";

const MANIFEST_URL = "/aesthetic.computer/disks/pop/butterfly-cosplayer-pop.json";
let manifest = null;

async function boot($) {
  if (!manifest) {
    manifest = await fetch(MANIFEST_URL).then((r) => r.json());
  }
  return pop.boot($, manifest);
}

function paint($) { return pop.paint($); }
function sim($) { return pop.sim($); }
function act($) { return pop.act($); }
function leave($) { return pop.leave($); }
function receive($) { return pop.receive($); } // stream:* events from bios
function meta() {
  return manifest
    ? pop.meta(manifest)
    : { title: "butterfly cosplayer pop! — Whistlegraph Dot Org", desc: "Music by Jeffrey Scudder." };
}

export { boot, paint, sim, act, receive, leave, meta };
