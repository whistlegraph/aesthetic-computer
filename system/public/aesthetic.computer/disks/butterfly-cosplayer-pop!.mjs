// butterfly-cosplayer-pop!, 26.12.07.14.08
// Play butterfly cosplayer pop! by Whistlegraph Dot Org.
// The record is spelled with the "!", so this is the name to type.
// `butterfly-cosplayer-pop` is the same piece without it, for shared links whose
// autolinker drops a trailing "!". Both name one manifest (a disk cannot import
// a sibling disk, so each is its own thin wrapper around lib/pop.mjs).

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
