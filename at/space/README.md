# Aesthetic Computer Space archive

The invite-only Space is `at:space/did:plc:k3k3wknzkcnekbnyde4dbatz/computer.aesthetic.space/self`. AC publishes one `computer.aesthetic.artwork` record per published tape and generated KidLisp sketch. Each record links to its playable AC page. The archive carries each work’s original date and public AC handle when one exists. Video files and program source stay at their existing addresses.

## Backfill and ongoing sync

On Neo, run `at/space/sync-from-lith.sh` to reconcile the full catalog. The LaunchAgent `computer.aesthetic.at-space-artwork` runs the same command every five minutes. It reads the public metadata from Lith, so older tapes without an ATProto video record are included. Saved KidLisp qualifies when its code appears in the Aesel sketch registry or its saved record carries a sketch marker. Drafts, hidden works and takedowns are excluded.

The first run requires the owner's archive grant. Start `node at/login-prototype/provision-space.mjs --catalog` from the repository root and open [archive setup on Neo](http://127.0.0.1:4289/). The four-hour Aesel health check uses its own grant. The sync waits until the archive grant exists.

Record keys are stable across retries. Each run compares the current records with the complete source inventory, updates changed attribution, and removes archive links for withdrawn works. Writes are batched and read back. If the PDS rejects a generated record key under its moderation rules, the sync isolates it, records its key in the private local file `artwork-held.json`, and continues with the other works. Check `~/.local/state/aesthetic-computer/at-space/artwork.log` for counts and `artwork.err` for failures.

## Reading the catalog from another app

An authorized Space reader can list `computer.aesthetic.artwork` through `com.atproto.space.listRecords`, with the Space reference above and AC’s DID as `repo`. Follow the returned cursor and use each record’s `value.url` to open the work. The public schema lives in AC’s public repository at `com.atproto.lexicon.schema/computer.aesthetic.artwork`. [Space records API](https://github.com/bluesky-social/atproto/blob/main/lexicons/com/atproto/space/listRecords.json)

A group directory looks for a group identity, public declaration and readable group profile. Grain also needs records in its own supported modality to display media natively. The AC archive uses its own collection, so integration requires a reader for the artwork schema. The reference host currently serves the `fyi.opensocial` namespace. [Atmosphere Groups specification](https://www.atmospheregroups.org/spec/) · [Reference host lexicons](https://www.atmospheregroups.org/reference/lexicons/) · [Grain’s group integration](https://atproto.com/blog/atmospheric-groups-intro)
