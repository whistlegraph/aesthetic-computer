# Aesel workers

A signed-in handle can submit engineering work from Prompt or RAX. Each
request gets a private thread, its Slab prox name and a six-character ticket
ID. The top-right HUD follows the job after the tab closes and reopens.
A deployment enables this per handle. The default is off.

| Type | Result |
| --- | --- |
| `aesel make the prompt caret larger` in Prompt | AC proposal |
| `aesel rax improve the drone sight` in either input | RAX proposal |
| `aesel ac fix the prompt on small screens` in either input | AC proposal |
| `aesel status` | Your current board |
| `aesel status abc123` | One ticket |
| `aesel cancel abc123` | Withdraw a queued or active proposal |
| `aesel follow abc123 check touch input too` | Continue a finished thread with the same prox |
| `aesel patch abc123` in Prompt | Download the reviewed diff |

In RAX use chat or the build prompt. A request without a project defaults
to RAX. For the keeper, the original `aesel TASK`, voice controls, `aesel
status` and `aesel retry ID` still use the [release listener](../rax/README.md#aesel-asks).
Use `aesel rax TASK` for a parallel proposal. A bare `aesel` in AC opens the
Aesel site. An address such as `/aesel~rax~fix~the~camera` only prefills the
line. Press Enter to send it.

**Ready** means a private patch passed review, syntax checks and its new
regression. For every handle but the keeper that is the last state: download
the patch, review it at its reported base, run `git apply --check FILE` and
the relevant project and browser tests before release. A follow-up includes
an earlier proposal only when both source revisions match.

The keeper's own ready patches are released without a download. The
[lander](#landing-the-keepers-patches) claims each one (**deploying**),
commits it on the knot's main and releases it. **Live** means production
serves that commit. Fleet keys still have no route to deploy: a worker can
only report a patch, and only the keeper's signed-in session can release one.

## libaesel

```js
import {engineering} from "./aesel/src/libaesel.mjs";
const work = engineering();
const {ask} = await work.submit("Keep the prompt caret in bounds", {project:"ac"});
const {board} = await work.status();
const {ask:current} = await work.status(ask.id);
if (current.status === "ready") {
  const {patch} = await work.patch(ask.id);
  // Inspect the diff as data.
}
```

Use `work.cancel(id)` or `work.follow(id, task)` on your own thread. For
network retries pass the same 32-character lowercase random hex `request`
to `submit`. The coordinator keys receipts by the verified AC subject.
A handle change or a reused display name cannot transfer an existing patch.

## Start with two warm slots

Use a dedicated Linux host. The operator keeps doctl, Git publishing
access and the keeper session elsewhere. Workers connect out to
`https://aesthetic.computer/rax/aesel/worker`. No new public listener,
database server or Cloudflare service is needed.

1. From a clean, reviewed release, bundle the worker and its public source
   snapshot. Use Node 24. Run the builder from the repository root.

   ```sh
   bash aesel/bin/fleet-release.sh /tmp/aesel-worker.tgz "$(git rev-parse HEAD)"
   ```

   Transfer the archive over a verified SSH connection. Compare
   `sha256sum aesel-worker.tgz` on the host with the builder's checksum.
   Use the reported 40-character Git revision as `REV` below. Only install
   trusted code. The archive contains the sandbox and service definitions.

2. On a fresh host install Node 24 at `/usr/local/bin/node`, Codex on the
   service PATH, Git, sudo and systemd. Run the following as root in a
   private directory. Keep the worker account dedicated to this service.

   ```sh
   set -eu
   umask 077
   : "${REV:?set REV to the reviewed commit}" "${MODEL:?choose the worker model}"
   useradd --system --user-group --create-home --home-dir /var/lib/aesel --shell /usr/sbin/nologin aesel
   install -d -m 0700 /etc/aesel
   install -d -m 0755 /opt/aesel-worker /usr/local/libexec
   dir=/opt/aesel-worker/$REV
   mkdir "$dir"
   tar -xzf aesel-worker.tgz -C "$dir" --no-same-owner
   chown -R root:aesel "$dir"
   chmod -R u=rwX,g=rX,o= "$dir"
   ln -s "$dir" /opt/aesel-worker/current
   cd "$dir"
   install -m 0644 aesel/bin/fleet-check.mjs /usr/local/libexec/aesel-check.mjs
   install -m 0644 aesel/bin/aesel-check.socket aesel/bin/aesel-check@.service /etc/systemd/system/
   install -m 0644 aesel/bin/fleet-worker.service /etc/systemd/system/aesel-worker.service
   systemctl daemon-reload
   systemd-analyze verify aesel-check.socket aesel-check@.service aesel-worker.service
   systemctl enable --now aesel-check.socket
   /usr/local/bin/node aesel/bin/fleet-worker.mjs enroll /etc/aesel/worker.json worker-01 2 "$MODEL"
   ```

   The last command creates a new secret once. Copy only its printed
   `name`, `slots` and `sha256` record into the coordinator. Use a unique
   name and key per host. The [systemd credential](https://www.freedesktop.org/software/systemd/man/latest/systemd.exec.html#Credentials)
   keeps the file out of arguments, the environment and the release.
   The worker runs with no capabilities and cannot elevate privileges.
   The mode-0600 Unix socket accepts one test per connection. Systemd starts
   each test under a temporary user with a private network and filesystem.
   The worker needs no sudo rule.

3. On the host, run the offline rehearsal as the service user. It verifies
   the real Prompt, view, HUD and audio imports, uses two scripted responses
   in a disposable loopback coordinator, runs actual sandbox checks and
   confirms ownership and cleanup. Then sign in to the dedicated Codex
   account using [device authentication](https://developers.openai.com/codex/auth/).

   ```sh
   cd /opt/aesel-worker/current
   sudo -H -u aesel /usr/local/bin/node aesel/test/fleet-rehearsal.mjs pack.json
   sudo -H -u aesel codex login --device-auth
   ```

   The worker uses the OpenAI Codex CLI with this ChatGPT profile. Its
   implementation and review turns are separate ephemeral threads using
   the same pinned model. Choose a model this account can use. On startup
   the worker verifies the model list and makes one small tool-free inference
   request before taking any work. A login failure puts all slots on hold.
   The worker retries after one to five minutes and repeats the inference
   check on recovery. Healthy workers check the catalog every five minutes
   without generating additional replies. There is no model fallback.

4. Set `AESEL_FLEET` in the **primary RAX service's private environment**.
   Substitute the digest produced by enrollment. Use a persistent, writable
   RAX state directory. Satellites never start their own queue.

   ```json
   {
     "handles": ["jeffrey"],
     "workers": [{"name":"worker-01","slots":2,"sha256":"<worker key digest>"}],
     "daily":48,
     "perAccount":4,
     "parallel":2
   }
   ```

   Add verified handles without `@` to sponsor their work. `["*"]` opens
   the allowance to every verified handle. The quotas count submissions per
   UTC day and concurrent jobs per account. They do not meter provider spend.
   Set provider limits separately. Add an optional `observer` digest for
   a read-only capacity key. Never reuse a worker key.

5. Release the coordinator and Prompt together using the normal full AC
   deployment from pushed main. Restart the primary with its new environment.
   A RAX-only page release cannot install the shared queue or update Prompt.
   Then start the worker and verify its slot count from the authorized account.

   ```sh
   systemctl enable --now aesel-worker.service
   journalctl -u aesel-worker.service -n 20 --no-pager
   ```

   `(await engineering().status()).board.online` reports slots seen in the last
   45 seconds. Send one small AC and one RAX request. Confirm distinct IDs
   and proxes on both HUDs. Download each patch and check it against the base.
   A missing or invalid coordinator configuration leaves remote work disabled.

## Landing the keeper's patches

`aesel/bin/fleet-land.mjs` runs on a host that holds the keeper's AC session
and can push to the knot. It needs no worker key. For each ready patch of the
keeper it:

1. Resets its own clone to the knot's main.
2. Checks the patch again on the trusted side: the same file lists the source
   pack is built from, no removals, renames or mode changes, one regression.
3. Applies it. A patch that no longer fits main fails as `stale`.
4. Runs the new regression on the merged tree in a transient unit with no
   network, home or checkout.
5. Commits with `comswizzle`, which restamps import hashes and rebuilds the
   disk worker, then pushes.
6. Releases with `ac-deploy rax` when only `rax/` changed, else the full
   `ac-deploy`, and marks the ask live when that verifies.

A push that lost a race or a release that did not verify is tried three times
from a fresh main, then fails as `release`. A patch nobody landed for a day
stays a proposal.

Make the clone once, on that host. Every job resets it, so keep nothing in it.

```sh
git clone --filter=blob:none --no-checkout git@knot.aesthetic.computer:aesthetic.computer/core ~/.local/share/aesel-land/core
cd ~/.local/share/aesel-land/core
git sparse-checkout set --no-cone /rax/ /system/public/aesthetic.computer/ /system/tests/ /system/scripts/ \
  /system/package.json /aesel/src/ /aesel/bin/ /aesel/package.json /slab/bin/ /lith/ /shared/ /xbox/live/ \
  /toolchain/ /slab/menuband/bin/ /.gitignore /private-products.json /package.json
git checkout main
git config --local aesel.lander true
git config --local user.name Aesel
git config --local user.email aesel@localhost
install -m 0644 aesel/bin/fleet-land.service ~/.config/systemd/user/aesel-land.service
systemctl --user daemon-reload && systemctl --user enable --now aesel-land.service
```

A release reads these from the host. None of them is a worker credential.

- `aesthetic-computer-vault` in the clone: a link to a clone of the vault
  repository, with the lith deploy key at `home/.ssh/id_rsa`. `ac-deploy rax`
  needs only that key.
- For the full `ac-deploy`, and so for an AC patch: read access to the vault
  repository (a read-only deploy key is enough; `ac-deploy` keeps its own
  products clone in `~/.cache/ac-deploy/vault`), the edge credentials in
  `~/.config/aesel-land/env`, and `esbuild` in `system/node_modules` at the
  version the Macs use, for the disk worker build. No `lith/.env` belongs
  there: without one a release keeps the server's environment as it is.

Make both vault clones with `--filter=blob:none`, the first with only
`/lith/.env.keys` checked out and the second with `git sparse-checkout set
products`. Add `node_modules` to the lander clone's `.git/info/exclude`. A
host that lacks the full set lists what it can release in a drop-in:
`--projects rax`. Read its work with `journalctl --user -u aesel-land`.

## Capacity with doctl

Run `node aesel/bin/fleet-capacity.mjs plan` on one operator machine
authenticated to the AC team. The command reads available sizes, tagged
Droplets and quota. Use the returned team digest in a local mode-0600 file
outside Git. The default plan puts two slots on one `s-4vcpu-8gb`. For
host failover, use the two-host plan below. Compare the live price and disk
columns before ordering. Each slot reserves a private working directory
before long polling. The planner targets one free slot above runnable demand
within the configured limits.

```json
{
  "team":"<team digest from plan>",
  "region":"sfo3",
  "size":"s-2vcpu-4gb",
  "warm":2,
  "maxDroplets":2,
  "maxMonthlyUSD":48,
  "sshKey":123456,
  "allowCreate":false
}
```

Enroll each host with **one slot** and its own worker name and credential.
Bring the first online before ordering the second. Confirm two slots online,
then stop one worker during a rehearsal job. The other host should receive
the same ticket and prox. Restart the first and confirm both slots return.

For live demand, generate a separate 32-byte random key in the operator's
private store. Set `observer` in this file to its lowercase hex encoding
and `observer` on the coordinator to SHA-256 of that hex string. The observer
sees counts and the oldest queue time. It cannot read tasks or take work.

```sh
node aesel/bin/fleet-capacity.mjs plan "$PRIVATE_FILE"
```

Only after approving the price, region, team and registered Ed25519 key,
set `allowCreate` to true and run `node aesel/bin/fleet-capacity.mjs add
"$PRIVATE_FILE" "$NAME_FROM_PLAN"`. Each invocation orders at most one blank
Ubuntu host tagged `aesel-worker`. Install and enroll it as above. If the
provider reply is lost, reconcile `~/.local/state/aesel/orders` against
doctl before any new order. The cap covers catalog prices for this tag,
excluding other infrastructure, extras and provider charges.
[DigitalOcean bills powered-off Droplets until destroyed](https://docs.digitalocean.com/products/droplets/details/pricing/).
The planner never destroys a host or buys one in response to a chat message.

## Operation and recovery

- The private SQLite database lives in `aesel-work` under RAX state. It
  stores task text and patches. Limit access to its directory and backups.
  Terminal jobs expire after seven days. The older keeper archive is separate.
- Each active job has a 45-second lease and a 15-minute deadline. A worker
  reports every five seconds. Shutdown returns the job immediately. A lost
  lease is reclaimed by the coordinator, with two attempts total. A stale
  reply cannot publish a patch. Unstarted requests expire after a day.
- A lost provider login or broken sandbox puts the host's slots on hold
  for a minute. A healthy host can pick up the same thread immediately.
  The affected worker checks its login and any failed sandbox before
  accepting more work.
- Source tools see selected public modules and tests. Additional public
  dependencies are mounted only for checks. The model gets a bounded edit,
  independent review and a correction opportunity. The new assertion must
  fail on the original and pass on the candidate. Test processes have no
  routable network, worker credential or repository checkout. Only fixed
  result labels leave the test process.
- Upgrade by staging a fresh revision alongside the old one. Stop the worker,
  point `current` at the new root-owned directory, install the sandbox and
  units from that release, reload systemd, rerun the rehearsal and restart.
  When upgrading from the sudo launcher, retire the dedicated `aesel-check`
  sudo rule and helper after verifying the socket. Keep the previous
  directory for rollback. Rotate a key by removing its digest, stopping the
  worker and enrolling a fresh private file. Rebuild from main regularly so
  follow-ups have a current base.
