#!/usr/bin/env fish
# lith Deployment Script
# Deploys the AC monolith (frontend + API) to DigitalOcean droplet

set RED '\033[0;31m'
set GREEN '\033[0;32m'
set YELLOW '\033[1;33m'
set NC '\033[0m'

set SCRIPT_DIR (dirname (status --current-filename))
set REPO_ROOT (realpath "$SCRIPT_DIR/..")
set VAULT_DIR "$SCRIPT_DIR/../aesthetic-computer-vault"
set SSH_KEY "$VAULT_DIR/home/.ssh/id_rsa"
set SERVICE_ENV "$VAULT_DIR/lith/.env"
set LITH_USER "root"
set REMOTE_DIR "/opt/ac"
set DEFAULT_LITH_HOST "lith.aesthetic.computer"
set DEFAULT_LITH_DROPLET_NAME "ac-lith"
set TARGET_HOST $DEFAULT_LITH_HOST
set TARGET_DROPLET_NAME $DEFAULT_LITH_DROPLET_NAME
# ⏩ Run directly (not through ac-deploy, which does the same), skip the AC
# performance guard's git shim: ~0.7 s a call on a busy Mac, dozens of calls.
# It only guards `worktree add`, which a deploy never does.
# (On PATH, so node and everything else this starts get it too.)
if string match -q '*AC performance guard Git shim*' -- (head -c 300 (command -s git) 2>/dev/null | string collect)
    set -l real_git /usr/bin/git
    set -l shim_dir (dirname (realpath (command -s git)))
    test -f $shim_dir/real-git; and read real_git < $shim_dir/real-git
    set -g DEPLOY_GIT_BIN (mktemp -d -t acd-git)
    ln -s $real_git $DEPLOY_GIT_BIN/git
    set -gx PATH $DEPLOY_GIT_BIN $PATH
end
# The knot is never waited on forever (ac-deploy sets the same): one shared
# connection, 8 s to connect, a transfer quiet for 15 s dropped.
if not set -q GIT_SSH_COMMAND; and not set -q GIT_SSH; and not git -C $REPO_ROOT config --get core.sshCommand >/dev/null
    set -gx GIT_SSH_COMMAND "ssh -o ConnectTimeout=8 -o ServerAliveInterval=5 -o ServerAliveCountMax=3 -o ControlMaster=auto -o ControlPersist=90s -o ControlPath=~/.ssh/ac-deploy-%C"
end
# (Read from .git/HEAD: a git call just for this was 2 s through the shim.)
set LOCAL_BRANCH (string replace -rf '^ref: refs/heads/' '' < $REPO_ROOT/.git/HEAD 2>/dev/null; or git -C $REPO_ROOT branch --show-current 2>/dev/null)
set TARGET_BRANCH $LOCAL_BRANCH

if set -q LITH_HOST
    set TARGET_HOST $LITH_HOST
end

if set -q LITH_DROPLET_NAME
    set TARGET_DROPLET_NAME $LITH_DROPLET_NAME
end

if set -q DEPLOY_BRANCH
    set TARGET_BRANCH $DEPLOY_BRANCH
end

if test -z "$TARGET_BRANCH"
    set TARGET_BRANCH main
end

function ssh_ok --argument host
    ssh -i $SSH_KEY -o StrictHostKeyChecking=no -o ConnectTimeout=10 $LITH_USER@$host "echo ok" &>/dev/null
end

function get_do_token
    if set -q DIGITALOCEAN_ACCESS_TOKEN
        echo $DIGITALOCEAN_ACCESS_TOKEN
        return 0
    end

    if set -q DO_TOKEN
        echo $DO_TOKEN
        return 0
    end

    for token_file in \
        "$VAULT_DIR/help/deploy.env" \
        "$VAULT_DIR/judge/deploy.env" \
        "$VAULT_DIR/oven/deploy.env" \
        "$VAULT_DIR/at/deploy.env"
        if not test -f $token_file
            continue
        end

        set token_line (rg -m1 '^DO_TOKEN=' $token_file)
        if test -n "$token_line"
            string replace -r '^DO_TOKEN=' '' -- $token_line
            return 0
        end
    end

    return 1
end

function get_lith_host_from_do
    if not command -sq doctl
        return 1
    end

    set do_token (get_do_token)
    if test -z "$do_token"
        return 1
    end

    set row (env DIGITALOCEAN_ACCESS_TOKEN="$do_token" \
        doctl compute droplet list --format Name,PublicIPv4 --no-header 2>/dev/null | \
        rg "^$TARGET_DROPLET_NAME\\s")

    if test -z "$row"
        return 1
    end

    set compact_row (string replace -ra '\s+' ' ' -- (string trim -- $row))
    set fields (string split ' ' -- $compact_row)

    if test (count $fields) -lt 2
        return 1
    end

    echo $fields[2]
end

# Check for required files. If the plaintext key is missing but the GPG-armored
# vault copy exists, ask the slab menubar daemon for the passphrase and
# decrypt to a tempfile we use for this run only.
set DECRYPTED_KEY ""
set DEPLOY_NOTICE ""
set -g DEPLOY_CLAIM ""
# ⏱️ When each badge stage began, for the deploy history (release-info.mjs deployHistory).
set -g DEPLOY_STARTED (perl -MTime::HiRes=time -e 'printf "%d", time*1000')
set -g DEPLOY_MARKS
function deploy_mark
    set -ga DEPLOY_MARKS (perl -MTime::HiRes=time -e 'printf "%d", time*1000')
end
# 🔌 One SSH connection for the whole deploy: every ssh and scp below (and in
# the products helper) rides it, ~50 ms a call instead of ~450 ms for a new
# handshake. Closed on exit (cleanup_release).
#
# The socket is this deploy's own ($fish_pid). It used to be one path per host,
# so a second deploy from this machine rode the first one's connection, and
# when either exited its `-O exit` below cut the other off mid-release
# (ssh status 255). The keepalive holds the connection through the release's
# quiet stretches (a handoff, the database probe) and notices a dead one.
set -g DEPLOY_SSH_SOCK /tmp/acd-$fish_pid-%C
function ssh --wraps ssh
    command ssh -o ControlMaster=auto -o ControlPath=$DEPLOY_SSH_SOCK -o ControlPersist=120 -o ServerAliveInterval=10 -o ServerAliveCountMax=6 $argv
end
function scp --wraps scp
    command scp -o ControlMaster=auto -o ControlPath=$DEPLOY_SSH_SOCK -o ControlPersist=120 -o ServerAliveInterval=10 -o ServerAliveCountMax=6 $argv
end
function cleanup_release --on-event fish_exit
    if string match -qr '^/run/ac-deploy/notice\.[a-zA-Z0-9]+$' -- "$DEPLOY_NOTICE"
        ssh -o BatchMode=yes -o ConnectTimeout=5 -i "$SSH_KEY" "$LITH_USER@$TARGET_HOST" "rm -f '$DEPLOY_NOTICE' '$DEPLOY_NOTICE.subject'"
    end
    if string match -qr '^/run/ac-deploy/claim\.[a-zA-Z0-9]+$' -- "$DEPLOY_CLAIM"
        ssh -o BatchMode=yes -o ConnectTimeout=5 -i "$SSH_KEY" "$LITH_USER@$TARGET_HOST" "rm -f '$DEPLOY_CLAIM'"
    end
    command ssh -o ControlPath=$DEPLOY_SSH_SOCK -O exit "$LITH_USER@$TARGET_HOST" 2>/dev/null
    set -q DEPLOY_GIT_BIN; and rm -rf $DEPLOY_GIT_BIN
    if test -n "$DECRYPTED_KEY"; and test -f $DECRYPTED_KEY
        rm -f $DECRYPTED_KEY
    end
end

if not test -f $SSH_KEY
    set GPG_KEY "$SSH_KEY.gpg"
    if not test -f $GPG_KEY
        echo -e "$RED x SSH key not found: $SSH_KEY (and no $GPG_KEY to decrypt)$NC"
        exit 1
    end

    set HELPER "$REPO_ROOT/slab/bin/ac-passphrase"
    if not test -x $HELPER
        echo -e "$RED x Vault is encrypted but $HELPER is missing/not executable.$NC"
        exit 1
    end

    echo -e "$GREEN-> Requesting vault passphrase via slab daemon...$NC"
    set passphrase ($HELPER vault 600)
    if test -z "$passphrase"
        echo -e "$RED x No passphrase provided; aborting.$NC"
        exit 1
    end

    set DECRYPTED_KEY (mktemp -t ac-lith-key)
    chmod 600 $DECRYPTED_KEY
    if not echo -n "$passphrase" | gpg --batch --pinentry-mode loopback \
            --passphrase-fd 0 --decrypt $GPG_KEY >$DECRYPTED_KEY 2>/dev/null
        rm -f $DECRYPTED_KEY
        set DECRYPTED_KEY ""
        echo -e "$RED x Failed to decrypt $GPG_KEY (wrong passphrase?).$NC"
        exit 1
    end
    set SSH_KEY $DECRYPTED_KEY
end

# Env upload is optional: if the vault has a lith/.env we upload it, otherwise
# we trust the env already present on the server at /opt/ac/system/.env.
set UPLOAD_ENV true
# Source-only releases can explicitly retain the working server environment.
# This uses the existing no-upload path; it never accepts an unverified local env.
if test "$DEPLOY_PRESERVE_ENV" = "1"
    echo -e "$GREEN   Preserving the existing production environment (DEPLOY_PRESERVE_ENV=1).$NC"
    set UPLOAD_ENV false
else if not test -f $SERVICE_ENV
    echo -e "$YELLOW   Service env not found: $SERVICE_ENV$NC"
    echo -e "$YELLOW   Skipping env upload; preserving existing /opt/ac/system/.env on the server.$NC"
    set UPLOAD_ENV false
else if not rg -q '^DEPLOY_SECRET=' $SERVICE_ENV
    echo -e "$RED x DEPLOY_SECRET missing from $SERVICE_ENV$NC"
    echo -e "$YELLOW   Remove the file or add DEPLOY_SECRET. lith reads this file via /opt/ac/system/.env on the server.$NC"
    exit 1
end

# The upload replaces the server's env wholesale, so a key set by hand on lith
# and never written to the vault dies on the next deploy (the Whistlegraph
# turn worker's secret did, 2026-10-11). lith/.env.keys names every key that
# must survive; refuse rather than ship an env that is missing one.
set ENV_KEYS "$VAULT_DIR/lith/.env.keys"
if test "$UPLOAD_ENV" = true; and test -f $ENV_KEYS
    set missing_keys
    # (One read of the env, not one rg per required key: that took 9 s.)
    set -l present (string match -rg '^([A-Za-z0-9_]+)=.' < $SERVICE_ENV)
    for key in (string match -rv '^\s*(#|$)' < $ENV_KEYS | string trim)
        contains -- $key $present; or set -a missing_keys $key
    end
    if test (count $missing_keys) -gt 0
        echo -e "$RED x $SERVICE_ENV is missing keys that lith/.env.keys requires: $missing_keys$NC"
        exit 1
    end
end

# Test SSH connection
echo -e "$GREEN-> Testing SSH connection to $TARGET_HOST...$NC"
if not ssh_ok $TARGET_HOST
    set fallback_host (get_lith_host_from_do)

    if test -n "$fallback_host"; and test "$fallback_host" != "$TARGET_HOST"
        echo -e "$YELLOW   Falling back to DigitalOcean droplet $TARGET_DROPLET_NAME at $fallback_host.$NC"
        set TARGET_HOST $fallback_host
    end

    if not ssh_ok $TARGET_HOST
        echo -e "$RED x Cannot connect to $TARGET_HOST$NC"
        exit 1
    end
end

echo -e "$GREEN-> Connected to $TARGET_HOST.$NC"

# 🚩 Claim lith before anything moves. lith/webhook.sh (a GitHub push, up to a
# minute after ours) waits while a claim or notice is live, so it no longer
# resets the checkout and restarts lith in the middle of this deploy. The same
# call notes what lith is on now, the rollback point (PREVIOUS_HEAD below),
# and the last commit a full deploy shipped (.git/ac-deployed).
set -l CLAIM_INFO (ssh -i "$SSH_KEY" "$LITH_USER@$TARGET_HOST" "install -d -m 755 /run/ac-deploy && find /run/ac-deploy -name 'claim.*' -mmin +15 -delete && f=\$(mktemp /run/ac-deploy/claim.XXXXXXXX) && chmod 644 \"\$f\" && echo \"\$f\" && git -C $REMOTE_DIR rev-parse HEAD && (cat $REMOTE_DIR/.git/ac-deployed 2>/dev/null || echo none) && (sha256sum $REMOTE_DIR/system/.env 2>/dev/null | cut -c1-64 || echo none)")
set DEPLOY_CLAIM $CLAIM_INFO[1]
set -g HEAD_AT_CLAIM $CLAIM_INFO[2]
set -g LAST_DEPLOYED $CLAIM_INFO[3]
# ⏩ The env lith runs with is byte for byte this one: nothing to check or upload.
set -g ENV_SAME false
if test "$UPLOAD_ENV" = true; and test -f "$SERVICE_ENV"; and test "$CLAIM_INFO[4]" = (shasum -a 256 "$SERVICE_ENV" | cut -c1-64)
    set ENV_SAME true
    echo -e "$GREEN   environment unchanged on $TARGET_HOST — not checked or uploaded$NC"
end

# Deploy from pushed git state only. This avoids production drift from local rsync overlays.
echo -e "$GREEN-> Verifying origin/$TARGET_BRANCH...$NC"
# ⏩ Ask the knot which commit it holds (one round trip); fetch only when this
# checkout does not have it yet (after our own push it always does).
# (ac-deploy fetched the knot's main a moment ago and says which commit it is.)
if string match -qr '^[a-f0-9]{40}$' -- "$AC_DEPLOY_SHA"; and test "$TARGET_BRANCH" = main
    set ORIGIN_HEAD $AC_DEPLOY_SHA
else
    set ORIGIN_HEAD (git -C $REPO_ROOT ls-remote origin refs/heads/$TARGET_BRANCH | string split -f1 \t)
end
if string match -qr '^[a-f0-9]{40}$' -- "$ORIGIN_HEAD"; and git -C $REPO_ROOT cat-file -e "$ORIGIN_HEAD^{commit}" 2>/dev/null
    git -C $REPO_ROOT update-ref refs/remotes/origin/$TARGET_BRANCH $ORIGIN_HEAD
else
    git -C $REPO_ROOT fetch origin $TARGET_BRANCH --quiet
    set ORIGIN_HEAD (git -C $REPO_ROOT rev-parse origin/$TARGET_BRANCH)
end

# A feature branch must carry the current production routes and assets. An old
# branch deployment previously removed mime.ac and served the AC prompt there.
if test "$TARGET_BRANCH" != "main"
    if not git -C $REPO_ROOT fetch origin main --quiet
        echo -e "$RED x Could not verify current main; leaving production unchanged.$NC"
        exit 1
    end
    if not git -C $REPO_ROOT merge-base --is-ancestor origin/main $ORIGIN_HEAD
        echo -e "$RED x $TARGET_BRANCH is missing current main; deployment would roll back live changes.$NC"
        echo -e "$YELLOW   Rebase or merge origin/main into the branch, then push and deploy again.$NC"
        exit 1
    end
end

# (ac-deploy names the commit in AC_DEPLOY_SHA after making its own check, which
# lets a commit the hook just pushed go out past another session's newer one.)
if test "$LOCAL_BRANCH" = "$TARGET_BRANCH"; and not string match -qr '^[a-f0-9]{40}$' -- "$AC_DEPLOY_SHA"
    set LOCAL_HEAD (git -C $REPO_ROOT rev-parse HEAD)
    # A behind checkout is safe: production uses origin's pushed commit below.
    # Refuse only local commits not preserved on the deployment branch.
    if not git -C $REPO_ROOT merge-base --is-ancestor $LOCAL_HEAD $ORIGIN_HEAD
        echo -e "$RED x Local $TARGET_BRANCH is ahead of or diverged from origin/$TARGET_BRANCH.$NC"
        echo -e "$YELLOW   Push first. This deploy script no longer rsyncs uncommitted or unpushed code into production.$NC"
        exit 1
    end
end

# Validate the environment before any production checkout or product changes.
# Note: lith.service reads EnvironmentFile=/opt/ac/system/.env, so the canonical
# vault source lives at aesthetic-computer-vault/lith/.env and is uploaded into
# system/.env on the remote host.
if test $UPLOAD_ENV = true; and test $ENV_SAME = false
    # The env is the one thing a deploy ships without ever trying it first, and
    # on 2026-08-09 a stale MongoDB password rode one up and took every
    # database-backed endpoint down for fourteen hours. Try the credential from
    # here; a password that will not open the database on this machine will not
    # open it on the server either.
    echo -e "$GREEN-> Verifying environment credentials...$NC"
    node $REPO_ROOT/lith/verify-env.mjs $SERVICE_ENV
    set verify_status $status
    if test $verify_status -eq 2
        # This machine cannot reach the database (silo allowlists addresses),
        # which says nothing about the password. Ask the machine that has to
        # use it: run this revision's verifier on the server with the env on
        # stdin, so nothing is written there until the credential has opened
        # the database. Only the word "authenticates" passes: an unverified
        # run exits 0 too.
        echo -e "$YELLOW   Trying the credential from $TARGET_HOST instead...$NC"
        set remote_verifier /tmp/ac-verify-env.(random).mjs
        set verify_status 1
        if ssh -i $SSH_KEY $LITH_USER@$TARGET_HOST "cat > $remote_verifier" < $REPO_ROOT/lith/verify-env.mjs
            set remote_verdict (ssh -i $SSH_KEY $LITH_USER@$TARGET_HOST "cd $REMOTE_DIR/system && node $remote_verifier /dev/stdin; rm -f $remote_verifier" < $SERVICE_ENV 2>&1)
            printf '%s\n' $remote_verdict
            string match -q '*authenticates*' -- $remote_verdict; and set verify_status 0
        end
    end
    if test $verify_status -ne 0
        echo -e "$RED x Refusing to upload an environment that cannot reach its database.$NC"
        echo -e "$YELLOW   $SERVICE_ENV is stale. Production is untouched — the running$NC"
        echo -e "$YELLOW   env on $TARGET_HOST is still whatever last worked.$NC"
        exit 1
    end
    # The upload replaces the server's env wholesale, and every Mac carries its
    # own copy of the vault env. On 2026-10-14 blueberry deployed a copy that
    # neo had outgrown by seven keys, and No Paint's cloud catalog and the
    # choir uploads went dark with no error anywhere. lith/.env.keys only
    # catches keys someone remembered to list, so compare against the server
    # itself: refuse to ship an env that drops a key lith is running with.
    # DEPLOY_ENV_DROP="KEY OTHER_KEY" names keys you mean to retire.
    echo -e "$GREEN-> Comparing environment keys with $TARGET_HOST...$NC"
    set remote_keys (ssh -i $SSH_KEY $LITH_USER@$TARGET_HOST "cut -d= -f1 $REMOTE_DIR/system/.env 2>/dev/null | grep -E '^[A-Z0-9_]+\$' | sort -u")
    set local_keys (string match -rg '^([A-Z0-9_]+)=' < $SERVICE_ENV | sort -u)
    set dropped_keys
    for key in $remote_keys
        contains -- $key $local_keys; or contains -- $key (string split ' ' -- "$DEPLOY_ENV_DROP"); or set -a dropped_keys $key
    end
    set added_keys
    for key in $local_keys
        contains -- $key $remote_keys; or set -a added_keys $key
    end
    if test (count $dropped_keys) -gt 0
        echo -e "$RED x $SERVICE_ENV would drop keys $TARGET_HOST is running with: $dropped_keys$NC"
        echo -e "$YELLOW   This Mac's vault env is stale. Copy lith/.env from the Mac that deployed last$NC"
        echo -e "$YELLOW   (or merge the missing lines in), then deploy again. To retire a key on purpose,$NC"
        echo -e "$YELLOW   run with DEPLOY_ENV_DROP=\"$dropped_keys\". Production is untouched.$NC"
        exit 1
    end
    if test (count $added_keys) -gt 0
        echo -e "$GREEN   adding keys: $added_keys$NC"
    end
end

# Operational privacy must not disable server-side diagnostics at cutover.
if test "$UPLOAD_ENV" = true
    if not rg -q '^LITH_OPERATIONS_TOKEN=.' "$SERVICE_ENV"
        echo -e "$RED x Prepare LITH_OPERATIONS_TOKEN in the private Lith environment before release.$NC"
        exit 1
    end
else if not ssh -i "$SSH_KEY" "$LITH_USER@$TARGET_HOST" "grep -q '^LITH_OPERATIONS_TOKEN=.' '$REMOTE_DIR/system/.env'"
    echo -e "$RED x Production needs LITH_OPERATIONS_TOKEN before operational routes become private.$NC"
    exit 1
end

# Unique notices let concurrent releases finish independently. A killed deploy expires.
set DEPLOY_NOTICE (ssh -i "$SSH_KEY" "$LITH_USER@$TARGET_HOST" "install -d -m 755 /run/ac-deploy && find /run/ac-deploy -name 'notice.*' -mmin +15 -delete && f=\$(mktemp /run/ac-deploy/notice.XXXXXXXX) && chmod 644 \"\$f\" && echo \"\$f\"")

deploy_mark # preparing
# Only the public subject of the pinned incoming revision is shown in the badge.
if test -n "$DEPLOY_NOTICE"
    git -C "$REPO_ROOT" show -s --format=%s "$ORIGIN_HEAD" | ssh -i "$SSH_KEY" "$LITH_USER@$TARGET_HOST" "umask 022 && cat > '$DEPLOY_NOTICE.subject'"
end

# Freeze the private revision and backup the installed products before reset.
source "$REPO_ROOT/toolchain/private-products-deploy.fish"
prepare_private_products "$REPO_ROOT" "$SSH_KEY" "$LITH_USER@$TARGET_HOST" "$REMOTE_DIR" node "$ORIGIN_HEAD" skip-unchanged; or exit 1

echo -e "$GREEN-> Deploying branch $TARGET_BRANCH at $ORIGIN_HEAD...$NC"
# What lith was on when this deploy claimed it, unless a push had already
# moved it to the incoming commit; then the last commit a full deploy shipped.
set PREVIOUS_HEAD ""
for candidate in "$HEAD_AT_CLAIM" "$LAST_DEPLOYED"
    if string match -qr '^[a-f0-9]{40}$' -- "$candidate"; and test "$candidate" != "$ORIGIN_HEAD"
        set PREVIOUS_HEAD $candidate
        break
    end
end
test -n "$PREVIOUS_HEAD"; or set PREVIOUS_HEAD (ssh -i $SSH_KEY $LITH_USER@$TARGET_HOST "cd $REMOTE_DIR && git rev-parse HEAD")
if test -z "$PREVIOUS_HEAD"
    echo -e "$RED x Could not resolve the currently deployed commit.$NC"
    exit 1
end

# 🚀 The release itself runs on lith (lith/release.sh): one SSH call, every
# step local to the server. This Mac only decides what needs its vault (a new
# env, Spaces credentials when the amxd must build, Cloudflare credentials) and
# hands those over as exports at the top of the script's stdin — never on a
# command line. DEPLOY_LEGACY=1, or a rax round-reset wait, takes the
# step-by-step path below instead. (2026-12-03, @jeffrey: "start with 7".)
if test "$DEPLOY_LEGACY" != 1; and test -z "$RAX_RELEASE_RESET"
    # (One whole export line, so a value with newlines in it stays one value.)
    function bash_export
        printf "export %s='%s'\n" $argv[1] (string replace -a "'" "'\\''" -- "$argv[2]" | string collect)
    end
    if not git -C $REPO_ROOT diff --quiet $PREVIOUS_HEAD $ORIGIN_HEAD -- rax system/public/aesthetic.computer/lib/rax-sheet.mjs
        echo -e "$YELLOW   rax changed; deploying without waiting for a round reset (set RAX_RELEASE_RESET to wait).$NC"
    end
    # amxd: only when one of its inputs moved (ac-m4l/build-notepat.mjs INPUT_PATHS).
    set -l amxd_run 0
    set -l spaces_env ""
    if not git -C "$REPO_ROOT" diff --quiet "$PREVIOUS_HEAD" "$ORIGIN_HEAD" -- system/public/aesthetic.computer/disks/notepat-remote.mjs system/public/aesthetic.computer/bios.mjs system/public/aesthetic.computer/lib/ oven/bundler.mjs ac-m4l/build-notepat.mjs 2>/dev/null
        set amxd_run 1
        if test -f "$VAULT_DIR/spaces/.env"
            set spaces_env (grep -E '^[A-Za-z_][A-Za-z0-9_]*=' "$VAULT_DIR/spaces/.env" | string collect)
        else if test -f "$VAULT_DIR/spaces/.env.gpg"
            set -l bounded ""
            command -q timeout; and set bounded "timeout 20"
            command -q gtimeout; and test -z "$bounded"; and set bounded "gtimeout 20"
            if test -n "$passphrase"
                set spaces_env (echo -n "$passphrase" | sh -c "$bounded gpg --batch --pinentry-mode loopback --passphrase-fd 0 -d \"\$1\" 2>/dev/null | grep -E '^[A-Za-z_][A-Za-z0-9_]*='" sh "$VAULT_DIR/spaces/.env.gpg" | string collect)
            else
                set spaces_env (sh -c "$bounded gpg --batch --pinentry-mode loopback -d \"\$1\" 2>/dev/null </dev/null | grep -E '^[A-Za-z_][A-Za-z0-9_]*='" sh "$VAULT_DIR/spaces/.env.gpg" | string collect)
            end
        end
    end
    # Cloudflare: the first value for each key across the vault's env files (an exported one wins).
    set -l cf_files $SERVICE_ENV "$VAULT_DIR/.devcontainer/envs/devcontainer.env" "$VAULT_DIR/oven/deploy.env" "$VAULT_DIR/nanos/conductor.env" "$VAULT_DIR/help/deploy.env" "$VAULT_DIR/at/deploy.env"
    set -l cf_email $CLOUDFLARE_EMAIL; set -l cf_key $CLOUDFLARE_API_KEY; set -l cf_token $CLOUDFLARE_API_TOKEN
    for pair in "cf_email CLOUDFLARE_EMAIL" "cf_key CLOUDFLARE_API_KEY" "cf_token CLOUDFLARE_API_TOKEN"
        set -l var (string split ' ' -- $pair)[1]; set -l key (string split ' ' -- $pair)[2]
        test -n "$$var"; and continue
        for f in $cf_files
            test -f $f; or continue
            set -l line (string match -r "^(?:export )?$key=.*" < $f)[1]
            if test -n "$line"
                set $var (string replace -r "^(export )?$key=" '' -- $line | string trim --chars '"\'')
                break
            end
        end
    end
    # The env, staged beside the product snapshot when it differs from lith's.
    set -l env_staged 0
    if test "$UPLOAD_ENV" = true; and test $ENV_SAME = false
        echo -e "$GREEN-> Staging the new environment...$NC"
        scp -q -i $SSH_KEY $SERVICE_ENV $LITH_USER@$TARGET_HOST:$PRODUCT_REMOTE_STAGE/lith.env.next; or exit 1
        set env_staged 1
    end
    # ⏩ The commit's objects go from this Mac to lith over the SSH connection
    # already open, so lith need not fetch from the knot, which serves fetches
    # slowly for ~30 s after every push (22:38:56 → 22:39:33 on 12-03, and a
    # deploy rolled back on it). The knot still decides what ships: ORIGIN_HEAD
    # is its main. If this fails, release.sh fetches from the knot as before.
    set -l handed (perl -MTime::HiRes=time -e 'printf "%d", time*1000')
    if env GIT_SSH_COMMAND="ssh -i $SSH_KEY -o ControlMaster=auto -o ControlPath=$DEPLOY_SSH_SOCK -o ControlPersist=120 -o ServerAliveInterval=5 -o ServerAliveCountMax=3" \
            git -C $REPO_ROOT push -q --no-verify $LITH_USER@$TARGET_HOST:$REMOTE_DIR +$ORIGIN_HEAD:refs/deploy/incoming 2>/dev/null
        echo -e "$GREEN-> Handed "(string sub -l 10 $ORIGIN_HEAD)" to lith directly ("(math (perl -MTime::HiRes=time -e 'printf "%d", time*1000') - $handed)" ms)$NC"
    else
        echo -e "$YELLOW ! Could not hand the commit to lith; it fetches from the knot.$NC"
    end
    set -l probe aesthetic.computer
    set -q LITH_PROBE_HOST; and set probe $LITH_PROBE_HOST
    # lith takes the whole script before running any of it, ignores the hangup
    # a lost connection sends, and leaves its exit status where a later
    # connection can read it. Streamed into `bash -s`, a drop stopped the
    # release wherever it stood: checked out but not restarted, or restarted
    # but not purged. Output goes to a log as well, for the part nobody saw.
    set -l release_result /run/ac-deploy/release.$fish_pid.(random)
    set -l release_runner "install -d -m 755 /run/ac-deploy && find /run/ac-deploy -name 'release.*' -mmin +120 -delete; f=\$(mktemp /run/ac-deploy/release-script.XXXXXX) && cat > \"\$f\" && trap '' HUP PIPE && { bash \"\$f\"; echo \$? > $release_result; } 2>&1 | tee -p $release_result.log; rm -f \"\$f\"; exit \$(cat $release_result)"
    begin
        for pair in "REMOTE_DIR $REMOTE_DIR" "TARGET_BRANCH $TARGET_BRANCH" "ORIGIN_HEAD $ORIGIN_HEAD" "PREVIOUS_HEAD $PREVIOUS_HEAD" \
                "DEPLOY_NOTICE $DEPLOY_NOTICE" "PRODUCT_REMOTE_STAGE $PRODUCT_REMOTE_STAGE" "ENV_STAGED $env_staged" "AMXD_RUN $amxd_run" \
                "DEPLOY_STARTED $DEPLOY_STARTED" "DEPLOY_MARK_PREPARING $DEPLOY_MARKS[1]" "DB_PROBE_HOST $probe" "DEPLOY_RESTART $DEPLOY_RESTART"
            set -l kv (string split -m1 ' ' -- $pair)
            bash_export $kv[1] "$kv[2]"
        end
        bash_export PRODUCT_RUN "$PRODUCT_RUN"
        bash_export SUBJECT_B64 (git -C "$REPO_ROOT" show -s --format=%s "$ORIGIN_HEAD" | base64 | string join '')
        bash_export SPACES_ENV "$spaces_env"
        bash_export CF_EMAIL "$cf_email"
        bash_export CF_KEY "$cf_key"
        bash_export CF_TOKEN "$cf_token"
        command cat $REPO_ROOT/lith/release.sh
    end | ssh -i $SSH_KEY $LITH_USER@$TARGET_HOST "$release_runner"
    set -l release_status $pipestatus[-1]
    # 255 is ssh's own: the connection went, not the release. lith has the whole
    # script and keeps running it, so ask a fresh connection how it ended.
    if test $release_status -eq 255
        echo -e "$YELLOW ! Lost the connection to lith mid-release; it carries on there. Waiting for its result...$NC"
        command ssh -o ControlPath=$DEPLOY_SSH_SOCK -O exit "$LITH_USER@$TARGET_HOST" 2>/dev/null
        set -l ended ""
        for try in (seq 1 180)
            set ended (command ssh -o BatchMode=yes -o ConnectTimeout=8 -i "$SSH_KEY" "$LITH_USER@$TARGET_HOST" "cat '$release_result' 2>/dev/null" 2>/dev/null)
            string match -qr '^[0-9]+$' -- "$ended"; and break
            set ended ""
            sleep 5
        end
        if test -n "$ended"
            set release_status $ended
            echo -e "$GREEN-> The release finished on lith with status $ended. Its output after the drop is in $release_result.log there.$NC"
        else
            echo -e "$RED x No result from lith after 15 minutes; the release may still be running. Check with ac-deploy --verify.$NC"
        end
    end
    command ssh -o BatchMode=yes -o ConnectTimeout=5 -i "$SSH_KEY" "$LITH_USER@$TARGET_HOST" "rm -f '$release_result'" 2>/dev/null
    if test $release_status -ne 0
        echo -e "$RED x lith/release.sh exited $release_status.$NC"
        exit 1
    end
    set MIRROR_SYNC "$REPO_ROOT/slab/menuband/bin/mirror-sync.sh"
    if test -x "$MIRROR_SYNC"; and not git -C "$REPO_ROOT" diff --quiet "$PREVIOUS_HEAD" "$ORIGIN_HEAD" -- slab/menuband 2>/dev/null
        echo -e "$GREEN-> Syncing menuband mirror...$NC"
        bash "$MIRROR_SYNC" 2>&1 | tail -3
        or echo -e "$YELLOW   menuband mirror sync failed (non-fatal)$NC"
    end
    exit 0
end

# Keep the pre-cutover environment and routing alongside the product snapshot.
if not ssh -i "$SSH_KEY" "$LITH_USER@$TARGET_HOST" "umask 077 && cp '$REMOTE_DIR/system/.env' '$PRODUCT_REMOTE_STAGE/lith.env.before' && cp /etc/caddy/Caddyfile '$PRODUCT_REMOTE_STAGE/Caddyfile.before' && git -C '$REMOTE_DIR' rev-parse HEAD > '$PRODUCT_REMOTE_STAGE/core.before'"
    echo -e "$RED x Could not preserve the pre-release environment and routing.$NC"
    exit 1
end
echo -e "$GREEN-> Rollback snapshot: $PRODUCT_REMOTE_STAGE ($PREVIOUS_HEAD)$NC"

# Rax modules are served directly from the checkout. Gate both the swap and the process restart.
set rax_reset ""
# Only on request (RAX_RELEASE_RESET): wait-for-round.mjs waits for a new round
# reset with nobody playing, which an empty world never gives, so gating every
# rax change would hold the deploy (and every one queued behind it) for good.
# Until 2026-12-03 PREVIOUS_HEAD was always the incoming commit (lith/webhook.sh
# had moved it), so this gate never ran on its own; that is kept as it was.
if test -z "$RAX_RELEASE_RESET"; and not git -C $REPO_ROOT diff --quiet $PREVIOUS_HEAD $ORIGIN_HEAD -- rax system/public/aesthetic.computer/lib/rax-sheet.mjs
    echo -e "$YELLOW   rax changed; deploying without waiting for a round reset (set RAX_RELEASE_RESET to wait).$NC"
end
if test -n "$RAX_RELEASE_RESET"
    set rax_reset (node $REPO_ROOT/rax/bin/wait-for-round.mjs "https://$TARGET_HOST/rax/" "$RAX_RELEASE_RESET")
    or exit 1
    git -C $REPO_ROOT fetch origin $TARGET_BRANCH --quiet; or exit 1
    if test (git -C $REPO_ROOT rev-parse origin/$TARGET_BRANCH) != "$ORIGIN_HEAD"
        echo "Release moved while waiting for a reset. Rerun with the current revision."
        exit 1
    end
end

deploy_mark # copying
if not ssh -i $SSH_KEY $LITH_USER@$TARGET_HOST "\
echo 2 > '$DEPLOY_NOTICE' && cd $REMOTE_DIR && \
git fetch origin $TARGET_BRANCH --quiet && \
if git show-ref --verify --quiet refs/heads/$TARGET_BRANCH; then \
  git checkout $TARGET_BRANCH --quiet; \
else \
  git checkout -B $TARGET_BRANCH origin/$TARGET_BRANCH --quiet; \
fi && \
git reset --hard $ORIGIN_HEAD --quiet && \
$PRODUCT_RUN install $PRODUCT_REMOTE_STAGE/incoming && \
git rev-parse HEAD > system/public/.commit-ref && \
git rev-list --count HEAD > system/public/.commit-count && \
sh xbox/tools/precompress-live.sh"
    echo -e "$RED x Failed to install the composed release; restoring $PREVIOUS_HEAD.$NC"
    ssh -i $SSH_KEY $LITH_USER@$TARGET_HOST "cd $REMOTE_DIR && git reset --hard $PREVIOUS_HEAD --quiet && $PRODUCT_RUN install $PRODUCT_REMOTE_STAGE/previous && git rev-parse HEAD > system/public/.commit-ref && git rev-list --count HEAD > system/public/.commit-count && sh xbox/tools/precompress-live.sh"
    exit 1
end

# Advisory, not a gate: oskiewar ships on its own clock (npm run
# oskiewar:deploy reburns the preview before it deploys), so unreleased
# oskiewar commits on main must not hold every other lith change hostage.
echo -e "$GREEN-> Verifying oskiewar social preview freshness...$NC"
if not ssh -i $SSH_KEY $LITH_USER@$TARGET_HOST "cd $REMOTE_DIR && node xbox/live/render-social-preview.mjs --check"
    echo -e "$RED ! oskiewar social preview is stale; deploying anyway. Run npm run oskiewar:deploy to release oskiewar.$NC"
end

echo -e "$GREEN-> Verifying disk worker bundle freshness...$NC"
if not ssh -i $SSH_KEY $LITH_USER@$TARGET_HOST "cd $REMOTE_DIR/system && node scripts/verify-disk-worker.mjs"
    echo -e "$RED x Disk worker bundle is missing or stale; restoring $PREVIOUS_HEAD.$NC"
    ssh -i $SSH_KEY $LITH_USER@$TARGET_HOST "\
cd $REMOTE_DIR && \
git reset --hard $PREVIOUS_HEAD --quiet && \
$PRODUCT_RUN install $PRODUCT_REMOTE_STAGE/previous && \
git rev-parse HEAD > system/public/.commit-ref && \
git rev-list --count HEAD > system/public/.commit-count && \
sh xbox/tools/precompress-live.sh"
    exit 1
end

# Validate the committed public-host inventory on the deployment checkout.
# This does not read the maintainer's possibly dirty local working tree.
echo -e "$GREEN-> Verifying public machine discovery...$NC"
if not ssh -i $SSH_KEY $LITH_USER@$TARGET_HOST "cd $REMOTE_DIR && node utilities/generate-machine-manifests.mjs --check"
    echo -e "$RED x Machine discovery is stale or a public host is unclassified; restoring $PREVIOUS_HEAD.$NC"
    ssh -i $SSH_KEY $LITH_USER@$TARGET_HOST "\
cd $REMOTE_DIR && \
git reset --hard $PREVIOUS_HEAD --quiet && \
$PRODUCT_RUN install $PRODUCT_REMOTE_STAGE/previous && \
git rev-parse HEAD > system/public/.commit-ref && \
git rev-list --count HEAD > system/public/.commit-count && \
sh xbox/tools/precompress-live.sh"
    exit 1
end

# Upload only the environment that passed preflight before the source cutover.
if test "$UPLOAD_ENV" = true; and test $ENV_SAME = true
    echo -e "$GREEN-> Environment unchanged — not uploaded.$NC"
else if test "$UPLOAD_ENV" = true
    echo -e "$GREEN-> Uploading environment...$NC"
    scp -i $SSH_KEY $SERVICE_ENV $LITH_USER@$TARGET_HOST:$REMOTE_DIR/system/.env; or exit 1
else
    echo -e "$GREEN-> Using existing remote environment (no local vault env to upload).$NC"
end

# Install deps
deploy_mark # installing
echo -e "$GREEN-> Installing dependencies...$NC"
# ⏩ lith keeps a fingerprint of the dependency files from its last good
# install (in .git, where no reset reaches). Unchanged, with every
# node_modules in place, there is nothing to install (~5 s of "up to date").
# (Not a comparison of commits: lith/webhook.sh moves the checkout on every
# push, so which commit lith "was on" depends on who got there first.)
set -l DEP_FILES .npmrc package.json pnpm-workspace.yaml toolchain/pnpm-install.mjs \
    lith/.npmrc lith/package.json lith/package-lock.json \
    system/.npmrc system/package.json system/pnpm-lock.yaml system/pnpm-workspace.yaml \
    oven/.npmrc oven/package.json oven/package-lock.json
ssh -i $SSH_KEY $LITH_USER@$TARGET_HOST "echo 3 > '$DEPLOY_NOTICE' && cd $REMOTE_DIR && \
deps=\$(for f in $DEP_FILES; do echo \"== \$f\"; cat \"\$f\" 2>/dev/null; done | sha256sum | cut -c1-64) && \
if [ \"\$deps\" = \"\$(cat .git/ac-deps-installed 2>/dev/null)\" ] && [ -d lith/node_modules ] && [ -d system/node_modules ] && [ -d oven/node_modules ]; then \
  echo \"dependencies unchanged (\$(echo \$deps | cut -c1-12)) — skipped\"; \
else cd $REMOTE_DIR/lith && npm install --omit=dev && cd $REMOTE_DIR/system && node ../toolchain/pnpm-install.mjs . --prod && cd $REMOTE_DIR/oven && PUPPETEER_SKIP_DOWNLOAD=1 npm install --omit=dev && echo \"\$deps\" > $REMOTE_DIR/.git/ac-deps-installed; fi"; or exit 1

# notepat.com amxd build stream.
# Modeled after `ac-os upload`'s OTA flow: only rebuild + re-upload
# when an amxd input actually changed since the last successful build
# (via --if-stale), then push the versioned artifact + latest.json to
# DO Spaces (--sync-spaces) so each release has a durable CDN URL
# outside lith.
#
# DO Spaces credentials live in aesthetic-computer-vault/spaces/.env
# (canonical: spaces/.env.gpg). We decrypt locally, ship to /tmp on
# lith for the build's lifetime, then remove — avoids storing S3 keys
# permanently in /opt/ac/system/.env. If the vault file is missing or
# GPG can't decrypt it, the build still runs — `--sync-spaces` just
# gracefully skips the upload with a warning.
#
# The remote sources this file with `.`, so it must contain assignments and
# nothing else. A plaintext vault .env written by a `gpg -d > .env` that
# forgot to redirect stderr carries gpg's "encrypted with … key" preamble on
# its first lines, and each of those becomes a `command not found` on lith.
# Keep only well-formed KEY=VALUE lines — the whole line is preserved, so
# values containing `=` or spaces survive intact.
# ⏩ The amxd is built only from these (ac-m4l/build-notepat.mjs INPUT_PATHS):
# none changed since the commit lith was serving, nothing to decrypt or check.
set -l AMXD_INPUTS system/public/aesthetic.computer/disks/notepat-remote.mjs system/public/aesthetic.computer/bios.mjs system/public/aesthetic.computer/lib/ oven/bundler.mjs ac-m4l/build-notepat.mjs
if git -C "$REPO_ROOT" diff --quiet "$PREVIOUS_HEAD" "$ORIGIN_HEAD" -- $AMXD_INPUTS 2>/dev/null; and test "$PREVIOUS_HEAD" != "$ORIGIN_HEAD"
    echo -e "$GREEN-> notepat.com.amxd inputs unchanged since "(string sub -l 10 -- $PREVIOUS_HEAD)" — skipped$NC"
else
    set SPACES_ENV_SRC "$VAULT_DIR/spaces/.env"
    set SPACES_ENV_GPG "$VAULT_DIR/spaces/.env.gpg"
    set TMP_SPACES (mktemp)
    set SPACES_READY false
    if test -f $SPACES_ENV_SRC
        grep -E '^[A-Za-z_][A-Za-z0-9_]*=' $SPACES_ENV_SRC >$TMP_SPACES
        set SPACES_READY true
    else if test -f $SPACES_ENV_GPG
        # gpg waits forever for a passphrase the agent has not cached — that held
        # deploys for ten minutes at a time. The Spaces env is optional, so hand
        # gpg the passphrase the slab daemon already gave us when there is one,
        # and bound the wait either way.
        # The bounded decrypt runs under sh: when `timeout` kills a hung gpg,
        # fish 4 panics on the signal status of a pipeline member ("Unsupported
        # status value", src/proc.rs) and takes the whole deploy with it. sh
        # absorbs that and hands fish a plain exit code.
        set -l bounded ""
        if command -q timeout
            set bounded "timeout 20"
        else if command -q gtimeout
            set bounded "gtimeout 20"
        end
        if test -n "$passphrase"
            echo -n "$passphrase" | sh -c "$bounded gpg --batch --pinentry-mode loopback --passphrase-fd 0 -d \"\$1\" 2>/dev/null | grep -E '^[A-Za-z_][A-Za-z0-9_]*='" sh $SPACES_ENV_GPG >$TMP_SPACES
        else
            sh -c "$bounded gpg --batch --pinentry-mode loopback -d \"\$1\" 2>/dev/null </dev/null | grep -E '^[A-Za-z_][A-Za-z0-9_]*='" sh $SPACES_ENV_GPG >$TMP_SPACES
        end
        if test -s $TMP_SPACES
            set SPACES_READY true
        else
            echo -e "$YELLOW   Spaces env not decrypted (no cached passphrase) — building without S3 sync.$NC"
        end
    end

    # Aesel is not packed here. It releases on its own clock with `ac-deploy
    # aesel`, which packs aesel/ from the knot's main in a scratch directory on
    # this box and swaps the tarball and manifest in, so a site deploy never
    # re-releases Aesel and an Aesel release never moves this checkout. The
    # served aesel.tar.gz and aesel.json are untracked and survive the reset above.

    echo -e "$GREEN-> Refreshing notepat.com.amxd build stream...$NC"
    if test $SPACES_READY = true
        scp -i $SSH_KEY -q $TMP_SPACES $LITH_USER@$TARGET_HOST:/tmp/notepat-spaces.env
        ssh -i $SSH_KEY $LITH_USER@$TARGET_HOST "cd $REMOTE_DIR && set -a && . /tmp/notepat-spaces.env && set +a && node ac-m4l/build-notepat.mjs --if-stale --sync-spaces; rc=\$?; rm -f /tmp/notepat-spaces.env; exit \$rc"
    else
        echo -e "$YELLOW   spaces creds unavailable — building without S3 sync.$NC"
        ssh -i $SSH_KEY $LITH_USER@$TARGET_HOST "cd $REMOTE_DIR && node ac-m4l/build-notepat.mjs --if-stale"
    end
    rm -f $TMP_SPACES
end

# Install service file + Caddy config from the deployed checkout
# systemctl reload uses --force, rebuilding TLS listeners even for identical
# config. Ordinary code deploys should leave them running; caddy reload skips
# unchanged config. Certificate-only rotations still need an explicit --force.
deploy_mark # restarting
echo -e "$GREEN-> Updating service + Caddy config...$NC"
# ⏩ Every file this installs is already installed as it is: nothing to do.
ssh -i $SSH_KEY $LITH_USER@$TARGET_HOST "\
echo 4 > '$DEPLOY_NOTICE' && \
if cmp -s $REMOTE_DIR/lith/lith.service /etc/systemd/system/lith.service && \
   cmp -s $REMOTE_DIR/lith/lith-mail.service /etc/systemd/system/lith-mail.service && \
   cmp -s $REMOTE_DIR/lith/rax-builder.service /etc/systemd/system/rax-builder.service && \
   cmp -s $REMOTE_DIR/lith/lith-mail-renew.sh /etc/letsencrypt/renewal-hooks/deploy/lith-mail.sh && \
   cmp -s $REMOTE_DIR/lith/Caddyfile /etc/caddy/Caddyfile && \
   [ -f /var/lib/aesthetic-computer/gym.anthonyzollo.com/index.html ]; then \
  echo 'service + Caddy config unchanged — skipped'; \
else \
cp $REMOTE_DIR/lith/lith.service /etc/systemd/system/lith.service && \
cp $REMOTE_DIR/lith/lith-mail.service /etc/systemd/system/lith-mail.service && \
cp $REMOTE_DIR/lith/rax-builder.service /etc/systemd/system/rax-builder.service && \
(id -u rax-builder >/dev/null 2>&1 || useradd --system --shell /usr/sbin/nologin --home-dir /var/lib/rax-builder rax-builder) && \
install -d -m 700 -o rax-builder -g rax-builder /var/lib/rax-builder && \
(if [ -d /var/lib/dool-builder ] && [ ! -e /var/lib/rax-builder/.ac-token ]; then \
  systemctl stop dool-builder 2>/dev/null; \
  cp -a /var/lib/dool-builder/. /var/lib/rax-builder/ && chown -R rax-builder:rax-builder /var/lib/rax-builder; \
fi; \
if [ -s /etc/aesthetic-computer/dool.env ] && [ ! -s /etc/aesthetic-computer/rax.env ]; then \
  (umask 077 && sed 's/^DOOL_/RAX_/' /etc/aesthetic-computer/dool.env > /etc/aesthetic-computer/rax.env); \
fi; \
systemctl disable -q --now dool-builder 2>/dev/null; rm -f /etc/systemd/system/dool-builder.service; true) && \
systemctl enable -q rax-builder && \
id -u lith-mail >/dev/null 2>&1 || useradd --system --shell /usr/sbin/nologin --home-dir /nonexistent lith-mail && \
install -m 755 $REMOTE_DIR/lith/lith-mail-renew.sh /etc/letsencrypt/renewal-hooks/deploy/lith-mail.sh 2>/dev/null; \
sh $REMOTE_DIR/lith/lith-mail-renew.sh && \
systemctl enable -q lith-mail && \
cp $REMOTE_DIR/lith/Caddyfile /etc/caddy/Caddyfile && \
mkdir -p /var/lib/aesthetic-computer/gym.anthonyzollo.com && \
if [ ! -f /var/lib/aesthetic-computer/gym.anthonyzollo.com/index.html ]; then \
  cp $REMOTE_DIR/lith/gym/index.html /var/lib/aesthetic-computer/gym.anthonyzollo.com/index.html; \
fi && \
systemctl daemon-reload && \
caddy reload --config /etc/caddy/Caddyfile --adapter caddyfile; \
fi"

if test -n "$rax_reset"
    node $REPO_ROOT/rax/bin/wait-for-round.mjs "https://$TARGET_HOST/rax/" "$rax_reset"; or exit 1
end
# Restart lith service, and the Amail SMTP door beside it
echo -e "$GREEN-> Restarting lith + lith-mail...$NC"
ssh -i $SSH_KEY $LITH_USER@$TARGET_HOST "systemctl restart lith lith-mail rax-builder"

# Stop automatic transcript deletion immediately, even before the next API call.
echo -e "$GREEN-> Migrating Aesel transcript expiration to a soft marker...$NC"
# ⏩ (Once per version of aesel-transcripts.mjs: its fingerprint is kept in .git.)
if not ssh -i $SSH_KEY $LITH_USER@$TARGET_HOST "m=\$(sha256sum $REMOTE_DIR/system/backend/aesel-transcripts.mjs | cut -c1-64) && if [ \"\$m\" = \"\$(cat $REMOTE_DIR/.git/ac-transcripts-migrated 2>/dev/null)\" ]; then echo '   already done for this version — skipped'; else cd $REMOTE_DIR/system && node --env-file=.env --input-type=module -e 'const {connect,closePool}=await import(\"./backend/database.mjs\"); const {ensureTranscriptIndexes}=await import(\"./backend/aesel-transcripts.mjs\"); try { const {db}=await connect(); await ensureTranscriptIndexes(db); } finally { await closePool(); }' && echo \"\$m\" > $REMOTE_DIR/.git/ac-transcripts-migrated; fi"
    echo -e "$RED x Transcript retention migration failed.$NC"
    exit 1
end
# Purge the Cloudflare cache so new code is served immediately. Runtime .mjs
# (kidlisp, disk, graph, …) are STATIC sub-imports without the ?v= cache-bust
# boot.mjs puts on top-level modules, so the edge would otherwise serve stale
# code until the TTL. Creds come from the process env or a vault env file; if
# absent we skip (the short Caddy TTL still bounds staleness).
#
# Auth priority: the Global API Key (email + key) is preferred because the
# scoped CLOUDFLARE_API_TOKEN has gone stale in several env files; Bearer token
# is the fallback when that's all we have.
set -l CF_ENV_FILES $SERVICE_ENV \
    "$VAULT_DIR/.devcontainer/envs/devcontainer.env" \
    "$VAULT_DIR/oven/deploy.env" "$VAULT_DIR/nanos/conductor.env" \
    "$VAULT_DIR/help/deploy.env" "$VAULT_DIR/at/deploy.env"

# Read the first value found for each key across the candidate env files
# (an already-exported process env var wins).
function cf_lookup --argument-names key
    for f in $cf_env_files_g
        test -f $f; or continue
        set -l line (rg -m1 "^(export )?$key=" $f)
        if test -n "$line"
            string replace -r "^(export )?$key=" '' -- $line | string trim --chars '"\''
            return 0
        end
    end
    return 1
end
set -g cf_env_files_g $CF_ENV_FILES

set -l CF_EMAIL $CLOUDFLARE_EMAIL
set -l CF_KEY $CLOUDFLARE_API_KEY
set -l CF_TOKEN $CLOUDFLARE_API_TOKEN
test -z "$CF_EMAIL"; and set CF_EMAIL (cf_lookup CLOUDFLARE_EMAIL)
test -z "$CF_KEY"; and set CF_KEY (cf_lookup CLOUDFLARE_API_KEY)
test -z "$CF_TOKEN"; and set CF_TOKEN (cf_lookup CLOUDFLARE_API_TOKEN)
set -e cf_env_files_g

# Build curl auth args: Global API Key first, else Bearer token.
set -l CF_AUTH
if test -n "$CF_EMAIL"; and test -n "$CF_KEY"
    set CF_AUTH -H "X-Auth-Email: $CF_EMAIL" -H "X-Auth-Key: $CF_KEY"
else if test -n "$CF_TOKEN"
    set CF_AUTH -H "Authorization: Bearer $CF_TOKEN"
end

deploy_mark # verifying
ssh -i "$SSH_KEY" "$LITH_USER@$TARGET_HOST" "echo 5 > '$DEPLOY_NOTICE'"
echo -e "$GREEN-> Purging Cloudflare cache...$NC"
if test -z "$CF_AUTH"
    echo -e "$YELLOW   No Cloudflare credentials found — skipping purge (Caddy short TTL still applies).$NC"
else
    # prompt.ac is inactive. Purge the zones currently serving releases.
    set -l CF_HOSTS aesthetic.computer rax.ac danzballet.studio laklok.com
    set -l CF_ZONES (curl -s "https://api.cloudflare.com/client/v4/zones?per_page=50" $CF_AUTH -H "content-type: application/json" | string collect)
    set -l CF_OUT (mktemp -d)
    for CF_HOST in $CF_HOSTS
        set -l CF_ZONE (printf '%s' "$CF_ZONES" | python3 -c "import json,sys; r=[z['id'] for z in (json.load(sys.stdin).get('result') or []) if z.get('name')==sys.argv[1]]; print(r[0] if r else '')" $CF_HOST 2>/dev/null)
        if test -z "$CF_ZONE"
            set CF_ZONE (curl -s -X GET "https://api.cloudflare.com/client/v4/zones?name=$CF_HOST" \
                $CF_AUTH -H "content-type: application/json" \
                | python3 -c "import json,sys; r=json.load(sys.stdin).get('result') or []; print(r[0]['id'] if r else '')" 2>/dev/null)
        end
        if test -z "$CF_ZONE"
            echo -e "$YELLOW   $CF_HOST: could not resolve zone id — skipping.$NC"
        else
            curl -s -X POST "https://api.cloudflare.com/client/v4/zones/$CF_ZONE/purge_cache" \
                $CF_AUTH -H "content-type: application/json" \
                --data '{"purge_everything":true}' -o "$CF_OUT/$CF_HOST" &
        end
    end
    wait
    for CF_HOST in $CF_HOSTS
        test -f "$CF_OUT/$CF_HOST"; or continue
        set -l CF_RESULT (python3 -c "import json,sys; d=json.load(open(sys.argv[1])); print('ok' if d.get('success') else 'failed: '+str(d.get('errors')))" "$CF_OUT/$CF_HOST" 2>/dev/null; or echo failed)
        echo -e "$GREEN   purge $CF_HOST: $CF_RESULT$NC"
    end
    rm -rf "$CF_OUT"
end

echo -e "$GREEN-> Done. lith deployed to $TARGET_HOST$NC"
deploy_mark # live
# One call: remember what a full deploy last shipped (the next one's fallback
# rollback point) and add this deploy's stage times to the history.
set -l HISTORY_LINE
if test (count $DEPLOY_MARKS) -eq 6
    set HISTORY_LINE (node -e 'const [c, s, t0, ...m] = process.argv.slice(1); const n = m.map(Number); console.log(JSON.stringify({ at: new Date().toISOString(), commit: c.slice(0, 10), subject: s.slice(0, 150), stages: n.slice(1).map((x, i) => x - n[i]), total: n[n.length - 1] - Number(t0) }))' \
        "$ORIGIN_HEAD" (git -C "$REPO_ROOT" show -s --format=%s "$ORIGIN_HEAD") $DEPLOY_STARTED $DEPLOY_MARKS)
end
printf '%s\n' $HISTORY_LINE | ssh -o BatchMode=yes -o ConnectTimeout=5 -i "$SSH_KEY" "$LITH_USER@$TARGET_HOST" \
    "echo $ORIGIN_HEAD > $REMOTE_DIR/.git/ac-deployed && install -d -m 755 /var/lib/ac-deploy && cd /var/lib/ac-deploy && grep -h . >> history.jsonl; tail -n 50 history.jsonl > history.tmp && mv history.tmp history.jsonl"

# Mirror slab/menuband/ to its standalone GitHub repo. Runs after a
# successful site deploy so the mirror's release pace matches what's
# actually live on aesthetic.computer/menuband. Failure here doesn't
# void the deploy — the mirror is a courtesy surface for external
# contributors, not a critical path.
set MIRROR_SYNC "$REPO_ROOT/slab/menuband/bin/mirror-sync.sh"
# ⏩ (Only when menuband itself moved in this deploy.)
if test -x "$MIRROR_SYNC"; and not git -C "$REPO_ROOT" diff --quiet "$PREVIOUS_HEAD" "$ORIGIN_HEAD" -- slab/menuband 2>/dev/null
    echo -e "$GREEN-> Syncing menuband mirror...$NC"
    bash "$MIRROR_SYNC" 2>&1 | tail -3
    or echo -e "$YELLOW   menuband mirror sync failed (non-fatal)$NC"
end

# Last, and deliberately last: ask a database-backed endpoint for a real answer.
#
# Everything above can pass while every query behind it fails — that is exactly
# what happened on 2026-08-09, when a stale credential rode up with a perfectly
# good build and nothing noticed for fourteen hours. So the deploy is not
# allowed to report success without one live query having worked.
#
# It runs after the purge and the mirror rather than before, because a failure
# here is a report, not a gate: the code is already out, and skipping the cache
# purge on the way past would only add a second problem. Nor does it roll back
# — restoring a commit does not fix a password, and pretending it might would
# hide the actual fault.
#
# The public host, not $TARGET_HOST: lith.aesthetic.computer is the SSH target
# and serves no vhost, so probing it only ever measures curl's disappointment.
set DB_PROBE_HOST "aesthetic.computer"
if set -q LITH_PROBE_HOST
    set DB_PROBE_HOST $LITH_PROBE_HOST
end
echo -e "$GREEN-> Verifying the database is answering...$NC"
set DB_CODE "000"
for attempt in 1 2 3 4 5 6 7 8 9 10
    set DB_CODE (curl -s -o /dev/null -w '%{http_code}' --max-time 15 \
        "https://$DB_PROBE_HOST/api/oskiewar-replays?limit=1")
    if test "$DB_CODE" = "200"
        break
    end
    sleep 3
end
if test "$DB_CODE" = "200"
    echo -e "$GREEN   database: $DB_PROBE_HOST is answering queries$NC"
else
    echo -e "$RED x Deployed, but the database is not answering (HTTP $DB_CODE).$NC"
    echo -e "$YELLOW   The code is live; queries are failing. Check the credentials in$NC"
    echo -e "$YELLOW   $SERVICE_ENV, then: ssh $LITH_USER@$TARGET_HOST journalctl -u lith -n 50$NC"
    exit 1
end
