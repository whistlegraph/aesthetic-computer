# Shared by lith and session-server. No work happens merely by sourcing it.
# A seventh argument, `skip-unchanged`, lets a caller whose installs all go
# through $PRODUCT_RUN (lith) skip the step when nothing would change.
function prepare_private_products --argument-names root key host remote node_bin revision skip_unchanged
    set -l local_stage (mktemp -d)
    # The manifest and installer come from the revision being deployed, not
    # this checkout, which may be behind it.
    if not git -C "$root" show "$revision:private-products.json" >"$local_stage/private-products.json"
        or not git -C "$root" show "$revision:toolchain/private-products.mjs" >"$local_stage/private-products.mjs"
        rm -rf "$local_stage"
        return 1
    end
    set -l manifest "AC_PRODUCTS_MANIFEST=$local_stage/private-products.json"
    set -l products (env $manifest node "$root/toolchain/private-products.mjs" release-check "$revision")
    if test $status -ne 0; or not string match -qr '^[a-f0-9]{40,64}$' -- "$products"
        rm -rf "$local_stage"
        return 1
    end
    # The same vault revision through the same manifest and installer is
    # already installed: the products step has nothing to do (`true` stands
    # in for every install, including a rollback's).
    set -l rules (command cat "$local_stage/private-products.json" "$local_stage/private-products.mjs" | shasum -a 256 | cut -c1-64)
    # Each stage stays behind as a rollback snapshot. Keep the host under its
    # 95% disk limit: drop all but the newest few (as slab/bin/ac-deploy
    # does), then refuse when the disk is still that full.
    set -g PRODUCT_REMOTE_STAGE (ssh -i "$key" "$host" 'find /tmp -maxdepth 1 -name "ac-products.*" -mmin +60 -printf "%T@ %p\\n" | sort -rn | tail -n +4 | cut -d" " -f2- | xargs -r rm -rf --
p=$(df -P / | awk "NR==2{print \\$5+0}")
[ "$p" -lt 95 ] || { echo "this host\'s disk is $p% full and its limit is 95%: free space before deploying (lith/disk-watch.mjs)" >&2; exit 1; }
mktemp -d /tmp/ac-products.XXXXXXXX
cat '"$remote"'/system/public/.products-ref 2>/dev/null || echo none
cat '"$remote"'/private-products.json '"$remote"'/toolchain/private-products.mjs 2>/dev/null | sha256sum | cut -c1-64')
    set -l installed_products $PRODUCT_REMOTE_STAGE[2]
    set -l installed_rules $PRODUCT_REMOTE_STAGE[3]
    set -g PRODUCT_REMOTE_STAGE $PRODUCT_REMOTE_STAGE[1]
    if not string match -qr '^/tmp/ac-products\.[A-Za-z0-9]+$' -- "$PRODUCT_REMOTE_STAGE"
        rm -rf "$local_stage"
        return 1
    end
    if test "$skip_unchanged" = skip-unchanged; and test "$installed_products" = "$products"; and test "$installed_rules" = "$rules"
        rm -rf "$local_stage"
        set -g PRODUCT_RUN true
        echo "products $products already installed — skipped"
        return 0
    end
    # ⏩ lith: ship only the files whose bytes changed (a full bundle is 35 MB,
    # ~12 s to pack and copy); lith fills in the rest from its installed copy
    # and the install still checks every hash. No installed list, a full bundle.
    set -l delta
    if test "$skip_unchanged" = skip-unchanged
        if ssh -i "$key" "$host" "cat $remote/.private-products-installed.json" >"$local_stage/installed.json" 2>/dev/null; and test -s "$local_stage/installed.json"
            set delta --installed "$local_stage/installed.json"
        end
    end
    if not env $manifest node "$root/toolchain/private-products.mjs" pack "$local_stage/products.tgz" $delta
        rm -rf "$local_stage"
        return 1
    end
    # (Once more after a failure: on 12-03 a background deploy lost this copy once and a rerun went through.)
    if not scp -q -i "$key" "$local_stage/products.tgz" "$local_stage/private-products.mjs" "$local_stage/private-products.json" "$host:$PRODUCT_REMOTE_STAGE/"
        echo "products: copying the bundle to $host failed (exit $status); trying once more" >&2
        sleep 2
        if not scp -i "$key" "$local_stage/products.tgz" "$local_stage/private-products.mjs" "$local_stage/private-products.json" "$host:$PRODUCT_REMOTE_STAGE/"
            echo "products: could not copy the bundle to $host:$PRODUCT_REMOTE_STAGE" >&2
            rm -rf "$local_stage"
            return 1
        end
    end
    rm -rf "$local_stage"
    set -g PRODUCT_RUN "env AC_CORE_ROOT="(string escape -- "$remote")" AC_PRODUCTS_MANIFEST=$PRODUCT_REMOTE_STAGE/private-products.json "(string escape -- "$node_bin")" $PRODUCT_REMOTE_STAGE/private-products.mjs"
    set -l fill true
    test -n "$delta"; and set fill "$PRODUCT_RUN fill $PRODUCT_REMOTE_STAGE/incoming"
    if not ssh -i "$key" "$host" "mkdir $PRODUCT_REMOTE_STAGE/incoming && tar -xzf $PRODUCT_REMOTE_STAGE/products.tgz -C $PRODUCT_REMOTE_STAGE/incoming && $fill && $PRODUCT_RUN snapshot $PRODUCT_REMOTE_STAGE/previous"
        echo "products: unpacking the bundle or saving the installed snapshot on $host failed" >&2
        return 1
    end
end
