# Garage

AC's own S3-compatible object storage: [Garage](https://garagehq.deuxfleurs.fr/)
(Deuxfleurs, AGPL), version 2.6.0, run on machines we already have. It sits
beside DigitalOcean Spaces, not in place of it yet.

## The cluster

| node | where | zone | storage | runs as |
| --- | --- | --- | --- | --- |
| jastow | Fedora 45 workstation | home | `/srv/garage`, its own btrfs subvolume | systemd `garage.service`, user `garage` |
| poorslice | MacBook, sleep off | home | `/Volumes/Garage`, its own APFS volume, 200G quota | LaunchAgent `computer.aesthetic.garage` |

`nodes.json` is the list; `garage.toml.tmpl` is the one config every node
renders from. A node with `"sudo": true` installs through `sudo -n` (its ssh
user is not root); one with `"volume": true` refuses to install unless its
`root` is a mounted volume, so it can never spill onto the system disk.

Replication factor 2, consistent mode: every object lives on both nodes, so
either can fail without losing anything, and reads go on with one node down.
Writes need both, so while poorslice or jastow is off the cluster is
read-only. Both copies are in the same house; nothing here is offsite.

A third node later (a droplet, say) would let writes survive one node down,
but Garage only changes its replication factor by stopping every node,
deleting `meta/cluster_layout` on each, and building a new layout. A droplet
node should get its own volume (`"volume": true`), never the system disk.

Nodes talk over the tailnet (RPC on 3901, encrypted with the shared
`rpc_secret`). Ports: 3900 S3, 3901 RPC, 3902 static web, 3903 admin.

## Running it

```bash
node storage/garage/garage.mjs install <node>   # binary, storage, config, service
node storage/garage/garage.mjs connect          # introduce every node to the first
node storage/garage/garage.mjs layout           # zones + capacities, then apply
node storage/garage/garage.mjs status           # health, nodes, free disk, buckets
node storage/garage/garage.mjs cli <node> ...   # the garage CLI on that node
```

Secrets (`GARAGE_RPC_SECRET`, `GARAGE_ADMIN_TOKEN`, `GARAGE_METRICS_TOKEN`)
are in the vault at `garage/.env` (`.env.gpg` at rest). The driver renders
them into each node's config over ssh and never prints them.

Reaching nodes: the tailnet address first, then the LAN, then `via` (jastow
refuses ssh on its LAN address; from a Mac off the tailnet the driver jumps
through poorslice).

## Buckets and keys

```bash
G="node storage/garage/garage.mjs cli jastow"
$G bucket create assets-test
$G key create ac-lith
$G bucket allow --read --write assets-test --key ac-lith
```

Any S3 client then works against `http://<node>:3900`, region `garage`,
path-style addressing:

```bash
aws s3 ls --endpoint-url http://192.168.1.132:3900 --region garage
```

## On the wallpaper

The blueberry wallpaper's constellation draws the cluster (orange hub, a dot
per node with its free disk) from `toolchain/analytics/ac-garage-probe.mjs`.
Without a token it reads each node's open `/health`. With a read-only admin
token it also shows what the cluster itself sees: each node's room and what
the buckets hold. blueberry has one (`wallpaper`, scoped to the four calls
below; it gets 403 on anything else). To make another:

```bash
node storage/garage/garage.mjs cli jastow admin-token create -q \
  --scope GetClusterHealth,GetClusterStatus,ListBuckets,GetBucketInfo wallpaper \
  > ~/.config/garage/status.token && chmod 600 ~/.config/garage/status.token
```
