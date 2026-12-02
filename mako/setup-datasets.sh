#!/bin/bash
# Create the MySQL area on the Mako pool: the datasets under Mako/<AREA>, where AREA
# comes from mako.local.conf next to this script (untracked, see mako.local.conf.example).
# Run with:  sudo bash setup-datasets.sh
# Safe to re-run: existing datasets are kept, properties are (re)applied.
set -eu
export PATH="/usr/local/zfs/bin:$PATH"

HERE="$(cd "$(dirname "$0")" && pwd)"
CONF="$HERE/mako.local.conf"
# Read as data, never sourced
AREA=$(sed -n 's/^AREA=\([A-Za-z0-9._-]\{1,\}\)[[:space:]]*$/\1/p' "$CONF" 2>/dev/null | head -1)
[ -n "$AREA" ] || { echo "No AREA=<dataset name under Mako> in $CONF. Stopping."; exit 1; }

POOL=Mako
ROOT="$POOL/$AREA"
OWNER="${SUDO_USER:-$USER}"

[ "$(id -u)" -eq 0 ] || { echo "Run with sudo: sudo bash $0"; exit 1; }
zpool list -H "$POOL" >/dev/null 2>&1 || { echo "Pool $POOL is not imported. Plug in the drive / run: sudo zpool import $POOL"; exit 1; }
[ -f "$HERE/mysql-8.4.cnf" ] || { echo "mysql-8.4.cnf must sit next to this script"; exit 1; }

# mk <dataset> [prop=value ...]  — create if missing, then apply properties
mk() {
  local ds=$1; shift
  if zfs list -H "$ds" >/dev/null 2>&1; then
    echo "exists:  $ds"
  else
    zfs create "$ds"
    echo "created: $ds"
  fi
  for p in "$@"; do zfs set "$p" "$ds"; done
}

# Area root: zstd for better ratios on DB pages and dumps (atime=off is inherited from Mako)
mk "$ROOT"                    compression=zstd
# DB container: 16K records = InnoDB page size; children inherit
mk "$ROOT/db"                 recordsize=16k logbias=throughput
# DBngin MySQL 8.4 instance (whole datadir). Metadata-only ARC: the InnoDB buffer
# pool is the data cache, so ZFS doesn't double-cache pages on a 16 GB machine.
mk "$ROOT/db/instance"        primarycache=metadata
# per-tenant clones, ephemeral worktree DBs, landlord DB
mk "$ROOT/db/tenants"
mk "$ROOT/db/worktrees"       quota=100G primarycache=metadata
mk "$ROOT/db/landlord"
# Production pulls / dumps, CI artifacts, scratch: big sequential files, 128K records
mk "$ROOT/dump-cache"         quota=150G
mk "$ROOT/artifacts"          quota=100G
mk "$ROOT/scratch"            quota=25G

zfs mount -a

# Make every mountpoint writable by you (DBngin runs mysqld as your user)
for ds in $(zfs list -H -r -o name "$ROOT"); do
  mnt=$(zfs get -H -o value mountpoint "$ds")
  chown "$OWNER":staff "$mnt"
done

# One-time delegation so snapshots/clones/rollbacks work later WITHOUT sudo
# (scoped to $ROOT)
zfs allow -u "$OWNER" \
  create,destroy,mount,mountpoint,canmount,snapshot,rollback,clone,promote,send,receive,hold,release,rename,quota,refquota,reservation,refreservation,recordsize,compression,atime,logbias,primarycache,readonly,diff,bookmark \
  "$ROOT"

# DBngin server folder + config. The datadir is a subfolder (MySQL needs an empty
# folder to initialize, and macOS drops hidden files at each dataset's root).
INSTANCE_MNT=$(zfs get -H -o value mountpoint "$ROOT/db/instance")
CNF_SRC="$HERE/mysql-8.4.cnf"
install -d -o "$OWNER" -g staff "$INSTANCE_MNT/mysql-8.4"
if [ ! -e "$INSTANCE_MNT/my.cnf" ]; then
  install -m 644 -o "$OWNER" -g staff "$CNF_SRC" "$INSTANCE_MNT/my.cnf"
  echo "config:  $INSTANCE_MNT/my.cnf"
else
  echo "config:  $INSTANCE_MNT/my.cnf already exists, left unchanged"
fi

# Keep Spotlight from indexing database files (best effort)
for ds in db/instance db/tenants db/worktrees db/landlord; do
  mdutil -i off "$(zfs get -H -o value mountpoint "$ROOT/$ds")" >/dev/null 2>&1 || true
done

echo
zfs list -r -o name,used,avail,quota,recordsize,compression,primarycache,mountpoint "$ROOT"
echo
echo "OK: MySQL area ready under $(zfs get -H -o value mountpoint "$ROOT")"
