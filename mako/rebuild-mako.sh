#!/bin/bash
# Rebuild the "Mako" ZFS pool on the WHOLE external drive named in mako.local.conf (DRIVE).
# Erases everything on that drive (its old partitions, and an empty Mako pool left in the wrong partition).
# Run with:  sudo bash rebuild-mako.sh
# Safe to re-run: it finds the drive by serial number, not by diskN.
set -eu
export PATH="/usr/local/zfs/bin:$PATH"

# The drive's ID is kept out of git: DRIVE=... in mako.local.conf next to this script
# (see mako.local.conf.example). Read as data, never sourced.
CONF="$(cd "$(dirname "$0")" && pwd)/mako.local.conf"
DRIVE=$(sed -n 's/^DRIVE=\([A-Za-z0-9._-]\{1,\}\)[[:space:]]*$/\1/p' "$CONF" 2>/dev/null | head -1)
[ -n "$DRIVE" ] || { echo "No DRIVE=<the drive's name in /var/run/disk/by-serial/> in $CONF. Stopping."; exit 1; }
SERIAL_LINK=/var/run/disk/by-serial/$DRIVE
POOL=Mako
OWNER="${SUDO_USER:-$USER}"

[ "$(id -u)" -eq 0 ] || { echo "Run with sudo: sudo bash $0"; exit 1; }

# --- Safety checks: make sure we are about to touch that drive and nothing else ---
DISK=$(readlink "$SERIAL_LINK" || true)
DISKNAME=${DISK#/dev/}
[[ "$DISKNAME" =~ ^disk[0-9]+$ ]] || { echo "Can't find the drive via $SERIAL_LINK. Is it plugged in?"; exit 1; }
MEDIA=$(diskutil info "$DISKNAME" | awk -F': *' '/Device \/ Media Name/{print $2}')
# The link is named <media name, spaces as _>-<serial>, so the media name must match it
MODEL="${MEDIA// /_}"
if [ -z "$MEDIA" ] || [ "${DRIVE#"$MODEL"-}" = "$DRIVE" ]; then
  echo "$DISKNAME is '$MEDIA', which doesn't match $DRIVE. Stopping."; exit 1
fi
echo "==> Target: /dev/$DISKNAME ($MEDIA, $DRIVE)"

# --- 1. Remove the misplaced pool, only if it lives on this disk and is still empty ---
if zpool list -H "$POOL" >/dev/null 2>&1; then
  STATUS=$(zpool status -LP "$POOL")
  case "$STATUS" in *"/dev/${DISKNAME}s"*) ;; *) echo "Pool $POOL is not on $DISKNAME. Stopping."; exit 1;; esac
  USED=$(zfs list -Hp -o used "$POOL")
  [ "$USED" -lt 104857600 ] || { echo "Pool $POOL holds $USED bytes of data; not destroying it. Stopping."; exit 1; }
  echo "==> Destroying the empty 200 MB pool $POOL"
  zpool destroy "$POOL"
  zpool labelclear -f "/dev/${DISKNAME}s1" 2>/dev/null || true
fi

# --- 2. Wipe the partition table (primary GPT at the start, backup GPT at the end) ---
echo "==> Unmounting $DISKNAME"
diskutil unmountDisk force "$DISKNAME"
SECTORS=$(diskutil info "$DISKNAME" | sed -n 's/.*exactly \([0-9]*\) 512-Byte-Units.*/\1/p' | head -1)
[ -n "$SECTORS" ] || { echo "Couldn't read disk size. Stopping."; exit 1; }
echo "==> Wiping partition tables"
dd if=/dev/zero of="/dev/r$DISKNAME" bs=512 count=4096 2>/dev/null
dd if=/dev/zero of="/dev/r$DISKNAME" bs=512 seek=$((SECTORS - 4096)) count=4096 2>/dev/null
sleep 3

LAYOUT=$(diskutil list "$DISKNAME")
case "$LAYOUT" in
  *"${DISKNAME}s"[0-9]*)
    echo "$LAYOUT"
    echo "macOS still shows the old partitions. Unplug the drive, plug it back in, and run this script again."
    exit 1;;
esac

# --- 3. Create the pool on the whole disk ---
echo "==> Creating pool $POOL on the whole disk"
zpool create -f \
  -o ashift=12 \
  -O compression=lz4 \
  -O atime=off \
  -O casesensitivity=insensitive \
  -O normalization=formD \
  "$POOL" "$DISKNAME"
sleep 2
chown "$OWNER":staff "/Volumes/$POOL"

# --- 4. Verify ---
echo
diskutil list "$DISKNAME"
zpool list -v "$POOL"
SIZE=$(zpool list -Hp -o size "$POOL")
if [ "$SIZE" -lt 900000000000 ]; then
  echo "WARNING: pool is only $SIZE bytes. Something went wrong; don't put data on it yet."
  exit 1
fi
echo
echo "OK: $POOL is $(zpool list -H -o size "$POOL") and uses the whole drive."
