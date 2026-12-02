#!/bin/bash
# mako — safely attach / detach the "Mako" ZFS pool (on an external drive) on macOS.
#
#   mako status            what's connected, imported, mounted and running   (no sudo)
#   sudo mako attach       import + mount the pool after plugging the drive in
#   sudo mako detach       stop the DBngin MySQL on Mako, export, eject  →  then unplug
#   sudo mako install      install as /usr/local/bin/mako + auto-attach on plug-in
#   sudo mako uninstall    remove both (the pool and its data are not touched)
#
#   attach --force   use `zpool import -f` (only if the pool says it wasn't exported
#                    and you're sure no other computer is using the drive)
#   detach --force   export even if apps (Finder windows, a Terminal cd'd into Mako)
#                    still have files open. Never forces past a running mysqld.
#
# Auto-attach needs /usr/local/zfs/bin/zpool in System Settings > Privacy & Security >
# Full Disk Access (one time; `install` opens both windows for you).
#
# Unplugging can't be automated: once the cable is out it's too late to shut MySQL
# down cleanly. Always run `sudo mako detach` first (or eject Mako in Finder, which
# refuses while MySQL has files open).
#
# The external drive's ID is kept out of git: put it in mako.local.conf next to this
# script (see mako.local.conf.example). `install` copies it to /usr/local/etc/mako.conf,
# which is where the installed mako reads it.
set -u
export PATH="/usr/local/zfs/bin:/usr/bin:/bin:/usr/sbin:/sbin"

POOL=Mako
SCRIPT_DIR=$(cd "$(dirname "$0")" && pwd)
LOCAL_CONF=$SCRIPT_DIR/mako.local.conf     # untracked: DRIVE=<the drive's name in /var/run/disk/by-serial/>
CONF=/usr/local/etc/mako.conf              # root-owned copy written by `install`
# DRIVE=... from a conf file. Read as data, never sourced: root runs this script.
conf_drive() { [ -r "$1" ] && sed -n 's/^DRIVE=\([A-Za-z0-9._-]\{1,\}\)[[:space:]]*$/\1/p' "$1" | head -1; }
DRIVE=$(conf_drive "$LOCAL_CONF")
[ -n "$DRIVE" ] || DRIVE=$(conf_drive "$CONF")
LINK=${DRIVE:+/var/run/disk/by-serial/$DRIVE}  # created by OpenZFS's InvariantDisks on plug-in
MARKER=/var/run/mako.detached              # set by detach so auto-attach leaves the drive alone
INSTALL_PATH=/usr/local/bin/mako
LABEL=local.mako.autoattach                # watcher: runs `mako auto` on every disk event
PLIST=/Library/LaunchDaemons/$LABEL.plist
# The import itself must be a launchd job whose program IS zpool: macOS privacy (TCC)
# blocks raw access to external disks for background jobs, and judges by the program
# launchd started. Granting Full Disk Access to zpool only helps if zpool is that program.
IMPORT_LABEL=local.mako.import
IMPORT_PLIST=/Library/LaunchDaemons/$IMPORT_LABEL.plist
ZPOOL_BIN=/usr/local/zfs/bin/zpool
LOG=/var/log/mako.log
DBNGIN_MYSQLD=com.tinyapp.DBngin.mysqld-   # launchd label prefix DBngin uses for MySQL servers
STOP_TIMEOUT=600                           # DBngin gives mysqld 10 min to shut down; so do we
# macOS background services that may hold files on a volume but let go on a forced unmount
SYSTEM_PROCS='^(mds|mds_stores|mdworker|mdworker_shared|mdsync|fseventsd|revisiond)$'

say()  { echo "mako: $*"; }
warn() { echo "mako: $*" >&2; }
die()  { warn "$*"; exit 1; }
need_root() { [ "$(id -u)" -eq 0 ] || die "this needs root: sudo mako $CMD"; }
need_drive() {
  [ -n "$DRIVE" ] && return 0
  die "the external drive isn't set: put DRIVE=<its name in /var/run/disk/by-serial/> in $LOCAL_CONF, then: sudo mako install"
}

drive_present() { [ -L "$LINK" ] && [ -e "$LINK" ]; }
drive_dev()     { readlink "$LINK"; }
pool_imported() { zpool list -H "$POOL" >/dev/null 2>&1; }
pool_health()   { zpool list -H -o health "$POOL" 2>/dev/null; }
pool_mnt()      { zfs get -H -o value mountpoint "$POOL" 2>/dev/null; }
mounted_dirs()  { zfs list -H -r -o mounted,mountpoint "$POOL" 2>/dev/null | awk -F'\t' '$1=="yes"{print $2}'; }
pname()         { ps -o comm= -p "$1" 2>/dev/null | sed 's#.*/##'; }

# PIDs with files open on any mounted Mako dataset (lsof on a mount point covers the whole filesystem)
mako_pids() {
  local dirs; dirs=$(mounted_dirs)
  [ -n "$dirs" ] || return 0
  # shellcheck disable=SC2086
  lsof -nP -t -- $dirs 2>/dev/null | sort -un | grep -vx "$$"
}

# "domain/label" of the DBngin launchd job running PID (or its parent), if any
dbngin_job_for() {
  local pid=$1 ppid dom
  ppid=$(ps -o ppid= -p "$pid" 2>/dev/null | tr -d ' ')
  for dom in "gui/$CONSOLE_UID" "user/$CONSOLE_UID" system; do
    launchctl print "$dom" 2>/dev/null | awk -v a="$pid" -v b="${ppid:-x}" -v pre="$DBNGIN_MYSQLD" -v d="$dom" '
      /^\tservices = \{/ {f=1; next}
      f && /^\t\}/ {exit}
      f && ($1==a || $1==b) && index($3, pre)==1 {print d "/" $3; found=1; exit}
      END {exit !found}' && return 0
  done
  return 1
}

wait_dead() {
  local pid=$1 t=0
  while kill -0 "$pid" 2>/dev/null; do
    [ "$t" -ge "$STOP_TIMEOUT" ] && return 1
    [ $((t % 15)) -eq 0 ] && say "  waiting for mysqld ($pid) to finish shutting down…"
    sleep 1; t=$((t + 1))
  done
}

stop_mysql() {
  local pid job
  for pid in $(mako_pids); do
    [ "$(pname "$pid")" = mysqld ] || continue
    if job=$(dbngin_job_for "$pid"); then
      say "stopping DBngin MySQL ($job, pid $pid)"
      # bootout = what DBngin's Stop does: SIGTERM, and launchd won't restart it (KeepAlive)
      launchctl bootout "$job" 2>/dev/null || kill -TERM "$pid" 2>/dev/null
    else
      say "stopping mysqld (pid $pid, not a DBngin job): sending TERM"
      kill -TERM "$pid" 2>/dev/null
    fi
    wait_dead "$pid" || { warn "mysqld $pid is still running after ${STOP_TIMEOUT}s"; return 1; }
    say "  mysqld $pid stopped cleanly"
  done
}

spotlight_off() {  # DB files don't need indexing, and Spotlight holding files blocks a clean export
  local d
  mounted_dirs | while IFS= read -r d; do mdutil -i off "$d" >/dev/null 2>&1; done
}

report() {
  zpool list -H -o name,size,alloc,free,health "$POOL" 2>/dev/null |
    awk -F'\t' '{printf "mako: %s is %s, %s used, %s free\n", $1, $5, $3, $4}'
  say "$(mounted_dirs | wc -l | tr -d ' ') datasets mounted under $(pool_mnt)"
}

import_pool() {  # $1 = 1 to allow `zpool import -f`
  local out
  if pool_imported; then
    if [ "$(pool_health)" != ONLINE ]; then
      say "$POOL is $(pool_health), clearing errors"
      zpool clear "$POOL" 2>&1
    fi
  else
    say "importing $POOL"
    # Plain `zpool import` (default device scan) is what finds Mako on this Mac;
    # `-d /var/run/disk/by-id` alone reports "no such pool available". A few tries
    # in case macOS is still probing the disk right after it was plugged in.
    local try opts=""
    [ "$1" = 1 ] && opts="-f"
    for try in 1 2 3 4 5; do
      # shellcheck disable=SC2086
      out=$(zpool import $opts "$POOL" 2>&1) || out=$(zpool import $opts -d /var/run/disk/by-id "$POOL" 2>&1)
      pool_imported && break
      case "$out" in *"-f"*|*"in use"*|*"another system"*|*"not exported"*) break ;; esac
      [ "$try" -lt 5 ] && sleep 3
    done
    if ! pool_imported; then
      [ -n "$out" ] && warn "$out"
      import_diag
      case "$out" in
        *"-f"*|*"in use"*|*"another system"*|*"not exported"*)
          warn "if no other computer is using this drive, rerun: sudo mako attach --force" ;;
      esac
      return 1
    fi
  fi
  zfs mount -a 2>/dev/null   # any child dataset that didn't mount
  spotlight_off
  return 0
}

import_diag() {  # logged when an import fails, to see what this context can and can't do
  local part; part=$(readlink "$LINK:1" 2>/dev/null)
  echo "  diag: uid=$(id -u) parent=$(pname "$PPID") TERM=${TERM:-unset} HOME=${HOME:-unset}"
  echo "  diag: partition ${part:-?}: $(ls -l "${part:-/nonexistent}" 2>&1)"
  [ -n "$part" ] && echo "  diag: raw read ${part/disk/rdisk}: $(dd if="${part/disk/rdisk}" of=/dev/null bs=4096 count=64 2>&1 | tail -1)"
  echo "  diag: zpool import (scan /dev):";   zpool import -d /dev 2>&1 | head -8 | sed 's/^/    /'
  echo "  diag: zpool import (scan by-id):"; zpool import -d /var/run/disk/by-id 2>&1 | head -8 | sed 's/^/    /'
}

eject_drive() {
  [ -n "$DRIVE" ] || { warn "can't find the drive to eject it (DRIVE not set), but the pool is exported, so unplugging is safe"; return 0; }
  local dev; dev=$(drive_dev) || return 0
  say "ejecting $dev"
  diskutil eject "$dev" >/dev/null 2>&1 && return 0
  warn "couldn't eject $dev, but the pool is exported, so unplugging is still safe"
}

cmd_status() {
  if [ -z "$DRIVE" ]; then say "drive: unknown, DRIVE isn't set (put DRIVE=<its name in /var/run/disk/by-serial/> in $LOCAL_CONF)"
  elif drive_present; then say "drive: connected ($(drive_dev))"; else say "drive: not connected"; fi
  if pool_imported; then
    report
    local mnt running; mnt=$(pool_mnt)
    running=$(pgrep -fl mysqld 2>/dev/null | grep -F "$mnt/" || true)
    if [ -n "$running" ]; then say "MySQL running on $POOL:"; echo "$running" | sed 's/^/    /'
    else say "no MySQL running on $POOL"; fi
  else
    say "$POOL: not imported"
  fi
  [ -e "$MARKER" ] && say "detached on purpose: auto-attach waits until the drive is unplugged and plugged back in"
  if [ -f "$PLIST" ] && [ -f "$IMPORT_PLIST" ]; then
    say "auto-attach on plug-in: installed (log: $LOG)"
    [ -r "$LOG" ] && say "  last log line: $(tail -1 "$LOG")"
  else
    say "auto-attach on plug-in: not installed (sudo mako install)"
  fi
}

cmd_attach() {
  need_root
  need_drive
  rm -f "$MARKER"
  local i=0
  while ! drive_present; do
    [ "$i" -ge 30 ] && die "the drive isn't connected (no $LINK)"
    [ "$i" -eq 0 ] && say "waiting for the drive…"
    sleep 1; i=$((i + 1))
  done
  import_pool "$FORCE" || exit 1
  report
  say "start the MySQL server in DBngin when you need it"
}

cmd_detach() {
  need_root
  cd / || exit 1
  if ! pool_imported; then
    say "$POOL is not imported"
    drive_present && eject_drive
    return 0
  fi
  touch "$MARKER"
  stop_mysql || { rm -f "$MARKER"; die "aborted: MySQL is still running on $POOL. Stop it in DBngin and retry."; }

  local p n blockers=""
  for p in $(mako_pids); do
    n=$(pname "$p")
    [ -n "$n" ] || continue
    [ "$n" = mysqld ] && { rm -f "$MARKER"; die "aborted: mysqld (pid $p) still has files open on $POOL"; }
    echo "$n" | grep -Eq "$SYSTEM_PROCS" && continue
    blockers="$blockers    $n (pid $p)\n"
  done
  if [ -n "$blockers" ] && [ "$FORCE" != 1 ]; then
    rm -f "$MARKER"
    warn "these still have files open on $POOL:"; printf '%b' "$blockers" >&2
    die "close them (Finder windows, terminals cd'd into $(pool_mnt)…) or rerun: sudo mako detach --force"
  fi

  say "exporting $POOL"
  sync
  local out
  if ! out=$(zpool export $FORCE_FLAG "$POOL" 2>&1); then
    if [ -z "$blockers" ] && [ "$FORCE" != 1 ]; then
      say "only macOS background services hold it, forcing the export"
      out=$(zpool export -f "$POOL" 2>&1) || { rm -f "$MARKER"; die "export failed: $out"; }
    else
      rm -f "$MARKER"; die "export failed: $out"
    fi
  fi
  touch "$MARKER"
  eject_drive
  say "done: safe to unplug the drive"
}

cmd_auto() {  # run by launchd whenever /var/run/disk changes (a disk came or went)
  need_root
  need_drive
  if ! drive_present; then
    rm -f "$MARKER"
    if pool_imported; then
      echo "$(date '+%F %T') WARNING: the drive is gone but $POOL is still imported ($(pool_health)). It was unplugged without 'sudo mako detach'."
    fi
    return 0
  fi
  if [ -e "$MARKER" ]; then
    # Detached on purpose. A re-plug makes InvariantDisks recreate the link, so a link
    # newer than the marker means the drive was plugged back in.
    if [ "$(stat -f %m "$LINK")" -gt $(( $(stat -f %m "$MARKER") + 5 )) ]; then rm -f "$MARKER"
    else return 0; fi
  fi
  if pool_imported; then
    [ "$(pool_health)" = ONLINE ] && return 0
    echo "$(date '+%F %T') $POOL is $(pool_health), clearing errors"
    zpool clear "$POOL" 2>&1
    return 0
  fi
  echo "$(date '+%F %T') drive connected, importing $POOL via $IMPORT_LABEL"
  if launchd_import; then
    zfs mount -a 2>/dev/null
    spotlight_off
    report
  else
    echo "mako: import failed. If zpool said 'no such pool available', give $ZPOOL_BIN"
    echo "mako: Full Disk Access (System Settings > Privacy & Security > Full Disk Access)."
  fi
}

launchd_import() {  # start local.mako.import (program = zpool) and wait for the pool
  local try i
  for try in 1 2 3; do
    launchctl kickstart "system/$IMPORT_LABEL" >/dev/null 2>&1
    i=0
    while [ "$i" -lt 10 ]; do pool_imported && return 0; sleep 1; i=$((i + 1)); done
  done
  return 1
}

cmd_install() {
  need_root
  need_drive
  local src; src="$SCRIPT_DIR/$(basename "$0")"
  mkdir -p "$(dirname "$INSTALL_PATH")" "$(dirname "$CONF")"
  # root-owned: a root launchd job must never run a file your user account could edit
  [ "$src" = "$INSTALL_PATH" ] || install -m 755 -o root -g wheel "$src" "$INSTALL_PATH"
  # the installed mako reads the serial from here, never from a file your account can edit
  printf '# Written by mako install. External drive that holds %s (its name in /var/run/disk/by-serial/).\nDRIVE=%s\n' "$POOL" "$DRIVE" > "$CONF"
  chown root:wheel "$CONF"; chmod 644 "$CONF"
  cat > "$PLIST" <<EOF
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
  <key>Label</key>             <string>$LABEL</string>
  <key>ProgramArguments</key>  <array><string>$INSTALL_PATH</string><string>auto</string></array>
  <!-- InvariantDisks rewrites /var/run/disk/invariant.idle after every disk event -->
  <key>WatchPaths</key>        <array><string>/var/run/disk</string></array>
  <key>RunAtLoad</key>         <true/>
  <key>StandardOutPath</key>   <string>$LOG</string>
  <key>StandardErrorPath</key> <string>$LOG</string>
</dict>
</plist>
EOF
  cat > "$IMPORT_PLIST" <<EOF
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
  <key>Label</key>             <string>$IMPORT_LABEL</string>
  <!-- started on demand by $LABEL; zpool must be the program so its Full Disk Access counts -->
  <key>ProgramArguments</key>  <array><string>$ZPOOL_BIN</string><string>import</string><string>$POOL</string></array>
  <key>StandardOutPath</key>   <string>$LOG</string>
  <key>StandardErrorPath</key> <string>$LOG</string>
</dict>
</plist>
EOF
  chown root:wheel "$PLIST" "$IMPORT_PLIST"; chmod 644 "$PLIST" "$IMPORT_PLIST"
  launchctl bootout system/"$IMPORT_LABEL" 2>/dev/null || true
  launchctl bootstrap system "$IMPORT_PLIST" || die "couldn't load $IMPORT_PLIST"
  launchctl bootout system/"$LABEL" 2>/dev/null || true
  launchctl bootstrap system "$PLIST" || die "couldn't load $PLIST"
  say "installed $INSTALL_PATH, $CONF, $PLIST and $IMPORT_PLIST"
  echo
  say "ONE-TIME STEP: give zpool Full Disk Access, or macOS blocks the import on plug-in."
  say "  Opening System Settings > Privacy & Security > Full Disk Access, and Finder at zpool:"
  say "  drag 'zpool' from the Finder window into the list (or + then Cmd-Shift-G: $ZPOOL_BIN)"
  if [ -n "${SUDO_USER:-}" ]; then
    sudo -u "$SUDO_USER" open "x-apple.systempreferences:com.apple.preference.security?Privacy_AllFiles" 2>/dev/null || true
    sudo -u "$SUDO_USER" open -R "$ZPOOL_BIN" 2>/dev/null || true
  fi
}

cmd_uninstall() {
  need_root
  launchctl bootout system/"$LABEL" 2>/dev/null || true
  launchctl bootout system/"$IMPORT_LABEL" 2>/dev/null || true
  rm -f "$PLIST" "$IMPORT_PLIST" "$INSTALL_PATH" "$CONF" "$MARKER"
  say "removed auto-attach and $INSTALL_PATH (the pool and its data are untouched)"
}

usage() { sed -n '2,19p' "$0" | sed 's/^# \{0,1\}//'; }

CMD=${1:-status}; [ $# -gt 0 ] && shift
FORCE=0
for a in "$@"; do
  case "$a" in --force|-f) FORCE=1 ;; *) die "unknown option: $a (see: mako help)" ;; esac
done
FORCE_FLAG=""; [ "$FORCE" = 1 ] && FORCE_FLAG="-f"
CONSOLE_UID=${SUDO_UID:-$(stat -f %u /dev/console)}

case "$CMD" in
  status)    cmd_status ;;
  attach)    cmd_attach ;;
  detach)    cmd_detach ;;
  auto)      cmd_auto ;;
  install)   cmd_install ;;
  uninstall) cmd_uninstall ;;
  help|-h|--help) usage ;;
  *) usage; exit 2 ;;
esac
