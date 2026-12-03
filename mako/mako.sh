#!/bin/bash
# mako — safely attach / detach the "Mako" ZFS pool (on an external drive) on macOS, and
# snapshot / roll back the DBngin MySQL server whose datadir is on it (port 3310).
#
#   mako status            what's connected, imported, mounted and running   (no sudo)
#   sudo mako attach       import + mount the pool after plugging the drive in
#   sudo mako detach       stop the DBngin MySQL on Mako, export, eject  →  then unplug
#   sudo mako install      install as /usr/local/bin/mako + auto-attach on plug-in
#   sudo mako uninstall    remove both (the pool and its data are not touched)
#
#   mako snapshot [NAME]        stop MySQL, snapshot ALL its databases, start it again
#                               (NAME defaults to the date and time)
#   mako rollback [NAME]        stop MySQL, put ALL its databases back as they were in
#                               snapshot NAME (default: the newest one), start it again
#   mako snapshots              list snapshots and the disk space each one holds
#   mako snapshot-delete NAME   delete a snapshot
#   (no sudo needed for these four)
#
#   attach --force   use `zpool import -f` (only if the pool says it wasn't exported
#                    and you're sure no other computer is using the drive)
#   detach --force   export even if apps (Finder windows, a Terminal cd'd into Mako)
#                    still have files open. Never forces past a running mysqld.
#   snapshot / rollback --force
#                    stop MySQL even while a mysql/mysqldump/mydumper/myloader client
#                    (an import, an open mysql session) is connected to it.
#
# Snapshots cover that MySQL server only: not other MySQL servers (:3306), Redis, or files.
#
# Auto-attach needs /usr/local/zfs/bin/zpool in System Settings > Privacy & Security >
# Full Disk Access (one time; `install` opens both windows for you).
#
# Unplugging can't be automated: once the cable is out it's too late to shut MySQL
# down cleanly. Always run `sudo mako detach` first (or eject Mako in Finder, which
# refuses while MySQL has files open).
#
# Machine-specific values are kept out of git: the external drive's ID (DRIVE) and the
# dataset under Mako that holds the MySQL area (AREA) go in mako.local.conf next to this
# script (see mako.local.conf.example). `install` copies them to /usr/local/etc/mako.conf,
# which is where the installed mako reads them.
set -u
export PATH="/usr/local/zfs/bin:/usr/bin:/bin:/usr/sbin:/sbin"

POOL=Mako
SCRIPT_DIR=$(cd "$(dirname "$0")" && pwd)
LOCAL_CONF=$SCRIPT_DIR/mako.local.conf     # untracked: DRIVE=... and AREA=...
CONF=/usr/local/etc/mako.conf              # root-owned copy written by `install`
# conf_get KEY FILE: KEY's value in FILE. Read as data, never sourced: root runs this script.
conf_get() { [ -r "$2" ] && sed -n "s/^$1=\([A-Za-z0-9._-]\{1,\}\)[[:space:]]*\$/\1/p" "$2" | head -1; }
DRIVE=$(conf_get DRIVE "$LOCAL_CONF");   [ -n "$DRIVE" ]  || DRIVE=$(conf_get DRIVE "$CONF")
AREA=$(conf_get AREA "$LOCAL_CONF");     [ -n "$AREA" ]   || AREA=$(conf_get AREA "$CONF")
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
DB_DS=${AREA:+$POOL/$AREA/db/instance}    # the whole datadir of the DBngin MySQL server
START_TIMEOUT=300                          # how long to wait for MySQL to accept connections again
# clients that are probably mid-import or an open session: stopping MySQL would kill them
DB_TOOLS='^(mysql|mysqldump|mysqlpump|mysqlimport|mysqlsh|mydumper|myloader) '

say()  { echo "mako: $*"; }
warn() { echo "mako: $*" >&2; }
die()  { warn "$*"; exit 1; }
need_root() { [ "$(id -u)" -eq 0 ] || die "this needs root: sudo mako $CMD"; }
need_drive() {
  [ -n "$DRIVE" ] && return 0
  die "the external drive isn't set: put DRIVE=<its name in /var/run/disk/by-serial/> in $LOCAL_CONF, then: sudo mako install"
}
need_area() {
  [ -n "$AREA" ] && return 0
  die "AREA isn't set: put AREA=<dataset under $POOL> in $LOCAL_CONF (zfs list -d 1 $POOL), then: sudo mako install"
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
  if pool_imported && [ -z "$AREA" ]; then
    say "MySQL snapshots: unknown, AREA isn't set (put AREA=<dataset under $POOL> in $LOCAL_CONF)"
  elif pool_imported; then
    local snaps; snaps=$(db_snapshots)
    if [ -n "$snaps" ]; then say "MySQL snapshots: $(echo "$snaps" | wc -l | tr -d ' '), newest '$(echo "$snaps" | tail -1)' (mako snapshots)"
    else say "MySQL snapshots: none (mako snapshot NAME)"; fi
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
  # the installed mako reads its settings from here, never from a file your account can edit
  { printf '# Written by mako install (from mako.local.conf).\n'
    printf '# External drive that holds %s (its name in /var/run/disk/by-serial/):\nDRIVE=%s\n' "$POOL" "$DRIVE"
    printf '# Dataset under %s that holds the MySQL area:\nAREA=%s\n' "$POOL" "$AREA"
  } > "$CONF"
  chown root:wheel "$CONF"; chmod 644 "$CONF"
  [ -n "$AREA" ] || warn "AREA isn't set in $LOCAL_CONF: the snapshot commands won't work until it is"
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

# ---------------------------------------------------------------------------------------
# MySQL snapshots. The DBngin server keeps its whole datadir (every database, plus the
# redo/undo logs that make them consistent) on $DB_DS, so one ZFS snapshot of that
# dataset is an exact copy of the server. It is taken and restored with mysqld STOPPED:
# rolling back under a live or still-flushing mysqld corrupts the datadir.

db_mnt()       { zfs get -H -o value mountpoint "$DB_DS" 2>/dev/null; }
db_pid()       { pgrep -f -- "--datadir=$(db_mnt)/" 2>/dev/null | head -1; }
db_snapshots() { zfs list -H -t snapshot -o name -s creation "$DB_DS" 2>/dev/null | sed 's/.*@//'; }
db_arg()       { ps -o args= -p "$1" 2>/dev/null | tr ' ' '\n' | sed -n "s/^--$2=//p" | head -1; }

db_ready() {
  need_area
  pool_imported || die "$POOL is not imported (plug in the drive, or: sudo mako attach)"
  zfs list -H "$DB_DS" >/dev/null 2>&1 || die "$DB_DS doesn't exist"
}

valid_name() {
  case "$1" in
    ''|-*|*[!A-Za-z0-9._:-]*) die "snapshot names may only use letters, digits and . _ : - (got '$1')" ;;
  esac
}

# "command (pid N)" for each process connected to MySQL on port $1, except mysqld $2 itself
db_clients() {
  lsof -nP -iTCP:"$1" -sTCP:ESTABLISHED -Fpc 2>/dev/null |
    awk -v me="$2" '/^p/{p=substr($0,2)} /^c/{if (p!=me) print substr($0,2) " (pid " p ")"}' | sort -u
}

# Stop the DBngin MySQL whose datadir is on $DB_DS, and remember how to start it again
# (RESTART_JOB / RESTART_PLIST stay empty when it wasn't running).
db_stop() {
  local pid job clients busy
  RESTART_JOB=""; RESTART_PLIST=""
  pid=$(db_pid)
  if [ -z "$pid" ]; then
    say "MySQL isn't running on $DB_DS (it stays stopped)"
    return 0
  fi
  DB_PORT=$(db_arg "$pid" port); DB_PORT=${DB_PORT:-3306}
  DB_ERRLOG=$(db_arg "$pid" log-error)
  job=$(dbngin_job_for "$pid") ||
    die "mysqld $pid on $(db_mnt) isn't a DBngin server, so I can't restart it. Stop it yourself and retry."
  RESTART_PLIST=$(launchctl print "$job" 2>/dev/null | awk -F' = ' '/^\tpath = /{print $2; exit}')
  [ -n "$RESTART_PLIST" ] && [ -f "$RESTART_PLIST" ] ||
    die "can't find the launchd plist of $job, so I couldn't restart it. Stop the server in DBngin and retry."

  clients=$(db_clients "$DB_PORT" "$pid")
  busy=$(echo "$clients" | grep -E "$DB_TOOLS" || true)
  if [ -n "$busy" ] && [ "$FORCE" != 1 ]; then
    warn "these are connected to MySQL on port $DB_PORT (an import? an open mysql session?):"
    echo "$busy" | sed 's/^/    /' >&2
    die "stopping MySQL would kill them. Let them finish or close them, or rerun with --force"
  fi
  if [ -n "$clients" ]; then
    say "these will be disconnected:"; echo "$clients" | sed 's/^/    /'
  fi

  say "stopping DBngin MySQL (port $DB_PORT, pid $pid)"
  trap 'warn "interrupted: MySQL is stopped. Start the MySQL server in DBngin."; exit 130' INT TERM
  launchctl bootout "$job" 2>/dev/null || kill -TERM "$pid" 2>/dev/null
  wait_dead "$pid" || die "mysqld $pid is still running after ${STOP_TIMEOUT}s; nothing was changed"
  say "  stopped cleanly"
  RESTART_JOB=$job
}

db_start() {
  [ -n "$RESTART_JOB" ] || return 0
  local t=0
  say "starting DBngin MySQL again"
  # same launchd job + plist DBngin's Start uses (RunAtLoad + KeepAlive), in your GUI session
  if ! launchctl bootstrap "${RESTART_JOB%/*}" "$RESTART_PLIST" 2>/dev/null; then
    launchctl kickstart "$RESTART_JOB" 2>/dev/null ||
      { warn "couldn't start it: start the MySQL server in DBngin"; return 1; }
  fi
  until nc -z 127.0.0.1 "$DB_PORT" >/dev/null 2>&1; do
    if [ "$t" -ge "$START_TIMEOUT" ]; then
      warn "MySQL hasn't opened port $DB_PORT after ${START_TIMEOUT}s; see ${DB_ERRLOG:-its error log}"
      return 1
    fi
    [ "$t" -gt 0 ] && [ $((t % 15)) -eq 0 ] && say "  waiting for MySQL to accept connections…"
    sleep 1; t=$((t + 1))
  done
  trap - INT TERM
  say "  MySQL is up on port $DB_PORT (pid $(db_pid))"
}

cmd_snapshot() {
  db_ready
  local name=${NAME:-$(date +%Y-%m-%d-%H%M%S)} out rc=0
  valid_name "$name"
  zfs list -H -t snapshot "$DB_DS@$name" >/dev/null 2>&1 &&
    die "a snapshot named '$name' already exists (mako snapshots)"
  db_stop
  sync
  out=$(zfs snapshot "$DB_DS@$name" 2>&1) || rc=1
  db_start
  [ "$rc" = 0 ] || die "snapshot failed: $out"
  say "snapshot '$name' taken. To go back to it: mako rollback $name"
}

cmd_rollback() {
  db_ready
  local snaps target newer flag="" out rc=0 answer
  snaps=$(db_snapshots)
  [ -n "$snaps" ] || die "no snapshots yet (take one with: mako snapshot NAME)"
  target=${NAME:-$(echo "$snaps" | tail -1)}
  echo "$snaps" | grep -qxF -- "$target" ||
    die "no snapshot named '$target'. You have: $(echo $snaps)"
  newer=$(echo "$snaps" | awk -v t="$target" 'f{print} $0==t{f=1}')
  if [ -n "$newer" ]; then
    # zfs can only roll back to the newest snapshot; going further back destroys the newer ones
    warn "'$target' isn't the newest snapshot. Rolling back to it also DELETES these:"
    echo "$newer" | sed 's/^/    /' >&2
    [ -t 0 ] || die "refusing without a terminal to confirm. Delete them first (mako snapshot-delete NAME)."
    printf 'mako: delete them and roll back? [y/N] ' >&2
    read -r answer
    case "$answer" in y|Y|yes|YES) flag="-r" ;; *) die "cancelled, nothing changed" ;; esac
  fi
  say "rolling back to '$target' (taken $(zfs get -H -o value creation "$DB_DS@$target"))."
  say "everything written to this MySQL server since then is discarded"
  db_stop
  out=$(zfs rollback $flag "$DB_DS@$target" 2>&1) || rc=1
  db_start
  [ "$rc" = 0 ] || die "rollback failed (the data is unchanged): $out"
  say "rolled back to '$target'. Not included: other MySQL servers (:3306), Redis, files."
}

cmd_snapshots() {
  db_ready
  local list
  list=$(zfs list -H -t snapshot -o name,used,creation -s creation "$DB_DS" 2>/dev/null)
  [ -n "$list" ] || { say "no snapshots yet (take one with: mako snapshot NAME)"; return 0; }
  say "snapshots of the MySQL server on $DB_DS (oldest first):"
  printf '    %-28s %-8s %s\n' NAME HOLDS TAKEN
  echo "$list" | awk -F'\t' '{sub(/.*@/, "", $1); printf "    %-28s %-8s %s\n", $1, $2, $3}'
  say "HOLDS = disk space only that snapshot keeps (it grows as the live data changes)"
}

cmd_snapshot_delete() {
  db_ready
  [ -n "$NAME" ] || die "usage: mako snapshot-delete NAME (see: mako snapshots)"
  valid_name "$NAME"
  local used
  used=$(zfs get -H -o value used "$DB_DS@$NAME" 2>/dev/null) || die "no snapshot named '$NAME' (mako snapshots)"
  zfs destroy "$DB_DS@$NAME" || die "couldn't delete '$NAME'"
  say "deleted snapshot '$NAME' (freed $used)"
}

usage() { awk 'NR==1{next} /^#/{sub(/^# ?/, ""); print; next} {exit}' "$0"; }

CMD=${1:-status}; [ $# -gt 0 ] && shift
FORCE=0; NAME=""
for a in "$@"; do
  case "$a" in
    --force|-f) FORCE=1 ;;
    -*) die "unknown option: $a (see: mako help)" ;;
    *) case "$CMD" in snapshot|rollback|snapshot-delete) ;; *) die "unexpected argument: $a (see: mako help)" ;; esac
       [ -z "$NAME" ] || die "one snapshot name only (got '$NAME' and '$a')"
       NAME=$a ;;
  esac
done
FORCE_FLAG=""; [ "$FORCE" = 1 ] && FORCE_FLAG="-f"
CONSOLE_UID=${SUDO_UID:-$(stat -f %u /dev/console)}

# The snapshot commands run as you (ZFS rights are delegated to you, and DBngin's MySQL
# lives in your GUI session), so `sudo mako snapshot` just drops back to your account.
case "$CMD" in
  snapshot|rollback|snapshots|snapshot-delete)
    if [ "$(id -u)" -eq 0 ] && [ -n "${SUDO_USER:-}" ] && [ "$SUDO_USER" != root ]; then
      exec sudo -u "$SUDO_USER" "$0" "$CMD" ${NAME:+"$NAME"} ${FORCE_FLAG:+--force}
    fi ;;
esac

case "$CMD" in
  status)          cmd_status ;;
  attach)          cmd_attach ;;
  detach)          cmd_detach ;;
  auto)            cmd_auto ;;
  install)         cmd_install ;;
  uninstall)       cmd_uninstall ;;
  snapshot)        cmd_snapshot ;;
  rollback)        cmd_rollback ;;
  snapshots)       cmd_snapshots ;;
  snapshot-delete) cmd_snapshot_delete ;;
  help|-h|--help)  usage ;;
  *) usage; exit 2 ;;
esac
