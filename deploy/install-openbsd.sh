#!/bin/sh
# Idempotent OpenBSD install / upgrade script for the pp-cron box daemon.
# Spec: sundial/pp-cron.borg#deployment
#
# Usage (live OpenBSD host, as root):
#   doas sh sundial/deploy/install-openbsd.sh
#
# Offline staging / dry-run (safe on Linux or non-root):
#   sh sundial/deploy/install-openbsd.sh --dry-run
#   DESTDIR=/tmp/stage SKIP_USER=1 SKIP_RCCTL=1 BINARY=/path/to/pp-cron.exe \
#     sh sundial/deploy/install-openbsd.sh
set -eu

DRY_RUN=0
for arg in "$@"; do
	case "$arg" in
		--dry-run) DRY_RUN=1 ;;
		-h|--help)
			echo "usage: $0 [--dry-run]"
			exit 0
			;;
		*)
			echo "install-openbsd: unknown option: $arg" >&2
			exit 2
			;;
	esac
done

SCRIPT_DIR=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
SUNDIAL_DIR=$(CDPATH= cd -- "$SCRIPT_DIR/.." && pwd)
DESTDIR=${DESTDIR:-}
DAEMON_USER=${DAEMON_USER:-_ppcron}
DAEMON_GROUP=${DAEMON_GROUP:-_ppcron}
BINARY=${BINARY:-$SUNDIAL_DIR/_build/default/pp-cron.exe}
BIN_DEST="$DESTDIR/usr/local/bin/pp-cron.exe"
JOBS_DIR="$DESTDIR/etc/pp-cron/jobs"
ENV_DIR="$DESTDIR/etc/pp-cron/env"
TOKEN_FILE="$ENV_DIR/token"
STATE_DIR="$DESTDIR/var/db/pp-cron"
SPOOL_DIR="$STATE_DIR/spool"
LOG_DIR="$DESTDIR/var/log/pp-cron"
RCD_DEST="$DESTDIR/etc/rc.d/ppcron"
DOAS_CONF=${DOAS_CONF:-/etc/doas.conf}
SKIP_USER=${SKIP_USER:-0}
SKIP_RCCTL=${SKIP_RCCTL:-0}
SKIP_CHECK=${SKIP_CHECK:-0}

say() { echo "==> $*"; }
die() { echo "install-openbsd: $*" >&2; exit 1; }
run() {
	if [ "$DRY_RUN" = "1" ]; then
		echo "[dry-run] $*"
	else
		"$@"
	fi
}

if [ "$DRY_RUN" != "1" ] && [ -z "$DESTDIR" ] && [ "$(id -u)" -ne 0 ]; then
	die "must run as root for live install (try: doas sh $0, or pass --dry-run / DESTDIR=...)"
fi

if [ "$DRY_RUN" != "1" ] && [ ! -x "$BINARY" ]; then
	die "binary not found or not executable: $BINARY (run: dune build --root=sundial pp-cron.exe)"
fi

# 1. Dedicated unprivileged user: _ppcron, /sbin/nologin, no home (/var/empty).
if [ "$SKIP_USER" != "1" ]; then
	if [ "$DRY_RUN" = "1" ]; then
		run useradd -c "Sundial pp-cron daemon" -d /var/empty -s /sbin/nologin -L ppcron "$DAEMON_USER"
	elif ! id "$DAEMON_USER" >/dev/null 2>&1; then
		say "creating unprivileged user $DAEMON_USER (/sbin/nologin, no home)"
		useradd -c "Sundial pp-cron daemon" -d /var/empty -s /sbin/nologin "$DAEMON_USER"
	fi
fi

# 2. Directory layout and exact permissions from sundial/pp-cron.borg#deployment:
#    /etc/pp-cron/jobs/ (0755), /etc/pp-cron/env/ (0700), token (0640),
#    /var/db/pp-cron/ + spool/ owned by _ppcron, /var/log/pp-cron/ owned by _ppcron.
say "ensuring directory layout and permissions"
if [ -n "$DESTDIR" ] || [ "$SKIP_USER" = "1" ]; then
	run install -d -m 0755 "$DESTDIR/usr/local/bin" "$DESTDIR/etc/rc.d" "$DESTDIR/etc/pp-cron" "$JOBS_DIR"
	run install -d -m 0700 "$ENV_DIR"
	run install -d -m 0750 "$STATE_DIR" "$SPOOL_DIR" "$LOG_DIR"
	run install -m 0755 "$BINARY" "$BIN_DEST"
	run install -m 0555 "$SCRIPT_DIR/rc.d/ppcron" "$RCD_DEST"
else
	run install -d -o root -g wheel -m 0755 /usr/local/bin /etc/rc.d /etc/pp-cron "$JOBS_DIR"
	run install -d -o "$DAEMON_USER" -g "$DAEMON_GROUP" -m 0700 "$ENV_DIR"
	run install -d -o "$DAEMON_USER" -g "$DAEMON_GROUP" -m 0750 "$STATE_DIR" "$SPOOL_DIR" "$LOG_DIR"
	if [ -f "$TOKEN_FILE" ]; then
		run chown "root:$DAEMON_GROUP" "$TOKEN_FILE"
		run chmod 0640 "$TOKEN_FILE"
	fi
	run install -o root -g wheel -m 0755 "$BINARY" "$BIN_DEST"
	run install -o root -g wheel -m 0555 "$SCRIPT_DIR/rc.d/ppcron" "$RCD_DEST"
fi

# 3. Validate schedule files and deployment layout BEFORE restarting daemon.
if [ "$SKIP_CHECK" != "1" ]; then
	say "validating jobs and deployment invariants with pp-cron check"
	if [ -n "$DOAS_CONF" ] && [ -r "$DOAS_CONF" ]; then
		run "$BIN_DEST" check --doas-conf "$DOAS_CONF" --daemon-user "$DAEMON_USER" "$JOBS_DIR"
	else
		run "$BIN_DEST" check --daemon-user "$DAEMON_USER" "$JOBS_DIR"
	fi
fi

# 4. Enable and restart via OpenBSD rcctl (live OpenBSD host only).
if [ "$SKIP_RCCTL" != "1" ]; then
	say "enabling and restarting ppcron via rcctl"
	run rcctl enable ppcron
	run rcctl restart ppcron
fi

say "pp-cron deployment complete"
echo "Reminder (live OpenBSD host):"
echo "  - Add sundial/deploy/newsyslog.conf entry to /etc/newsyslog.conf"
echo "  - Add sundial/deploy/login.conf.example class to /etc/login.conf && cap_mkdb /etc/login.conf"
echo "  - Install per-box bearer token at $TOKEN_FILE (root:$DAEMON_GROUP, mode 0640)"
echo "  - Review any root jobs in /etc/doas.conf and run: doas -C /etc/doas.conf"
