#!/bin/sh
# Offline verification for sundial/pp-cron.borg#deployment artifacts and CLI checks.
# Runs on Linux or OpenBSD without requiring root, rcctl, or live /etc/doas.conf.
set -eu

SCRIPT_DIR=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
SUNDIAL_DIR=$(CDPATH= cd -- "$SCRIPT_DIR/.." && pwd)
BIN=${PP_CRON_BIN:-$SUNDIAL_DIR/_build/default/pp-cron.exe}

say() { echo "[verify-deploy] $*"; }
die() { echo "[verify-deploy] FAIL: $*" >&2; exit 1; }

[ -x "$BIN" ] || die "binary missing at $BIN (run: dune build --root=sundial)"

say "1. shell syntax checks (rc.d/ppcron, install-openbsd.sh)"
sh -n "$SUNDIAL_DIR/deploy/rc.d/ppcron"
sh -n "$SUNDIAL_DIR/deploy/install-openbsd.sh"
if command -v ksh >/dev/null 2>&1; then
	ksh -n "$SUNDIAL_DIR/deploy/rc.d/ppcron"
fi

say "2. install-openbsd.sh --dry-run"
sh "$SUNDIAL_DIR/deploy/install-openbsd.sh" --dry-run >/dev/null

say "3. staged DESTDIR install + pp-cron deploy-check on good layout"
TMP=$(mktemp -d "${TMPDIR:-/tmp}/sundial-deploy-verify.XXXXXX")
trap 'rm -rf "$TMP"' EXIT

DESTDIR="$TMP/root" SKIP_USER=1 SKIP_RCCTL=1 SKIP_CHECK=1 BINARY="$BIN" \
	sh "$SUNDIAL_DIR/deploy/install-openbsd.sh" >/dev/null

[ -x "$TMP/root/usr/local/bin/pp-cron.exe" ] || die "binary not staged"
[ -f "$TMP/root/etc/rc.d/ppcron" ] || die "rc.d/ppcron not staged"

cp "$SUNDIAL_DIR/jobs/factory-monitor.sexp" "$TMP/root/etc/pp-cron/jobs/"
cp "$SUNDIAL_DIR/jobs/backup-agent-memory.sexp" "$TMP/root/etc/pp-cron/jobs/"
printf 'test-box-token\n' > "$TMP/root/etc/pp-cron/env/token"
chmod 0640 "$TMP/root/etc/pp-cron/env/token"

"$BIN" deploy-check \
	--jobs "$TMP/root/etc/pp-cron/jobs" \
	--env-dir "$TMP/root/etc/pp-cron/env" \
	--token-file "$TMP/root/etc/pp-cron/env/token" \
	--state "$TMP/root/var/db/pp-cron" \
	--doas-conf "$SUNDIAL_DIR/deploy/doas.conf.example" >/dev/null

say "4. verify bad permissions and wildcard doas rules are refused"
chmod 0644 "$TMP/root/etc/pp-cron/env/token"
if "$BIN" deploy-check --token-file "$TMP/root/etc/pp-cron/env/token" >/dev/null 2>&1; then
	die "world-readable token file (0644) was not refused"
fi
chmod 0640 "$TMP/root/etc/pp-cron/env/token"

cat > "$TMP/bad-doas.conf" <<'EOF'
permit nopass _ppcron as root
EOF
if "$BIN" check --doas-conf "$TMP/bad-doas.conf" "$TMP/root/etc/pp-cron/jobs" >/dev/null 2>&1; then
	die "wildcard doas rule for _ppcron was not refused"
fi

say "5. verify declared repo jobs pass pp-cron check"
"$BIN" check "$SUNDIAL_DIR/jobs" >/dev/null

say "ALL OFFLINE DEPLOYMENT CHECKS PASSED"
