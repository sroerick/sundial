# Sundial (`pp-cron`) Deployment

Normative specification: [`../pp-cron.borg`](../pp-cron.borg) (`section deployment`).

## Shipped artifacts

| File | Purpose |
| --- | --- |
| `rc.d/ppcron` | OpenBSD `rc.d(8)` script running `/usr/local/bin/pp-cron.exe` as `_ppcron` with fail-closed `pp-cron check` on start and reload |
| `newsyslog.conf` | OpenBSD `newsyslog.conf(5)` snippet: 7 compressed rotations, `0640 _ppcron:_ppcron`, signals `SIGUSR1` using `/var/db/pp-cron/pid` |
| `doas.conf.example` | Reviewed named-command `doas.conf(5)` template (never a general rule for `_ppcron`) |
| `login.conf.example` | OpenBSD `login.conf(5)` `ppcron` login class |
| `pp-cron.service` | Linux `systemd` unit with `_ppcron` identity, `ExecStartPre` check, and `SIGHUP` reload |
| `install-openbsd.sh` | Idempotent OpenBSD install/upgrade script (supports `--dry-run` and `DESTDIR=` for offline staging) |

## Invariants enforced by `pp-cron`

1. **Unprivileged by default**: the daemon runs as `_ppcron` (`/sbin/nologin`, no home `/var/empty`). Passing `--require-unprivileged` (set in both `rc.d/ppcron` and `pp-cron.service`) refuses startup if `euid == 0`.
2. **Filesystem permissions**:
   - `/etc/pp-cron/jobs/` — mode `0755` (world-readable job definitions, no secrets)
   - `/etc/pp-cron/env/` — mode `0700` (per-job `0600` secret env files)
   - `/etc/pp-cron/env/token` — mode `0640` (or `0600`, never world-readable)
   - `/var/db/pp-cron/` and `/var/db/pp-cron/spool/` — owned by `_ppcron`
3. **Named-command privilege escalation**:
   - Jobs needing root declare `(as-root true)` with an absolute command path (or invoke `doas <abs-path>`).
   - `pp-cron check` and `pp-cron run` validate privileged jobs against `/etc/doas.conf` (or `--doas-conf FILE`) at startup and on `SIGHUP` reload.
   - Any general `permit` rule for `_ppcron` without an explicit `cmd` (or naming a shell/wrapper) is refused.
4. **Log rotation**: `newsyslog` rotates `/var/log/pp-cron/pp-cron.log` (7 rotations) and sends `SIGUSR1` to `/var/db/pp-cron/pid`; the daemon reopens its `--log-file` cleanly on `SIGUSR1`.
5. **Upgrades & store `user_version`**:
   - Upgrade procedure: install the new `pp-cron.exe`, run `pp-cron check`, then `rcctl restart ppcron`.
   - On startup, `pp-cron run` checks `<state_dir>/user_version`, migrates older versions forward to the current version, and refuses to start if `user_version` is newer than this binary supports.

## Offline vs. live OpenBSD verification

### Offline (runs on Linux / CI without root or OpenBSD)
- `dune runtest --root=sundial` (includes `test_deployment`: `doas.conf` parsing & refusal laws, layout mode checks, `user_version` forward migration & newer-schema refusal, live `SIGUSR1` log reopen, and deploy artifact checks).
- `sh sundial/scripts/verify-deploy.sh` (syntax-checks `rc.d/ppcron` and `install-openbsd.sh`, runs staged `DESTDIR=` dry-run/install, and executes `pp-cron.exe check` and `pp-cron.exe deploy-check` against staged fixtures).

### Live OpenBSD host only (cannot execute on Linux)
- Creating the `_ppcron` system user (`useradd -d /var/empty -s /sbin/nologin _ppcron`).
- Installing `/etc/login.conf` class and running `cap_mkdb /etc/login.conf`.
- Validating `/etc/doas.conf` with OpenBSD's `doas -C /etc/doas.conf`.
- Enabling/restarting via `rcctl enable ppcron && rcctl restart ppcron`.
- Triggering rotation with `newsyslog -F /var/log/pp-cron/pp-cron.log`.
