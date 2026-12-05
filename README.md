# Sundial

Sundial is the fleet's schedule substrate. One OCaml binary, `pp-cron.exe`,
is both halves of it:

* **the box side** — an agent-first cron. It reads one job file per job,
  fires them from a min-heap on a monotonic clock, records every firing
  locally, and ships the records to central from a separate loop.
* **the central side** — `pp-cron serve`, an Eio/HTTP observability node that
  answers health, log/session, factory, task-surface, and Sundial telemetry
  routes out of one PostgreSQL database.

Design law, stated so it can be tested: **no firing depends on anything
off-box.** With DNS dead and central unreachable, every job still fires and
every run still lands in the local store. The absence of a record is data;
central never invents a "missing" verdict for a box that was simply down.

The normative specifications are [`pp-cron.borg`](pp-cron.borg) (record shape,
policies, executor, outbox, heartbeat, and the falsifiable acceptance gates
A1–A11 pinned by `test_spec.ml` and `test_acceptance.ml`) and
[`analytics.borg`](analytics.borg) (`task-surface` analytics).

## Layout

| Path | Role |
| --- | --- |
| `spec.ml` | Job and run record definitions, cron expression and `.sexp` grammar, validation (unknown keys, unknown values, and non-`0600` env files are refused) |
| `policies.ml` | `overlap` (skip/queue/kill), `on-miss` (skip/once/all), `retry`; auto-disable is refused |
| `envfile.ml` | Per-job `KEY=VALUE` env file parser and `child_env` builder, no shell expansion |
| `sched.ml` | Next-occurrence computation with explicit timezone and DST rule; monotonic min-heap |
| `exec.ml` | fork/exec in a fresh process group, deadline, group kill, bounded log tail |
| `daemon.ml` | The `run` loop: replay, dispatch, crash finalization, SIGHUP reload, local retention |
| `heartbeat.ml` | Expected-gap tracking; a gap is what turns silence into a verdict |
| `outbox.ml` | Local queue of unsent run records |
| `wire.ml` | The JSON codec shared by the box and central |
| `shipper.ml`, `http_client.ml` | `pp-cron ship`, the outbox drain over TLS, in its own failure domain |
| `obs_config.ml` | Service env file and bearer authentication (shared token or per-box token hashes) |
| `obs_db.ml`, `pg_wire.ml` | Postgres store, upsert semantics, retention maintenance |
| `server.ml` | The HTTP node behind `pp-cron serve` |
| `task_surface.ml` | Ledger/borg/audit sources behind `/api/task-surface` |
| `lens.ml` | Read-only PP prim projection (`sundial.lens/1`) over `cron_runs` (`GET /api/cron/lens` and `pp-cron lens`) |
| `deploy.ml`, `deploy/` | OpenBSD `rc.d/ppcron`, `newsyslog.conf`, named-command `doas.conf` verifier, `login.conf`, Linux `systemd` unit, `user_version` store migration |
| `triage.ml` | Escalation of persistent failure as a record, never a disable |
| `pp_cron.ml` | The single subcommand table |
| `jobs/*.sexp` | The declared jobs, validated in CI by `pp-cron check sundial/jobs` |

## Job files

One file per job, `/etc/pp-cron/jobs/<name>.sexp` (or `sundial/jobs/` in the
repo, checked by `pp-cron check`); read at start and on `SIGHUP`. A job that
fails validation at reload leaves the previous job set running and logs the
refusal — fail closed means keep executing the last known-good set.

```lisp
(job "acme-renew"
  (schedule "17 3 * * *")
  (tz "UTC")                  ; required (e.g. "UTC" or IANA zone)
  (cmd "/usr/local/bin/acme-client" "-n" "pricklypear.club")
  (timeout 900)
  (overlap skip)              ; skip | queue | kill <seconds>
  (on-miss once)              ; skip | once | all
  (retry 2 300)               ; attempts, delay seconds
  (heartbeat 93600)           ; expected max gap; must be >= the schedule cadence
  (tags ("tls" "club")))
```

Secrets never live here. A job names an `(env-from ...)` file that must be
`0600`; central holds no secrets for the box in either direction.

## Commands

```
pp-cron check [--doas-conf FILE] [--daemon-user USER] [<jobs-dir>...]
pp-cron deploy-check [--jobs DIR] [--env-dir DIR] [--token-file FILE] [--state DIR] [--doas-conf FILE]
pp-cron lens [--store DIR] [--box BOX] [--job JOB] [--since TS] [--verdict V]
             [--space SPACE] [--granularity run|day] [--limit N] [--out FILE] [--materialize DIR]
pp-cron run [--jobs DIR] [--state DIR] [--box ID] [--fire-now JOB]
             [--central URL] [--token-file FILE] [--retention-days N]
             [--log-file FILE] [--doas-conf FILE] [--require-unprivileged]
pp-cron status [--state DIR]         read local daemon/shipper status from state dir (0 alive, 1 stopped)
pp-cron ship [--state DIR] [--box ID] [--central URL] [--token-file FILE] [--once]
pp-cron serve [--env-file FILE] [--apply-schema]
pp-cron task-surface [--lane cards|borg|all] ... [--out FILE] [--ship]
pp-cron materialize-factory [--env-file FILE] [--out PATH]
pp-cron ingest <store-dir> <record-file>...   offline ingest into a store
pp-cron verify <store-dir>
```

Defaults: state from `--state`, else `$SUNDIAL_STATE_ROOT`, else
`~/.local/share/sundial`. For `pp-cron run`, `--state` / `SUNDIAL_STATE_ROOT`
prefers `<state>/jobs` over `/etc/pp-cron/jobs` (falling back when neither is
set and `/etc/pp-cron/jobs` is absent); `pp-cron check` with no args defaults
to `/etc/pp-cron/jobs`. `SUNDIAL_CENTRAL_URL`, `SUNDIAL_TOKEN_FILE`, and
`SUNDIAL_RETENTION_DAYS` mirror the flags.

Local state is plain files under the state dir: `runs/` (tamper-evident run
records), `outbox/` (unsent records), `spool/` (child logs), `status.json`,
`heartbeat.json`, `last-fired.sexp`, `running.sexp`, and `pid`. Retention
prunes `runs/` and never touches `outbox/`.

## HTTP routes (`pp-cron serve`)

UTF-8 JSON out, `Content-Length` always set, `Cache-Control: no-store` on
operational endpoints (while `/api/public/factory` and `/api/logs/public/factory`
send `Cache-Control: public, max-age=<ttl>` and `Access-Control-Allow-Origin: *`
when `OBSERVABILITY_PUBLIC_FACTORY_CACHE_SECONDS > 0`), request bodies never
logged, exception text never in a response. All routes except `/healthz`,
`/api/healthz`, and `/api/public/factory` (plus `/api/logs/public/factory`)
require `Authorization: Bearer`; a box token is confined to its own `box` on
both writes and reads, and any mismatch is refused whole with `403`.

| Route | Purpose |
| --- | --- |
| `GET /healthz`, `GET /api/healthz` | Liveness/readiness, name-compatible with `observability/service.py` |
| `POST /api/logs` | Log ingest |
| `POST /api/sessions` | Session ingest |
| `GET`/`POST /api/cron/runs` | Run records: ingest (idempotent by `(box, run_id)`; a superseding payload wins on `received_at`) and read back |
| `GET`/`POST /api/cron/jobs` | Schedule snapshots: replace a box's declared job set (`POST`) or read declared jobs (`GET`) |
| `POST /api/cron/heartbeat` | Box heartbeat ingest (a gap is the verdict) |
| `GET /api/cron/summary` | Fleet rollup |
| `GET /api/cron/lens` | Read-only PP prim projection (`sundial.lens/1`, `run` or `day` granularity; writes refused with `405`) |
| `POST /api/cron/maintenance` | Retention prune for runs and heartbeats (admin only) |
| `GET /api/task-surface` | Task/ledger surface assembled by `task_surface.ml` |
| `GET /api/public/factory`, `/api/logs/public/factory` | Factory's public log view, cached (cache TTL configurable, `materialize-factory` writes it to a file) |

Configuration comes from an env file (`--env-file`), literal `KEY=VALUE`,
never shell-evaluated: `OBSERVABILITY_DATABASE_URL` (required),
`OBSERVABILITY_TOKEN` or `OBSERVABILITY_BOX_TOKENS_FILE` (at least one),
`OBSERVABILITY_BIND_HOST` (default `127.0.0.1`), `OBSERVABILITY_BIND_PORT`
(default `8787`), `OBSERVABILITY_DB_TIMEOUT_SECONDS`,
`OBSERVABILITY_RUN_RETENTION_DAYS`, `OBSERVABILITY_HEARTBEAT_RETENTION_DAYS`,
`OBSERVABILITY_PUBLIC_FACTORY_CACHE_SECONDS`, `OBSERVABILITY_PUBLIC_FACTORY_OUT`.
The box token file holds `BOX SHA256HEX` lines and never the tokens.

## Build and test

```sh
dune build --root=sundial
dune runtest --root=sundial --force
```

The executable target is `sundial/pp-cron.exe` (`dune` copies `pp_cron.exe`
to that name; card a88d99). Tests are plain executables plus `alcotest`:

* `test_spec.ml` — job grammar, cron/timezone math, policies, executor, and
  acceptance gates A3, A5, A6, A7, A8, A9, A11
* `test_acceptance.ml`, `test_open_questions.ml`, `test_identity.ml` — the
  borg book is pinned: weakening a gate or deleting an open question fails
* `test_wire.ml`, `test_obs_ship.ml` — wire JSON/timestamp codecs and outbox shipping (A9, batching, backoff, E2E)
* `test_obs_config.ml`, `test_obs_db.ml`, `test_obs_server.ml`,
  `test_task_surface.ml` — the central node (including A4 idempotent upsert and A10 box confinement)

Two suites are opt-in against a live service and skip by default:
`SUNDIAL_OBS_DB_PG_URL` (real PostgreSQL pass) and `SUNDIAL_OBS_SHIP_E2E=1`
(end-to-end box-to-central ship).

## Not in scope

No per-box web server, no remote dispatch, no Postgres from the box, no
embedded durable-execution engine, no workflow DAGs, and no auto-disable: a
disabled job is an invisible outage carrying its own alibi. Each refusal and
the seam where it could return is recorded in `pp-cron.borg#non-goals`.
