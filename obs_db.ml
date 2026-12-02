(* The central observability store: one backend record, two implementations.

   [make_pg_backend] speaks PostgreSQL through Pg_wire; [make_memory_backend]
   holds the same rows in tables so API and unit tests exercise identical
   behaviour without a database. The DDL below is observability/schema.sql
   verbatim and is what --apply-schema runs; keep the two in step.

   Column laws: JSON columns carry canonical JSON text, every timestamp is a
   timestamptz, and [missing] is a central-side verdict only. A box never sends
   it (Wire.parse_cron_run refuses it), so absence synthesis owns that word. *)

let schema =
  {|BEGIN;

CREATE TABLE IF NOT EXISTS boxes (
    name text PRIMARY KEY,
    first_seen_at timestamptz NOT NULL DEFAULT now(),
    last_seen_at timestamptz NOT NULL DEFAULT now()
);

CREATE TABLE IF NOT EXISTS log_events (
    box text NOT NULL REFERENCES boxes(name) ON DELETE RESTRICT,
    event_id text NOT NULL,
    card_id text,
    run_id text,
    session_id text,
    occurred_at timestamptz,
    received_at timestamptz NOT NULL DEFAULT now(),
    payload jsonb NOT NULL CHECK (jsonb_typeof(payload) = 'object'),
    PRIMARY KEY (box, event_id)
);

CREATE TABLE IF NOT EXISTS session_summaries (
    box text NOT NULL REFERENCES boxes(name) ON DELETE RESTRICT,
    session_id text NOT NULL,
    card_id text,
    run_id text,
    started_at timestamptz,
    ended_at timestamptz,
    received_at timestamptz NOT NULL DEFAULT now(),
    updated_at timestamptz NOT NULL DEFAULT now(),
    payload jsonb NOT NULL CHECK (jsonb_typeof(payload) = 'object'),
    PRIMARY KEY (box, session_id)
);

CREATE TABLE IF NOT EXISTS journal_events (
    box text NOT NULL REFERENCES boxes(name) ON DELETE RESTRICT,
    event_id text NOT NULL,
    card_id text,
    run_id text,
    session_id text NOT NULL,
    occurred_at timestamptz,
    received_at timestamptz NOT NULL DEFAULT now(),
    payload jsonb NOT NULL CHECK (jsonb_typeof(payload) = 'object'),
    PRIMARY KEY (box, event_id)
);

CREATE INDEX IF NOT EXISTS log_events_box_occurred_at_idx
    ON log_events (box, occurred_at DESC);
CREATE INDEX IF NOT EXISTS log_events_card_id_idx
    ON log_events (card_id) WHERE card_id IS NOT NULL;
CREATE INDEX IF NOT EXISTS log_events_run_id_idx
    ON log_events (run_id) WHERE run_id IS NOT NULL;
CREATE INDEX IF NOT EXISTS log_events_session_id_idx
    ON log_events (session_id) WHERE session_id IS NOT NULL;
CREATE INDEX IF NOT EXISTS log_events_received_at_idx
    ON log_events (received_at DESC);

CREATE INDEX IF NOT EXISTS session_summaries_card_id_idx
    ON session_summaries (card_id) WHERE card_id IS NOT NULL;
CREATE INDEX IF NOT EXISTS session_summaries_run_id_idx
    ON session_summaries (run_id) WHERE run_id IS NOT NULL;
CREATE INDEX IF NOT EXISTS session_summaries_started_at_idx
    ON session_summaries (started_at DESC);
CREATE INDEX IF NOT EXISTS session_summaries_updated_at_idx
    ON session_summaries (updated_at DESC);

CREATE INDEX IF NOT EXISTS journal_events_session_occurred_at_idx
    ON journal_events (box, session_id, occurred_at DESC);
CREATE INDEX IF NOT EXISTS journal_events_card_id_idx
    ON journal_events (card_id) WHERE card_id IS NOT NULL;
CREATE INDEX IF NOT EXISTS journal_events_run_id_idx
    ON journal_events (run_id) WHERE run_id IS NOT NULL;
CREATE INDEX IF NOT EXISTS journal_events_received_at_idx
    ON journal_events (received_at DESC);

CREATE TABLE IF NOT EXISTS cron_runs (
    box text NOT NULL,
    run_id text NOT NULL,
    job text NOT NULL,
    occurrence timestamptz NOT NULL,
    started timestamptz NOT NULL,
    finished timestamptz,
    exit_code integer,
    signal integer,
    verdict text NOT NULL CHECK (verdict IN ('ok', 'failed', 'timeout', 'missing')),
    failure_class text,
    attempt integer NOT NULL DEFAULT 1,
    log_tail text NOT NULL DEFAULT '',
    log_bytes bigint,
    evidence text NOT NULL DEFAULT '',
    received_at timestamptz NOT NULL DEFAULT now(),
    PRIMARY KEY (box, run_id)
);

CREATE TABLE IF NOT EXISTS cron_heartbeats (
    box text NOT NULL,
    ts timestamptz NOT NULL,
    uptime_s double precision NOT NULL,
    jobs_loaded integer NOT NULL,
    pending_outbox integer NOT NULL,
    in_flight integer NOT NULL,
    received_at timestamptz NOT NULL DEFAULT now(),
    PRIMARY KEY (box, ts)
);

CREATE TABLE IF NOT EXISTS cron_jobs (
    box text NOT NULL,
    job text NOT NULL,
    schedule text NOT NULL,
    tz text NOT NULL,
    heartbeat_s integer NOT NULL,
    timeout_s integer NOT NULL,
    tags jsonb NOT NULL DEFAULT '[]'::jsonb CHECK (jsonb_typeof(tags) = 'array'),
    seen_at timestamptz NOT NULL DEFAULT now(),
    PRIMARY KEY (box, job)
);

CREATE TABLE IF NOT EXISTS cron_rollups (
    box text NOT NULL,
    job text NOT NULL,
    day date NOT NULL,
    fired bigint NOT NULL DEFAULT 0,
    ok bigint NOT NULL DEFAULT 0,
    failed bigint NOT NULL DEFAULT 0,
    missing bigint NOT NULL DEFAULT 0,
    PRIMARY KEY (box, job, day)
);

CREATE TABLE IF NOT EXISTS factory_live_snapshots (
    box text PRIMARY KEY REFERENCES boxes(name) ON DELETE RESTRICT,
    event_id text NOT NULL,
    occurred_at timestamptz,
    received_at timestamptz NOT NULL DEFAULT now(),
    payload jsonb NOT NULL CHECK (jsonb_typeof(payload) = 'object')
);

CREATE INDEX IF NOT EXISTS factory_live_snapshots_latest_idx
    ON factory_live_snapshots (occurred_at DESC NULLS LAST, received_at DESC);

CREATE INDEX IF NOT EXISTS cron_runs_box_occurrence_idx
    ON cron_runs (box, occurrence DESC);
CREATE INDEX IF NOT EXISTS cron_runs_job_occurrence_idx
    ON cron_runs (job, occurrence DESC);
CREATE INDEX IF NOT EXISTS cron_heartbeats_box_ts_idx
    ON cron_heartbeats (box, ts DESC);

COMMIT;|}

(* ------------------------------------------------------------------ *)
(* Read types                                                          *)
(* ------------------------------------------------------------------ *)

(* Wire.cron_verdict deliberately has no [Missing]: a box cannot send it.
   Stored rows can, so reads use this wider four-way type. *)
type verdict = [ `Ok | `Failed | `Timeout | `Missing ]

let verdict_of_wire (v : Wire.cron_verdict) : verdict =
  match v with `Ok -> `Ok | `Failed -> `Failed | `Timeout -> `Timeout

let verdict_to_wire (v : verdict) : Wire.cron_verdict option =
  match v with
  | `Ok -> Some `Ok
  | `Failed -> Some `Failed
  | `Timeout -> Some `Timeout
  | `Missing -> None

let verdict_to_string = function
  | `Ok -> "ok"
  | `Failed -> "failed"
  | `Timeout -> "timeout"
  | `Missing -> "missing"

let verdict_of_string = function
  | "ok" -> `Ok
  | "failed" -> `Failed
  | "timeout" -> `Timeout
  | "missing" -> `Missing
  | other -> invalid_arg (Printf.sprintf "unknown cron verdict %S" other)

(* A cron_runs row: Wire.cron_run plus what only the store knows, the owning
   box and the server receive time. *)
type run_row = {
  box : string;
  run_id : string;
  job : string;
  occurrence : float;
  started : float;
  finished : float option;
  exit_code : int option;
  signal : int option;
  verdict : verdict;
  failure_class : string option;
  attempt : int;
  log_tail : string;
  log_bytes : int64 option;
  evidence : string;
  received_at : float;
}

type job_row = {
  box : string;
  job : string;
  schedule : string;
  tz : string;
  heartbeat_s : int;
  timeout_s : int;
  tags : string list;
  seen_at : float;
}

type rollup = {
  box : string;
  job : string;
  day : string;                 (* UTC YYYY-MM-DD *)
  fired : int;                  (* runs that fired: ok + failed + timeout *)
  ok : int;
  failed : int;                 (* failed and timeout *)
  missing : int;                (* synthesized absences *)
}

type log_counts = { accepted : int; inserted : int; duplicates : int }

type session_counts = {
  sessions : int;
  summaries_upserted : int;
  events : int;
  events_inserted : int;
  events_duplicate : int;
}

type purge_counts = {
  folded_runs : int;
  deleted_runs : int;
  deleted_heartbeats : int;
}

type job_summary = {
  job : string;
  schedule : string;
  tz : string;
  heartbeat_s : int;
  timeout_s : int;
  tags : string list;
  last_run : run_row option;    (* latest by occurrence, any verdict *)
  last_ok : float option;       (* latest ok occurrence *)
  missing : int;                (* stored absences, retention window *)
}

type box_summary = {
  box : string;
  live : bool;
  last_beat : float option;
  jobs_loaded : int option;
  pending_outbox : int option;
  in_flight : int option;
  jobs : job_summary list;
}

(* ------------------------------------------------------------------ *)
(* The backend record                                                  *)
(* ------------------------------------------------------------------ *)

type backend = {
  ping : unit -> bool;
  apply_schema : unit -> unit;
  insert_logs : string -> Wire.event list -> log_counts;
  upsert_sessions : string -> Wire.session list -> session_counts;
  upsert_cron_runs : string -> Wire.cron_run list -> int;
  replace_cron_jobs : string -> Wire.cron_job list -> int;
  insert_cron_heartbeat : Heartbeat.beat -> unit;
  list_cron_runs :
    ?box:string -> ?job:string -> ?since:float -> ?verdict:verdict ->
    ?limit:int -> unit -> run_row list;
  list_cron_jobs : ?box:string -> unit -> job_row list;
  list_cron_rollups : ?box:string -> ?job:string -> unit -> rollup list;
  cron_summary : ?box:string -> now:float -> unit -> box_summary list;
  sweep_missing : now:float -> unit -> int;
  rollup_and_purge :
    now:float -> run_retention_days:int -> heartbeat_retention_days:int ->
    unit -> purge_counts;
  latest_public_factory : unit -> Yojson.Safe.t;
}

(* ------------------------------------------------------------------ *)
(* Shared helpers                                                      *)
(* ------------------------------------------------------------------ *)

let default_limit = 100
let max_limit = 1000
let clamp_limit n = max 1 (min max_limit n)

(* Wire carries Unix seconds; PostgreSQL timestamptz parameters are passed as
   ISO text and parsed back through extract(epoch ...)::text. *)
let float_param f = Printf.sprintf "%.6f" f

let utc_day ts =
  let tm = Unix.gmtime ts in
  Printf.sprintf "%04d-%02d-%02d" (tm.Unix.tm_year + 1900) (tm.Unix.tm_mon + 1)
    tm.Unix.tm_mday

let tags_to_json tags =
  `List (List.map (fun t -> `String t) tags) |> Yojson.Safe.to_string

let tags_of_json text =
  match Yojson.Safe.from_string text with
  | `List items ->
    List.filter_map (function `String s -> Some s | _ -> None) items
  | _ -> []

let expectation_of_job (j : job_row) =
  match
    try Some (Spec.parse_cron ~file:"cron_jobs" ~line:0 j.schedule)
    with Spec.Refused _ -> None
  with
  | None -> None
  | Some cron ->
    Some { Heartbeat.job = j.job; cron; tz = j.tz;
           heartbeat = float_of_int j.heartbeat_s }

(* JSON encoders for the read surface; stage D's server writes these directly. *)
let json_of_run_row (r : run_row) =
  let opt_string = function Some s -> `String s | None -> `Null in
  let opt_int = function Some i -> `Int i | None -> `Null in
  let opt_int64 = function
    | Some i -> `Intlit (Int64.to_string i)
    | None -> `Null
  in
  let opt_float = function Some f -> `Float f | None -> `Null in
  `Assoc
    [ ("box", `String r.box); ("run_id", `String r.run_id);
      ("job", `String r.job); ("occurrence", `Float r.occurrence);
      ("started", `Float r.started); ("finished", opt_float r.finished);
      ("exit_code", opt_int r.exit_code); ("signal", opt_int r.signal);
      ("verdict", `String (verdict_to_string r.verdict));
      ("failure_class", opt_string r.failure_class);
      ("attempt", `Int r.attempt); ("log_tail", `String r.log_tail);
      ("log_bytes", opt_int64 r.log_bytes); ("evidence", `String r.evidence);
      ("received_at", `Float r.received_at) ]

let json_of_job_row (j : job_row) =
  `Assoc
    [ ("box", `String j.box); ("job", `String j.job);
      ("schedule", `String j.schedule); ("tz", `String j.tz);
      ("heartbeat_s", `Int j.heartbeat_s); ("timeout_s", `Int j.timeout_s);
      ("tags", `List (List.map (fun t -> `String t) j.tags));
      ("seen_at", `Float j.seen_at) ]

(* ------------------------------------------------------------------ *)
(* PostgreSQL backend                                                  *)
(* ------------------------------------------------------------------ *)

let pg_required row i =
  match List.nth_opt row i with
  | Some (Some value) -> value
  | _ -> failwith (Printf.sprintf "obs_db: NULL in required column %d" i)

let pg_optional row i =
  match List.nth_opt row i with
  | Some value -> value
  | None -> None

let pg_int row i = match pg_optional row i with
  | Some s -> Some (int_of_string s)
  | None -> None

let pg_int64 row i = match pg_optional row i with
  | Some s -> Some (Int64.of_string s)
  | None -> None

let pg_float row i = match pg_optional row i with
  | Some s -> Some (float_of_string s)
  | None -> None

let pg_float_required row i = float_of_string (pg_required row i)

let run_row_of_pg row =
  { box = pg_required row 0;
    run_id = pg_required row 1;
    job = pg_required row 2;
    occurrence = pg_float_required row 3;
    started = pg_float_required row 4;
    finished = pg_float row 5;
    exit_code = pg_int row 6;
    signal = pg_int row 7;
    verdict = verdict_of_string (pg_required row 8);
    failure_class = pg_optional row 9;
    attempt = int_of_string (pg_required row 10);
    log_tail = pg_required row 11;
    log_bytes = pg_int64 row 12;
    evidence = pg_required row 13;
    received_at = pg_float_required row 14 }

let run_columns =
  "box, run_id, job, extract(epoch from occurrence)::text, \
   extract(epoch from started)::text, extract(epoch from finished)::text, \
   exit_code, signal, verdict, failure_class, attempt, log_tail, log_bytes, \
   evidence, extract(epoch from received_at)::text"

let job_row_of_pg row =
  { box = pg_required row 0;
    job = pg_required row 1;
    schedule = pg_required row 2;
    tz = pg_required row 3;
    heartbeat_s = int_of_string (pg_required row 4);
    timeout_s = int_of_string (pg_required row 5);
    tags = tags_of_json (pg_required row 6);
    seen_at = pg_float_required row 7 }

let job_columns =
  "box, job, schedule, tz, heartbeat_s, timeout_s, tags::text, \
   extract(epoch from seen_at)::text"

let touch_box conn box =
  ignore
    (Pg_wire.query conn
       "INSERT INTO boxes (name) VALUES ($1::text) \
        ON CONFLICT (name) DO UPDATE SET last_seen_at = now()"
       [ Some box ])

let upsert_run_sql =
  "INSERT INTO cron_runs \
   (box, run_id, job, occurrence, started, finished, exit_code, signal, \
    verdict, failure_class, attempt, log_tail, log_bytes, evidence) \
   VALUES ($1::text, $2::text, $3::text, \
           to_timestamp($4::text::double precision), \
           to_timestamp($5::text::double precision), \
           CASE WHEN $6::text IS NULL THEN NULL \
                ELSE to_timestamp($6::text::double precision) END, \
           $7::text::int, $8::text::int, $9::text, $10::text, $11::text::int, \
           $12::text, $13::text::bigint, $14::text) \
   ON CONFLICT (box, run_id) DO UPDATE SET \
     job = EXCLUDED.job, occurrence = EXCLUDED.occurrence, \
     started = EXCLUDED.started, finished = EXCLUDED.finished, \
     exit_code = EXCLUDED.exit_code, signal = EXCLUDED.signal, \
     verdict = EXCLUDED.verdict, failure_class = EXCLUDED.failure_class, \
     attempt = EXCLUDED.attempt, log_tail = EXCLUDED.log_tail, \
     log_bytes = EXCLUDED.log_bytes, evidence = EXCLUDED.evidence, \
     received_at = now()"

let run_params box (r : Wire.cron_run) =
  [ Some box; Some r.run_id; Some r.job; Some (float_param r.occurrence);
    Some (float_param r.started); Option.map float_param r.finished;
    Option.map string_of_int r.exit_code; Option.map string_of_int r.signal;
    Some (Wire.cron_verdict_to_string r.verdict); r.failure_class;
    Some (string_of_int r.attempt); Some r.log_tail;
    Option.map Int64.to_string r.log_bytes; Some r.evidence ]

let pg_list_cron_runs conn ?box ?job ?since ?verdict ?limit () =
  let params = ref [] in
  let n = ref 0 in
  let param value =
    incr n;
    params := !params @ [ value ];
    Printf.sprintf "$%d" !n
  in
  let clauses = ref [] in
  let add clause = clauses := clause :: !clauses in
  (match box with
   | Some b -> add (Printf.sprintf "box = %s::text" (param (Some b)))
   | None -> ());
  (match job with
   | Some j -> add (Printf.sprintf "job = %s::text" (param (Some j)))
   | None -> ());
  (match since with
   | Some s ->
     add
       (Printf.sprintf "occurrence >= to_timestamp(%s::text::double precision)"
          (param (Some (float_param s))))
   | None -> ());
  (match verdict with
   | Some v -> add (Printf.sprintf "verdict = %s::text" (param (Some (verdict_to_string v))))
   | None -> ());
  let where =
    match List.rev !clauses with
    | [] -> ""
    | cs -> " WHERE " ^ String.concat " AND " cs
  in
    (* An omitted or empty limit reads the default window, never the whole table. *)
    let limit = match limit with None -> default_limit | Some l -> clamp_limit l in
    let limit_sql =
      Printf.sprintf " LIMIT %s::int" (param (Some (string_of_int limit)))
    in
  let sql =
    Printf.sprintf "SELECT %s FROM cron_runs%s ORDER BY occurrence DESC, run_id%s"
      run_columns where limit_sql
  in
  let rows, _ = Pg_wire.query conn sql !params in
  List.map run_row_of_pg rows

let pg_list_cron_jobs conn ?box () =
  let sql, params =
    match box with
    | Some b ->
      (Printf.sprintf "SELECT %s FROM cron_jobs WHERE box = $1::text ORDER BY box, job" job_columns,
       [ Some b ])
    | None ->
      (Printf.sprintf "SELECT %s FROM cron_jobs ORDER BY box, job" job_columns, [])
  in
  let rows, _ = Pg_wire.query conn sql params in
  List.map job_row_of_pg rows

let pg_last_beat conn ?box () =
  let sql, params =
    match box with
    | Some b ->
      ("SELECT DISTINCT ON (box) box, extract(epoch from ts)::text, \
        jobs_loaded, pending_outbox, in_flight FROM cron_heartbeats \
        WHERE box = $1::text ORDER BY box, ts DESC",
       [ Some b ])
    | None ->
      ("SELECT DISTINCT ON (box) box, extract(epoch from ts)::text, \
        jobs_loaded, pending_outbox, in_flight FROM cron_heartbeats \
        ORDER BY box, ts DESC",
       [])
  in
  let rows, _ = Pg_wire.query conn sql params in
  List.map
    (fun row ->
      (pg_required row 0, pg_float_required row 1, pg_int row 2, pg_int row 3,
       pg_int row 4))
    rows

(* The summary facets are set-based: one query per facet covers every job at
   once, so a box with N jobs costs a constant number of round trips. *)
let pg_run_facet_where ?box ?(extra = "") () =
  match (box, extra) with
  | None, "" -> ([], "")
  | None, extra -> ([], " WHERE " ^ extra)
  | Some b, "" -> ([ Some b ], " WHERE box = $1::text")
  | Some b, extra -> ([ Some b ], " WHERE box = $1::text AND " ^ extra)

let pg_latest_runs conn ?box () =
  let params, where = pg_run_facet_where ?box () in
  let rows, _ =
    Pg_wire.query conn
      (Printf.sprintf
         "SELECT DISTINCT ON (box, job) %s FROM cron_runs%s \
          ORDER BY box, job, occurrence DESC, run_id"
         run_columns where)
      params
  in
  List.map
    (fun row -> ((pg_required row 0, pg_required row 2), run_row_of_pg row))
    rows

let pg_last_oks conn ?box () =
  let params, where = pg_run_facet_where ?box ~extra:"verdict = 'ok'" () in
  let rows, _ =
    Pg_wire.query conn
      (Printf.sprintf
         "SELECT box, job, extract(epoch from max(occurrence))::text \
          FROM cron_runs%s GROUP BY box, job"
         where)
      params
  in
  List.map
    (fun row -> ((pg_required row 0, pg_required row 1), pg_float_required row 2))
    rows

let pg_missing_counts conn ?box () =
  let params, where =
    pg_run_facet_where ?box ~extra:"verdict = 'missing'" ()
  in
  let rows, _ =
    Pg_wire.query conn
      (Printf.sprintf
         "SELECT box, job, count(*)::text FROM cron_runs%s GROUP BY box, job"
         where)
      params
  in
  List.map
    (fun row ->
      ((pg_required row 0, pg_required row 1), int_of_string (pg_required row 2)))
    rows

let index_facet pairs =
  let table = Hashtbl.create (max 8 (List.length pairs)) in
  List.iter (fun (key, value) -> Hashtbl.replace table key value) pairs;
  table

let is_factory_live_payload payload_json =
  try
    match Yojson.Safe.from_string payload_json with
    | `Assoc fields ->
      List.assoc_opt "kind" fields = Some (`String "factory-live")
    | _ -> false
  with _ -> false

let make_pg_backend pool =
  let with_conn f = Pg_wire.with_conn pool f in
  let with_tx f = with_conn (fun conn -> Pg_wire.with_tx conn f) in
  {
    ping =
      (fun () ->
        try
          match with_conn (fun conn -> Pg_wire.query conn "SELECT 1" []) with
          | [ [ Some "1" ] ], _ -> true
          | _ -> false
        with _ -> false);
    apply_schema =
      (fun () -> with_conn (fun conn -> Pg_wire.simple_exec conn schema));
    insert_logs =
      (fun box events ->
        with_tx (fun conn ->
          touch_box conn box;
          let inserted = ref 0 in
          List.iter
            (fun (e : Wire.event) ->
              let _, affected =
                Pg_wire.query conn
                  "INSERT INTO log_events \
                   (box, event_id, card_id, run_id, session_id, occurred_at, payload) \
                   VALUES ($1::text, $2::text, $3::text, $4::text, $5::text, \
                           $6::timestamptz, $7::jsonb) \
                   ON CONFLICT (box, event_id) DO NOTHING"
                  [ Some box; Some e.event_id; e.card_id; e.run_id; e.session_id;
                    e.occurred_at; Some e.payload_json ]
              in
              inserted := !inserted + affected;
              if is_factory_live_payload e.payload_json then
                ignore
                  (Pg_wire.query conn
                     "INSERT INTO factory_live_snapshots \
                      (box, event_id, occurred_at, received_at, payload) \
                      VALUES ($1::text, $2::text, $3::timestamptz, now(), $4::jsonb) \
                      ON CONFLICT (box) DO UPDATE SET \
                        event_id = EXCLUDED.event_id, \
                        occurred_at = EXCLUDED.occurred_at, \
                        received_at = now(), \
                        payload = EXCLUDED.payload \
                      WHERE factory_live_snapshots.occurred_at IS NULL \
                         OR EXCLUDED.occurred_at IS NULL \
                         OR EXCLUDED.occurred_at >= factory_live_snapshots.occurred_at"
                     [ Some box; Some e.event_id; e.occurred_at; Some e.payload_json ]))
            events;
          let accepted = List.length events in
          { accepted; inserted = !inserted; duplicates = accepted - !inserted }));
    upsert_sessions =
      (fun box sessions ->
        with_tx (fun conn ->
          touch_box conn box;
          let events_total = ref 0 and inserted = ref 0 in
          List.iter
            (fun (s : Wire.session) ->
              ignore
                (Pg_wire.query conn
                   "INSERT INTO session_summaries \
                    (box, session_id, card_id, run_id, started_at, ended_at, \
                     payload, updated_at) \
                    VALUES ($1::text, $2::text, $3::text, $4::text, \
                            $5::timestamptz, $6::timestamptz, $7::jsonb, now()) \
                    ON CONFLICT (box, session_id) DO UPDATE SET \
                      card_id = EXCLUDED.card_id, run_id = EXCLUDED.run_id, \
                      started_at = EXCLUDED.started_at, \
                      ended_at = EXCLUDED.ended_at, \
                      payload = EXCLUDED.payload, updated_at = now()"
                   [ Some box; Some s.session_id; s.card_id; s.run_id;
                     s.started_at; s.ended_at; Some s.payload_json ]);
              List.iter
                (fun (e : Wire.event) ->
                  incr events_total;
                  let _, affected =
                    Pg_wire.query conn
                      "INSERT INTO journal_events \
                       (box, event_id, card_id, run_id, session_id, occurred_at, payload) \
                       VALUES ($1::text, $2::text, $3::text, $4::text, $5::text, \
                               $6::timestamptz, $7::jsonb) \
                       ON CONFLICT (box, event_id) DO NOTHING"
                      [ Some box; Some e.event_id; e.card_id; e.run_id;
                        e.session_id; e.occurred_at; Some e.payload_json ]
                  in
                  inserted := !inserted + affected)
                s.events)
            sessions;
          { sessions = List.length sessions;
            summaries_upserted = List.length sessions;
            events = !events_total; events_inserted = !inserted;
            events_duplicate = !events_total - !inserted }));
    upsert_cron_runs =
      (fun box runs ->
        with_tx (fun conn ->
          List.iter
            (fun (r : Wire.cron_run) ->
              ignore (Pg_wire.query conn upsert_run_sql (run_params box r)))
            runs;
          List.length runs));
    replace_cron_jobs =
      (fun box jobs ->
        with_tx (fun conn ->
          ignore
            (Pg_wire.query conn "DELETE FROM cron_jobs WHERE box = $1::text"
               [ Some box ]);
          List.iter
            (fun (j : Wire.cron_job) ->
              ignore
                (Pg_wire.query conn
                   "INSERT INTO cron_jobs \
                    (box, job, schedule, tz, heartbeat_s, timeout_s, tags, seen_at) \
                    VALUES ($1::text, $2::text, $3::text, $4::text, \
                            $5::text::int, $6::text::int, $7::text::jsonb, now()) \
                    ON CONFLICT (box, job) DO UPDATE SET \
                      schedule = EXCLUDED.schedule, tz = EXCLUDED.tz, \
                      heartbeat_s = EXCLUDED.heartbeat_s, \
                      timeout_s = EXCLUDED.timeout_s, \
                      tags = EXCLUDED.tags, seen_at = now()"
                   [ Some box; Some j.job; Some j.schedule; Some j.tz;
                     Some (string_of_int j.heartbeat_s);
                     Some (string_of_int j.timeout_s);
                     Some (tags_to_json j.tags) ])) jobs;
          List.length jobs));
    insert_cron_heartbeat =
      (fun (b : Heartbeat.beat) ->
        with_conn (fun conn ->
          ignore
            (Pg_wire.query conn
               "INSERT INTO cron_heartbeats \
                (box, ts, uptime_s, jobs_loaded, pending_outbox, in_flight) \
                VALUES ($1::text, to_timestamp($2::text::double precision), \
                        $3::text::double precision, $4::text::int, \
                        $5::text::int, $6::text::int) \
                ON CONFLICT (box, ts) DO NOTHING"
               [ Some b.box; Some (float_param b.ts);
                 Some (float_param b.uptime_s);
                 Some (string_of_int b.jobs_loaded);
                 Some (string_of_int b.pending_outbox);
                 Some (string_of_int b.in_flight) ])));
    list_cron_runs =
      (fun ?box ?job ?since ?verdict ?limit () ->
        with_conn (fun conn ->
          pg_list_cron_runs conn ?box ?job ?since ?verdict ?limit ()));
    list_cron_jobs =
      (fun ?box () -> with_conn (fun conn -> pg_list_cron_jobs conn ?box ()));
    list_cron_rollups =
      (fun ?box ?job () ->
        with_conn (fun conn ->
          let clauses = ref [] and params = ref [] and n = ref 0 in
          let param v =
            incr n;
            params := !params @ [ v ];
            Printf.sprintf "$%d" !n
          in
          (match box with
           | Some b -> clauses := (Printf.sprintf "box = %s::text" (param (Some b))) :: !clauses
           | None -> ());
          (match job with
           | Some j -> clauses := (Printf.sprintf "job = %s::text" (param (Some j))) :: !clauses
           | None -> ());
          let where =
            match !clauses with
            | [] -> ""
            | cs -> " WHERE " ^ String.concat " AND " (List.rev cs)
          in
          let rows, _ =
            Pg_wire.query conn
              (Printf.sprintf
                 "SELECT box, job, to_char(day, 'YYYY-MM-DD'), fired, ok, failed, \
                  missing FROM cron_rollups%s ORDER BY day DESC, box, job"
                 where)
              !params
          in
          List.map
            (fun row ->
              { box = pg_required row 0; job = pg_required row 1;
                day = pg_required row 2;
                fired = int_of_string (pg_required row 3);
                ok = int_of_string (pg_required row 4);
                failed = int_of_string (pg_required row 5);
                missing = int_of_string (pg_required row 6) })
            rows));
    cron_summary =
      (fun ?box ~now () ->
        with_conn (fun conn ->
          let jobs = pg_list_cron_jobs conn ?box () in
          let beats = pg_last_beat conn ?box () in
            let latest = index_facet (pg_latest_runs conn ?box ()) in
            let last_oks = index_facet (pg_last_oks conn ?box ()) in
            let missings = index_facet (pg_missing_counts conn ?box ()) in
          let boxes = ref [] in
          let note b = if not (List.mem b !boxes) then boxes := b :: !boxes in
          List.iter (fun (j : job_row) -> note j.box) jobs;
          List.iter (fun (b, _, _, _, _) -> note b) beats;
          let boxes = List.sort String.compare (List.rev !boxes) in
          List.map
            (fun box ->
              let last = List.find_opt (fun (b, _, _, _, _) -> b = box) beats in
              let last_beat = Option.map (fun (_, ts, _, _, _) -> ts) last in
              let live = Heartbeat.liveness ~last_beat ~now = `Alive in
              let box_jobs = List.filter (fun (j : job_row) -> j.box = box) jobs in
              { box; live; last_beat;
                jobs_loaded = Option.bind last (fun (_, _, v, _, _) -> v);
                pending_outbox = Option.bind last (fun (_, _, _, v, _) -> v);
                in_flight = Option.bind last (fun (_, _, _, _, v) -> v);
                jobs =
                  List.map
                    (fun (j : job_row) ->
                      { job = j.job; schedule = j.schedule; tz = j.tz;
                        heartbeat_s = j.heartbeat_s; timeout_s = j.timeout_s;
                        tags = j.tags;
                        last_run = Hashtbl.find_opt latest (box, j.job);
                        last_ok = Hashtbl.find_opt last_oks (box, j.job);
                        missing =
                          Option.value
                            (Hashtbl.find_opt missings (box, j.job))
                            ~default:0 })
                    box_jobs })
            boxes));
    sweep_missing =
      (fun ~now () ->
        with_tx (fun conn ->
          let beat_rows, _ =
            Pg_wire.query conn
              "SELECT box, extract(epoch from max(ts))::text \
               FROM cron_heartbeats GROUP BY box"
              []
          in
          let inserted = ref 0 in
          List.iter
            (fun row ->
              let box = pg_required row 0 in
              let last_beat = pg_float_required row 1 in
              match Heartbeat.liveness ~last_beat:(Some last_beat) ~now with
              | `Gap -> ()
              | `Alive ->
                let jobs = pg_list_cron_jobs conn ~box () in
                if jobs <> [] then begin
                  let max_heartbeat =
                    List.fold_left
                      (fun acc (j : job_row) ->
                        max acc (float_of_int j.heartbeat_s))
                      0. jobs
                  in
                  let since = last_beat -. max_heartbeat in
                  let beat_rows, _ =
                    Pg_wire.query conn
                      "SELECT extract(epoch from ts)::text FROM cron_heartbeats \
                       WHERE box = $1::text \
                         AND ts >= to_timestamp($2::text::double precision) \
                         AND ts <= to_timestamp($3::text::double precision) \
                       ORDER BY ts"
                      [ Some box; Some (float_param since);
                        Some (float_param now) ]
                  in
                  let beats = List.map (fun r -> pg_float_required r 0) beat_rows in
                  let observed_rows, _ =
                    Pg_wire.query conn
                      "SELECT job, extract(epoch from occurrence)::text \
                       FROM cron_runs WHERE box = $1::text \
                         AND occurrence >= to_timestamp($2::text::double precision)"
                      [ Some box; Some (float_param since) ]
                  in
                  let observed =
                    List.map
                      (fun r -> (pg_required r 0, pg_float_required r 1))
                      observed_rows
                  in
                  let expectations = List.filter_map expectation_of_job jobs in
                  let missing =
                    Heartbeat.missing ~since ~now ~expectations ~observed ~beats
                  in
                  List.iter
                    (fun (job, occurrence) ->
                      let run_id =
                        Printf.sprintf "missing:%s:%.0f" job occurrence
                      in
                      let _, affected =
                        Pg_wire.query conn
                          "INSERT INTO cron_runs \
                           (box, run_id, job, occurrence, started, finished, \
                            exit_code, signal, verdict, failure_class, attempt, \
                            log_tail, log_bytes, evidence) \
                           VALUES ($1::text, $2::text, $3::text, \
                                   to_timestamp($4::text::double precision), \
                                   to_timestamp($4::text::double precision), \
                                   NULL, NULL, NULL, 'missing', NULL, 1, '', \
                                   NULL, '') \
                           ON CONFLICT (box, run_id) DO NOTHING"
                          [ Some box; Some run_id; Some job;
                            Some (float_param occurrence) ]
                      in
                      inserted := !inserted + affected)
                    missing
                end)
            beat_rows;
          !inserted));
    rollup_and_purge =
      (fun ~now ~run_retention_days ~heartbeat_retention_days () ->
        let run_cutoff =
          now -. (float_of_int run_retention_days *. 86400.)
        in
        let heartbeat_cutoff =
          now -. (float_of_int heartbeat_retention_days *. 86400.)
        in
          with_tx (fun conn ->
            (* One fold at a time. The daily loop starts at process start and
               the admin route calls the same backend, so two invocations can
               overlap; the advisory transaction lock makes them serial. *)
            ignore
              (Pg_wire.query conn
                 "SELECT pg_advisory_xact_lock(hashtext('sundial_obs_rollup')::bigint)"
                 []);
            (* Fold exactly the rows this statement deletes: the fold is
               idempotent with respect to the cutoff, so a row is counted
               once however often maintenance runs. *)
            let fold_rows, _ =
              Pg_wire.query conn
                "WITH expired AS ( \
                 DELETE FROM cron_runs \
                 WHERE occurrence < to_timestamp($1::text::double precision) \
                 RETURNING box, job, occurrence, verdict \
                 ), folded AS ( \
                 INSERT INTO cron_rollups (box, job, day, fired, ok, failed, missing) \
                 SELECT box, job, (occurrence AT TIME ZONE 'UTC')::date, \
                        count(*) FILTER (WHERE verdict <> 'missing'), \
                        count(*) FILTER (WHERE verdict = 'ok'), \
                        count(*) FILTER (WHERE verdict IN ('failed', 'timeout')), \
                        count(*) FILTER (WHERE verdict = 'missing') \
                 FROM expired \
                 GROUP BY box, job, (occurrence AT TIME ZONE 'UTC')::date \
                 ON CONFLICT (box, job, day) DO UPDATE SET \
                   fired = cron_rollups.fired + EXCLUDED.fired, \
                   ok = cron_rollups.ok + EXCLUDED.ok, \
                   failed = cron_rollups.failed + EXCLUDED.failed, \
                   missing = cron_rollups.missing + EXCLUDED.missing \
                 RETURNING 1 \
                 ) \
                 SELECT (SELECT count(*) FROM expired)::text, \
                        (SELECT count(*) FROM folded)::text"
                [ Some (float_param run_cutoff) ]
            in
            let folded_runs, deleted_runs =
              match fold_rows with
              | [ row ] ->
                (int_of_string (pg_required row 0), int_of_string (pg_required row 1))
              | _ -> (0, 0)
            in
            let _, deleted_heartbeats =
              Pg_wire.query conn
                "DELETE FROM cron_heartbeats \
                 WHERE ts < to_timestamp($1::text::double precision)"
                [ Some (float_param heartbeat_cutoff) ]
            in
            { folded_runs; deleted_runs; deleted_heartbeats }));
    latest_public_factory =
      (fun () ->
        with_conn (fun conn ->
          let count_rows, _ =
            Pg_wire.query conn
              {sql|SELECT (SELECT count(*) FROM session_summaries)::text, (SELECT count(*) FROM log_events)::text|sql}
              []
          in
          let sessions_stored, log_events_stored =
            match count_rows with
            | [ row ] ->
              (int_of_string (pg_required row 0), int_of_string (pg_required row 1))
            | _ -> (0, 0)
          in
          let snap_rows, _ =
            Pg_wire.query conn
              {sql|SELECT box, to_char(received_at AT TIME ZONE 'UTC', 'YYYY-MM-DD"T"HH24:MI:SS"Z"'), payload::text FROM factory_live_snapshots ORDER BY occurred_at DESC NULLS LAST, received_at DESC LIMIT 1|sql}
              []
          in
          let snap_rows =
            match snap_rows with
            | [] ->
              let fallback_rows, _ =
                Pg_wire.query conn
                  {sql|SELECT box, to_char(received_at AT TIME ZONE 'UTC', 'YYYY-MM-DD"T"HH24:MI:SS"Z"'), payload::text FROM log_events WHERE payload->>'kind' = 'factory-live' ORDER BY occurred_at DESC NULLS LAST, received_at DESC LIMIT 1|sql}
                  []
              in
              fallback_rows
            | rows -> rows
          in
          let archive =
            `Assoc
              [ ("sessions_stored", `Int sessions_stored);
                ("log_events_stored", `Int log_events_stored) ]
          in
          match snap_rows with
          | [ row ] ->
            let box = pg_required row 0 in
            let received_at = pg_required row 1 in
            let payload_json = Yojson.Safe.from_string (pg_required row 2) in
            let snapshot =
              match payload_json with
              | `Assoc fields ->
                (match List.assoc_opt "snapshot" fields with
                 | Some snap -> snap
                 | None -> payload_json)
              | other -> other
            in
            `Assoc
              [ ("ok", `Bool true);
                ("schema", `String "sundial.factory-live/1");
                ("box", `String box);
                ("received_at", `String received_at);
                ("archive", archive);
                ("snapshot", snapshot) ]
          | _ ->
            `Assoc
              [ ("ok", `Bool true);
                ("schema", `String "sundial.factory-live/1");
                ("box", `Null);
                ("received_at", `Null);
                ("archive", archive);
                ("snapshot", `Null) ]));
  }

(* ------------------------------------------------------------------ *)
(* In-memory backend                                                   *)
(* ------------------------------------------------------------------ *)

type memory = {
  clock : unit -> float;
  boxes : (string, unit) Hashtbl.t;
  logs : (string * string, unit) Hashtbl.t;            (* box, event_id *)
  sessions : (string * string, unit) Hashtbl.t;        (* box, session_id *)
  journal : (string * string, unit) Hashtbl.t;         (* box, event_id *)
  runs : (string * string, run_row) Hashtbl.t;         (* box, run_id *)
  jobs : (string * string, job_row) Hashtbl.t;         (* box, job *)
  beats : (string * string, Heartbeat.beat * float) Hashtbl.t; (* key, beat, received *)
  rollups : (string * string * string, rollup) Hashtbl.t;      (* box, job, day *)
}

let make_memory_backend ?(clock = Unix.gettimeofday) () =
  let boxes = Hashtbl.create 8 in
  let logs = Hashtbl.create 32 in
  let sessions = Hashtbl.create 8 in
  let journal = Hashtbl.create 32 in
  let runs = Hashtbl.create 32 in
  let jobs = Hashtbl.create 8 in
  let beats = Hashtbl.create 32 in
  let rollups = Hashtbl.create 8 in
  let latest_factory : (string, string option * float * string * Yojson.Safe.t) Hashtbl.t =
    Hashtbl.create 8
  in
  let beat_key ts =
    Int64.of_float (Float.round (ts *. 1_000_000.)) |> Int64.to_string
  in
  let all_runs () = Hashtbl.fold (fun _ r acc -> r :: acc) runs [] in
  let all_jobs () = Hashtbl.fold (fun _ j acc -> j :: acc) jobs [] in
  let all_beats () = Hashtbl.fold (fun _ b acc -> b :: acc) beats [] in
  let list_runs ?box ?job ?since ?verdict ?limit () =
    let selected =
      List.filter
        (fun (r : run_row) ->
          (match box with Some b -> r.box = b | None -> true)
          && (match job with Some j -> r.job = j | None -> true)
          && (match since with Some s -> r.occurrence >= s | None -> true)
          && (match verdict with Some v -> r.verdict = v | None -> true))
        (all_runs ())
    in
    let sorted =
      List.sort
        (fun a b ->
          let c = Float.compare b.occurrence a.occurrence in
          if c <> 0 then c else String.compare a.run_id b.run_id)
        selected
    in
    let limit = match limit with None -> default_limit | Some l -> clamp_limit l in
    let rec take k = function
      | _ when k = 0 -> []
      | [] -> []
      | x :: rest -> x :: take (k - 1) rest
    in
    take limit sorted
  in
  let list_jobs ?box () =
    List.filter
      (fun (j : job_row) -> match box with Some b -> j.box = b | None -> true)
      (all_jobs ())
    |> List.sort (fun (a : job_row) (b : job_row) ->
           let c = String.compare a.box b.box in
           if c <> 0 then c else String.compare a.job b.job)
  in
  let list_rollups ?box ?job () =
    Hashtbl.fold (fun _ r acc -> r :: acc) rollups []
    |> List.filter (fun (r : rollup) ->
           (match box with Some b -> r.box = b | None -> true)
           && (match job with Some j -> r.job = j | None -> true))
    |> List.sort (fun (a : rollup) (b : rollup) ->
           let c = String.compare b.day a.day in
           if c <> 0 then c
           else
             let c = String.compare a.box b.box in
             if c <> 0 then c else String.compare a.job b.job)
  in
  let last_beats ?box () =
    let table = Hashtbl.create 8 in
    List.iter
      (fun ((b : Heartbeat.beat), received) ->
        match box with
        | Some wanted when wanted <> b.box -> ()
        | _ -> (
          match Hashtbl.find_opt table b.box with
          | Some (old, _) when old.Heartbeat.ts >= b.ts -> ()
          | _ -> Hashtbl.replace table b.box (b, received)))
      (all_beats ());
    Hashtbl.fold (fun _ v acc -> v :: acc) table []
  in
  let latest_run box job =
    all_runs ()
    |> List.filter (fun (r : run_row) -> r.box = box && r.job = job)
    |> List.sort (fun a b ->
           let c = Float.compare b.occurrence a.occurrence in
           if c <> 0 then c else String.compare a.run_id b.run_id)
    |> function [] -> None | r :: _ -> Some r
  in
  let last_ok box job =
    all_runs ()
    |> List.filter (fun (r : run_row) ->
           r.box = box && r.job = job && r.verdict = `Ok)
    |> List.fold_left
         (fun acc (r : run_row) ->
           match acc with Some t when t >= r.occurrence -> acc | _ -> Some r.occurrence)
         None
  in
  let missing_count box job =
    all_runs ()
    |> List.fold_left
         (fun n (r : run_row) ->
           if r.box = box && r.job = job && r.verdict = `Missing then n + 1 else n)
         0
  in
  {
    ping = (fun () -> true);
    apply_schema = (fun () -> ());
    insert_logs =
      (fun box events ->
        Hashtbl.replace boxes box ();
        let inserted = ref 0 in
        List.iter
          (fun (e : Wire.event) ->
            if Hashtbl.mem logs (box, e.event_id) then ()
            else begin
              Hashtbl.add logs (box, e.event_id) ();
              incr inserted;
              (try
                 match Yojson.Safe.from_string e.payload_json with
                 | `Assoc fields
                   when List.assoc_opt "kind" fields = Some (`String "factory-live") ->
                   let snap =
                     match List.assoc_opt "snapshot" fields with
                     | Some sn -> sn
                     | None -> `Assoc fields
                   in
                   let rec_ts =
                     match e.occurred_at with
                     | Some ts -> ts
                     | None -> utc_day (clock ())
                   in
                   let should_replace =
                     match Hashtbl.find_opt latest_factory box with
                     | None -> true
                     | Some (None, _, _, _) -> true
                     | Some (Some old_occ, _, _, _) -> (
                       match e.occurred_at with
                       | None -> true
                       | Some new_occ -> String.compare new_occ old_occ >= 0)
                   in
                   if should_replace then
                     Hashtbl.replace latest_factory box
                       (e.occurred_at, clock (), rec_ts, snap)
                 | _ -> ()
               with _ -> ())
            end)
          events;
        let accepted = List.length events in
        { accepted; inserted = !inserted; duplicates = accepted - !inserted });
    upsert_sessions =
      (fun box sessions_list ->
        Hashtbl.replace boxes box ();
        let events_total = ref 0 and inserted = ref 0 in
        List.iter
          (fun (s : Wire.session) ->
            Hashtbl.replace sessions (box, s.session_id) ();
            List.iter
              (fun (e : Wire.event) ->
                incr events_total;
                if Hashtbl.mem journal (box, e.event_id) then ()
                else begin
                  Hashtbl.add journal (box, e.event_id) ();
                  incr inserted
                end)
              s.events)
          sessions_list;
        { sessions = List.length sessions_list;
          summaries_upserted = List.length sessions_list;
          events = !events_total; events_inserted = !inserted;
          events_duplicate = !events_total - !inserted });
    upsert_cron_runs =
      (fun box runs_list ->
        List.iter
          (fun (r : Wire.cron_run) ->
            let row =
              { box; run_id = r.run_id; job = r.job; occurrence = r.occurrence;
                started = r.started; finished = r.finished;
                exit_code = r.exit_code; signal = r.signal;
                verdict = verdict_of_wire r.verdict;
                failure_class = r.failure_class; attempt = r.attempt;
                log_tail = r.log_tail; log_bytes = r.log_bytes;
                evidence = r.evidence; received_at = clock () }
            in
            Hashtbl.replace runs (box, r.run_id) row)
          runs_list;
        List.length runs_list);
    replace_cron_jobs =
      (fun box jobs_list ->
        let stale = ref [] in
        Hashtbl.iter
          (fun key (j : job_row) -> if j.box = box then stale := key :: !stale)
          jobs;
        List.iter (fun key -> Hashtbl.remove jobs key) !stale;
        List.iter
          (fun (j : Wire.cron_job) ->
            let row =
              { box; job = j.job; schedule = j.schedule; tz = j.tz;
                heartbeat_s = j.heartbeat_s; timeout_s = j.timeout_s;
                tags = j.tags; seen_at = clock () }
            in
            Hashtbl.replace jobs (box, j.job) row)
          jobs_list;
        List.length jobs_list);
    insert_cron_heartbeat =
      (fun (b : Heartbeat.beat) ->
        let key = (b.box, beat_key b.ts) in
        if not (Hashtbl.mem beats key) then
          Hashtbl.add beats key (b, clock ()));
    list_cron_runs = list_runs;
    list_cron_jobs = list_jobs;
    list_cron_rollups = list_rollups;
    cron_summary =
      (fun ?box ~now () ->
        let jobs = list_jobs ?box () in
        let beats = last_beats ?box () in
        let boxes = ref [] in
        let note b = if not (List.mem b !boxes) then boxes := b :: !boxes in
        List.iter (fun (j : job_row) -> note j.box) jobs;
        List.iter (fun ((b : Heartbeat.beat), _) -> note b.box) beats;
        let boxes = List.sort String.compare (List.rev !boxes) in
        List.map
          (fun box ->
            let last = List.find_opt (fun ((b : Heartbeat.beat), _) -> b.box = box) beats in
            let last_beat = Option.map (fun ((b : Heartbeat.beat), _) -> b.ts) last in
            let live = Heartbeat.liveness ~last_beat ~now = `Alive in
            let box_jobs = List.filter (fun (j : job_row) -> j.box = box) jobs in
            { box; live; last_beat;
              jobs_loaded =
                Option.map (fun ((b : Heartbeat.beat), _) -> b.jobs_loaded) last;
              pending_outbox =
                Option.map (fun ((b : Heartbeat.beat), _) -> b.pending_outbox) last;
              in_flight =
                Option.map (fun ((b : Heartbeat.beat), _) -> b.in_flight) last;
              jobs =
                List.map
                  (fun (j : job_row) ->
                    { job = j.job; schedule = j.schedule; tz = j.tz;
                      heartbeat_s = j.heartbeat_s; timeout_s = j.timeout_s;
                      tags = j.tags; last_run = latest_run box j.job;
                      last_ok = last_ok box j.job;
                      missing = missing_count box j.job })
                  box_jobs })
          boxes);
    sweep_missing =
      (fun ~now () ->
        let inserted = ref 0 in
        let live_boxes =
          last_beats ()
          |> List.filter (fun ((b : Heartbeat.beat), _) ->
                 Heartbeat.liveness ~last_beat:(Some b.ts) ~now = `Alive)
        in
        List.iter
          (fun ((b : Heartbeat.beat), _) ->
            let jobs = list_jobs ~box:b.box () in
            if jobs <> [] then begin
              let max_heartbeat =
                List.fold_left
                  (fun acc (j : job_row) -> max acc (float_of_int j.heartbeat_s))
                  0. jobs
              in
              let since = b.ts -. max_heartbeat in
              let beats =
                all_beats ()
                |> List.filter_map (fun ((x : Heartbeat.beat), _) ->
                       if x.box = b.box && x.ts >= since && x.ts <= now then Some x.ts
                       else None)
                |> List.sort Float.compare
              in
              let observed =
                all_runs ()
                |> List.filter_map (fun (r : run_row) ->
                       if r.box = b.box && r.occurrence >= since then
                         Some (r.job, r.occurrence)
                       else None)
              in
              let expectations = List.filter_map expectation_of_job jobs in
              let missing =
                Heartbeat.missing ~since ~now ~expectations ~observed ~beats
              in
              List.iter
                (fun (job, occurrence) ->
                  let run_id = Printf.sprintf "missing:%s:%.0f" job occurrence in
                  if Hashtbl.mem runs (b.box, run_id) then ()
                  else begin
                    Hashtbl.add runs (b.box, run_id)
                      { box = b.box; run_id; job; occurrence;
                        started = occurrence; finished = None;
                        exit_code = None; signal = None; verdict = `Missing;
                        failure_class = None; attempt = 1; log_tail = "";
                        log_bytes = None; evidence = ""; received_at = clock () };
                    incr inserted
                  end)
                missing
            end)
          live_boxes;
        !inserted);
    rollup_and_purge =
      (fun ~now ~run_retention_days ~heartbeat_retention_days () ->
        let run_cutoff = now -. (float_of_int run_retention_days *. 86400.) in
        let heartbeat_cutoff =
          now -. (float_of_int heartbeat_retention_days *. 86400.)
        in
        let expired =
          Hashtbl.fold
            (fun key (r : run_row) acc ->
              if r.occurrence < run_cutoff then (key, r) :: acc else acc)
            runs []
        in
        List.iter
          (fun (_, (r : run_row)) ->
            let day = utc_day r.occurrence in
            let key = (r.box, r.job, day) in
            let fired = if r.verdict = `Missing then 0 else 1 in
            let ok = if r.verdict = `Ok then 1 else 0 in
            let failed =
              match r.verdict with `Failed | `Timeout -> 1 | _ -> 0
            in
            let missing = if r.verdict = `Missing then 1 else 0 in
            let existing =
              match Hashtbl.find_opt rollups key with
              | Some x -> x
              | None ->
                { box = r.box; job = r.job; day; fired = 0; ok = 0;
                  failed = 0; missing = 0 }
            in
            Hashtbl.replace rollups key
              { existing with fired = existing.fired + fired;
                              ok = existing.ok + ok;
                              failed = existing.failed + failed;
                              missing = existing.missing + missing })
          expired;
        List.iter (fun (key, _) -> Hashtbl.remove runs key) expired;
        let expired_beats =
          Hashtbl.fold
            (fun key ((b : Heartbeat.beat), _) acc ->
              if b.ts < heartbeat_cutoff then key :: acc else acc)
            beats []
        in
        List.iter (Hashtbl.remove beats) expired_beats;
        { folded_runs = List.length expired;
          deleted_runs = List.length expired;
          deleted_heartbeats = List.length expired_beats });
    latest_public_factory =
      (fun () ->
        let archive =
          `Assoc
            [ ("sessions_stored", `Int (Hashtbl.length sessions));
              ("log_events_stored", `Int (Hashtbl.length logs)) ]
        in
        let best =
          Hashtbl.fold
            (fun box (occ, rec_float, rec_ts, snap) acc ->
              match acc with
              | None -> Some (box, occ, rec_float, rec_ts, snap)
              | Some (_, best_occ, best_float, _, _) ->
                let cmp =
                  match (occ, best_occ) with
                  | Some a, Some b -> String.compare a b
                  | Some _, None -> 1
                  | None, Some _ -> -1
                  | None, None -> 0
                in
                let newer =
                  if cmp <> 0 then cmp > 0
                  else Float.compare rec_float best_float >= 0
                in
                if newer then Some (box, occ, rec_float, rec_ts, snap) else acc)
            latest_factory None
        in
        match best with
        | Some (box, _, _, received_at, snapshot) ->
          `Assoc
            [ ("ok", `Bool true);
              ("schema", `String "sundial.factory-live/1");
              ("box", `String box);
              ("received_at", `String received_at);
              ("archive", archive);
              ("snapshot", snapshot) ]
        | None ->
          `Assoc
            [ ("ok", `Bool true);
              ("schema", `String "sundial.factory-live/1");
              ("box", `Null);
              ("received_at", `Null);
              ("archive", archive);
              ("snapshot", `Null) ]);
  }
