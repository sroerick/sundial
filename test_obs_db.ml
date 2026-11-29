(* Memory-backend tests for Obs_db: idempotent upserts, per-box confinement,
   the summary shape, absence synthesis only inside live heartbeat windows,
   and rollup/purge with strict retention boundaries.

   The live PostgreSQL pass is opt-in through SUNDIAL_OBS_DB_PG_URL and never
   runs in the hermetic suite. The URL is only read from the environment; it is
   never printed. *)

let base = 9_999_600.

let make_run ?(run_id = "r1") ?(job = "j") ?(occurrence = base) ?started
    ?finished ?exit_code ?signal ?(verdict : Wire.cron_verdict = `Ok)
    ?failure_class ?(attempt = 1) ?(log_tail = "") ?log_bytes
    ?(evidence = "") () =
  let started = match started with Some s -> s | None -> occurrence in
  { Wire.run_id; job; occurrence; started; finished; exit_code; signal;
    verdict; failure_class; attempt; log_tail; log_bytes; evidence }

let make_job ?(job = "j") ?(schedule = "*/5 * * * *") ?(tz = "UTC")
    ?(heartbeat_s = 300) ?(timeout_s = 60) ?(tags = []) () =
  { Wire.job; schedule; tz; heartbeat_s; timeout_s; tags }

let make_beat ?(box = "box") ?(ts = base -. 30.) ?(uptime_s = 100.)
    ?(jobs_loaded = 1) ?(pending_outbox = 0) ?(in_flight = 0) () =
  { Heartbeat.box; ts; uptime_s; jobs_loaded; pending_outbox; in_flight }

let check_int name expected actual = Alcotest.(check int) name expected actual
let check_bool name expected actual = Alcotest.(check bool) name expected actual
let check_string name expected actual = Alcotest.(check string) name expected actual

let check_float name expected actual =
  Alcotest.(check (float 1e-6)) name expected actual

let check_opt_float name expected actual =
  Alcotest.(check (option (float 1e-6))) name expected actual

let check_strings name expected actual =
  Alcotest.(check (list string)) name expected actual

let run_ids rows =
  List.map (fun (r : Obs_db.run_row) -> r.run_id) rows |> List.sort String.compare

(* ------------------------------------------------------------------ *)
(* Idempotent upserts and snapshot replacement                         *)
(* ------------------------------------------------------------------ *)

let idempotent_upsert () =
  let time = ref 100. in
  let b = Obs_db.make_memory_backend ~clock:(fun () -> !time) () in
  let box = "box-a" in
  ignore
    (b.Obs_db.upsert_cron_runs box
       [ make_run ~run_id:"r1" ~job:"nightly" ~exit_code:0 () ]);
  let rows = b.list_cron_runs ~box () in
  check_int "one row after first upsert" 1 (List.length rows);
  (match rows with
   | [ r ] ->
     check_float "first received_at" 100. r.received_at;
     check_string "first verdict" "ok" (Obs_db.verdict_to_string r.verdict)
   | _ -> Alcotest.fail "expected exactly one run row");
  time := 200.;
  ignore
    (b.upsert_cron_runs box
       [ make_run ~run_id:"r1" ~job:"nightly" ~exit_code:1
            ~finished:(base +. 5.) ~verdict:`Failed () ]);
  let rows = b.list_cron_runs ~box () in
  check_int "upsert does not add a row" 1 (List.length rows);
  (match rows with
   | [ r ] ->
     check_string "verdict replaced" "failed"
       (Obs_db.verdict_to_string r.verdict);
     check_int "exit code replaced" 1 (Option.get r.exit_code);
     check_float "received_at refreshed" 200. r.received_at
   | _ -> Alcotest.fail "expected exactly one run row");
  ignore (b.replace_cron_jobs box [ make_job ~job:"a" (); make_job ~job:"b" () ]);
  check_strings "first snapshot" [ "a"; "b" ]
    (List.map (fun (j : Obs_db.job_row) -> j.job) (b.list_cron_jobs ~box ()));
  ignore (b.replace_cron_jobs box [ make_job ~job:"b" (); make_job ~job:"c" () ]);
  check_strings "snapshot replacement drops stale jobs" [ "b"; "c" ]
    (List.map (fun (j : Obs_db.job_row) -> j.job) (b.list_cron_jobs ~box ()));
  (* A duplicate heartbeat is idempotent; the last beat stays single. *)
  b.insert_cron_heartbeat (make_beat ~box ~ts:(base -. 30.) ());
  b.insert_cron_heartbeat (make_beat ~box ~ts:(base -. 30.) ());
  match b.cron_summary ~box ~now:base () with
  | [ s ] -> check_opt_float "duplicate beat collapses" (Some (base -. 30.)) s.last_beat
  | other -> Alcotest.failf "expected one summary, got %d" (List.length other)

(* ------------------------------------------------------------------ *)
(* Per-box confinement and the summary shape                           *)
(* ------------------------------------------------------------------ *)

let per_box_confinement () =
  let b = Obs_db.make_memory_backend () in
  ignore (b.upsert_cron_runs "box-a" [ make_run ~run_id:"a1" ~job:"ja" () ]);
  ignore
    (b.upsert_cron_runs "box-b"
       [ make_run ~run_id:"b1" ~job:"jb" ~occurrence:(base +. 10.) () ]);
  ignore
    (b.replace_cron_jobs "box-a" [ make_job ~job:"ja" ~tags:[ "x" ] () ]);
  ignore (b.replace_cron_jobs "box-b" [ make_job ~job:"jb" () ]);
  b.insert_cron_heartbeat (make_beat ~box:"box-a" ~ts:(base -. 30.) ());
  b.insert_cron_heartbeat
    (make_beat ~box:"box-b" ~ts:(base -. 120.) ~jobs_loaded:4 ());
  let a_runs = b.list_cron_runs ~box:"box-a" () in
  check_int "runs confined to the requested box" 1 (List.length a_runs);
  (match a_runs with
   | [ r ] -> check_string "confined run box" "box-a" r.box
   | _ -> Alcotest.fail "expected one box-a run");
  check_strings "confined jobs" [ "jb" ]
    (List.map (fun (j : Obs_db.job_row) -> j.job) (b.list_cron_jobs ~box:"box-b" ()));
  match b.cron_summary ~box:"box-a" ~now:base () with
  | [ s ] ->
    check_string "summary box" "box-a" s.box;
    check_bool "summary live" true s.live;
    check_bool "summary excludes the other box" true
      (List.for_all (fun (j : Obs_db.job_summary) -> j.job = "ja") s.jobs)
  | other -> Alcotest.failf "expected one box summary, got %d" (List.length other)

let summary_shape () =
  let b = Obs_db.make_memory_backend () in
  let box = "shape" in
  ignore
    (b.replace_cron_jobs box
       [ make_job ~job:"j" ~heartbeat_s:300 ~timeout_s:60 ~tags:[ "a"; "b" ] () ]);
  b.insert_cron_heartbeat
    (make_beat ~box ~ts:(base -. 30.) ~uptime_s:12.5 ~jobs_loaded:3
       ~pending_outbox:2 ~in_flight:1 ());
  ignore
    (b.upsert_cron_runs box
       [ make_run ~run_id:"ok" ~job:"j" ~occurrence:(base -. 300.) ~exit_code:0 ();
         make_run ~run_id:"bad" ~job:"j" ~occurrence:(base -. 600.)
           ~verdict:`Failed () ]);
  match b.cron_summary ~box ~now:base () with
  | [ s ] ->
    check_bool "shape live" true s.live;
    check_opt_float "shape last beat" (Some (base -. 30.)) s.last_beat;
    check_int "shape jobs_loaded" 3 (Option.get s.jobs_loaded);
    check_int "shape pending_outbox" 2 (Option.get s.pending_outbox);
    check_int "shape in_flight" 1 (Option.get s.in_flight);
    check_int "shape one job" 1 (List.length s.jobs);
    (match s.jobs with
     | [ j ] ->
       check_string "shape schedule" "*/5 * * * *" j.schedule;
       check_string "shape tz" "UTC" j.tz;
       check_int "shape heartbeat" 300 j.heartbeat_s;
       check_strings "shape tags" [ "a"; "b" ] j.tags;
       check_float "shape last run" (base -. 300.)
         (Option.get j.last_run).occurrence;
       check_opt_float "shape last ok" (Some (base -. 300.)) j.last_ok;
       check_int "shape missing" 0 j.missing
     | _ -> Alcotest.fail "expected one job summary")
  | other -> Alcotest.failf "expected one summary, got %d" (List.length other)

(* Several jobs at once: the summary facets (latest run, last ok, absences)
   are computed per job but must not depend on the order or number of jobs. *)
let summary_several_jobs () =
  let b = Obs_db.make_memory_backend () in
  let box = "multi" in
  ignore
    (b.replace_cron_jobs box
       [ make_job ~job:"recent-ok" (); make_job ~job:"failing" ();
         make_job ~job:"no-run" () ]);
  b.insert_cron_heartbeat (make_beat ~box ~ts:(base -. 30.) ());
  ignore
    (b.upsert_cron_runs box
       [ make_run ~run_id:"ok-1" ~job:"recent-ok" ~occurrence:(base -. 120.) ();
         make_run ~run_id:"ok-2" ~job:"recent-ok" ~occurrence:(base -. 900.)
           ~verdict:`Failed ();
         make_run ~run_id:"bad-1" ~job:"failing" ~occurrence:(base -. 60.)
           ~verdict:`Failed () ]);
  match b.cron_summary ~box ~now:base () with
  | [ s ] ->
    check_strings "job snapshot order" [ "failing"; "no-run"; "recent-ok" ]
      (List.map (fun (j : Obs_db.job_summary) -> j.job) s.jobs);
    let find job =
      match List.find_opt (fun (j : Obs_db.job_summary) -> j.job = job) s.jobs with
      | Some j -> j
      | None -> Alcotest.failf "missing job summary %s" job
    in
    let recent = find "recent-ok" in
    check_float "last run is the newest occurrence" (base -. 120.)
      (Option.get recent.last_run).Obs_db.occurrence;
    check_opt_float "last ok is the newest ok run" (Some (base -. 120.))
      recent.last_ok;
    check_int "recent ok has no absences" 0 recent.missing;
    let failing = find "failing" in
    check_string "failing last run verdict" "failed"
      (Obs_db.verdict_to_string (Option.get failing.last_run).verdict);
    check_opt_float "a failing job has no ok run" None failing.last_ok;
    check_int "failing job has no absences" 0 failing.missing;
    let none = find "no-run" in
    check_bool "job without runs has no last run" true (none.last_run = None);
    check_opt_float "job without runs has no last ok" None none.last_ok;
    check_int "job without runs has no absences" 0 none.missing
  | other -> Alcotest.failf "expected one summary, got %d" (List.length other)

(* ------------------------------------------------------------------ *)
(* Absence synthesis: only inside live heartbeat windows               *)
(* ------------------------------------------------------------------ *)

let sweep_live_only () =
  let b = Obs_db.make_memory_backend () in
  let now = 1_000_200. in
  let jobs =
    [ make_job ~job:"narrow" ~heartbeat_s:300 ();
      make_job ~job:"wide" ~heartbeat_s:3600 () ]
  in
  ignore (b.replace_cron_jobs "live" jobs);
  ignore (b.replace_cron_jobs "dead" jobs);
  (* The live box beat 30s ago and once 1000s ago; the dead box only then. *)
  b.insert_cron_heartbeat (make_beat ~box:"live" ~ts:(now -. 30.) ());
  b.insert_cron_heartbeat (make_beat ~box:"live" ~ts:(now -. 1000.) ());
  b.insert_cron_heartbeat (make_beat ~box:"dead" ~ts:(now -. 1000.) ());
  let inserted = b.sweep_missing ~now () in
  check_int "three synthesized absences" 3 inserted;
  check_strings "only covered occurrences"
    [ "missing:narrow:999000"; "missing:narrow:999900";
      "missing:wide:996600" ]
    (run_ids (b.list_cron_runs ~box:"live" ()));
  check_bool "uncovered occurrence is not synthesized" true
    (not
       (List.mem "missing:narrow:999300"
          (run_ids (b.list_cron_runs ~box:"live" ()))));
  check_int "a dead box gets no missing rows" 0
    (List.length (b.list_cron_runs ~box:"dead" ()));
  check_int "second sweep is idempotent" 0 (b.sweep_missing ~now ());
  check_int "no rows added by the second sweep" 3
    (List.length (b.list_cron_runs ~box:"live" ()))

(* ------------------------------------------------------------------ *)
(* Rollup then purge, with strict retention boundaries                 *)
(* ------------------------------------------------------------------ *)

let rollup_then_purge () =
  let b = Obs_db.make_memory_backend () in
  let now = 9_999_600. in
  let cutoff = now -. 86400. in            (* 9_913_200 *)
  let box = "rb" in
  ignore
    (b.replace_cron_jobs box
       [ make_job ~job:"mj" ~schedule:"*/5 * * * *" ~heartbeat_s:300 () ]);
  (* One live-window absence well before the retention cutoff. *)
  b.insert_cron_heartbeat (make_beat ~box ~ts:9_909_570. ());
  check_int "one absence synthesized" 1 (b.sweep_missing ~now:9_909_600. ());
  check_strings "absence run id" [ "missing:mj:9909300" ]
    (run_ids (b.list_cron_runs ~box ~verdict:`Missing ()));
  (* Boundary and near-boundary heartbeats, added after the sweep. *)
  b.insert_cron_heartbeat (make_beat ~box ~ts:9_913_199. ());
  b.insert_cron_heartbeat (make_beat ~box ~ts:9_913_200. ());
  ignore
    (b.upsert_cron_runs box
       [ make_run ~run_id:"ok-old" ~job:"j" ~occurrence:9_913_100. ~exit_code:0 ();
         make_run ~run_id:"failed-old" ~job:"j" ~occurrence:9_913_000.
           ~verdict:`Failed ();
         make_run ~run_id:"timeout-old" ~job:"j" ~occurrence:9_912_900.
           ~verdict:`Timeout ();
         make_run ~run_id:"boundary" ~job:"j" ~occurrence:cutoff ~exit_code:0 ();
         make_run ~run_id:"newer" ~job:"j" ~occurrence:(cutoff +. 100.)
           ~exit_code:0 () ]);
  let counts =
    b.rollup_and_purge ~now ~run_retention_days:1 ~heartbeat_retention_days:1 ()
  in
  check_int "four runs folded" 4 counts.folded_runs;
  check_int "four runs deleted" 4 counts.deleted_runs;
  check_int "two heartbeats purged" 2 counts.deleted_heartbeats;
  check_strings "exact-cutoff run is retained" [ "boundary"; "newer" ]
    (run_ids (b.list_cron_runs ~box ()));
  let rollups = b.list_cron_rollups ~box () in
  let sum f = List.fold_left (fun n (r : Obs_db.rollup) -> n + f r) 0 rollups in
  check_int "rollup fired" 3 (sum (fun r -> r.fired));
  check_int "rollup ok" 1 (sum (fun r -> r.ok));
  check_int "rollup failed includes timeout" 2 (sum (fun r -> r.failed));
  check_int "rollup missing" 1 (sum (fun r -> r.missing));
  check_bool "every rollup day is a UTC day of its occurrences" true
    (List.for_all
       (fun (r : Obs_db.rollup) ->
         r.day = Obs_db.utc_day 9_909_300.
         || r.day = Obs_db.utc_day 9_913_100.
         || r.day = Obs_db.utc_day 9_913_000.
         || r.day = Obs_db.utc_day 9_912_900.)
       rollups);
  match b.cron_summary ~box ~now () with
  | [ s ] -> check_opt_float "boundary heartbeat retained" (Some cutoff) s.last_beat
  | other -> Alcotest.failf "expected one summary, got %d" (List.length other)

(* Two consecutive rollups must not fold the same rows twice. *)
let rollup_twice () =
  let b = Obs_db.make_memory_backend () in
  let now = 9_999_600. in
  let box = "twice" in
  ignore
    (b.upsert_cron_runs box
       [ make_run ~run_id:"old-ok" ~job:"j" ~occurrence:(now -. 172_800.) ();
         make_run ~run_id:"old-bad" ~job:"j" ~occurrence:(now -. 172_700.)
           ~verdict:`Failed ();
         make_run ~run_id:"fresh" ~job:"j" ~occurrence:(now -. 60.) () ]);
  b.insert_cron_heartbeat (make_beat ~box ~ts:(now -. 172_000.) ());
  let rollup () =
    b.rollup_and_purge ~now ~run_retention_days:1 ~heartbeat_retention_days:1 ()
  in
  let first = rollup () in
  let second = rollup () in
  check_int "first fold covers the expired runs" 2 first.folded_runs;
  check_int "first fold deletes them" 2 first.deleted_runs;
  check_int "first purge removes the old heartbeat" 1 first.deleted_heartbeats;
  check_int "second fold has nothing to add" 0 second.folded_runs;
  check_int "second purge deletes nothing" 0 second.deleted_runs;
  check_int "second heartbeat purge deletes nothing" 0
    second.deleted_heartbeats;
  let rollups = b.list_cron_rollups ~box () in
  let sum f =
    List.fold_left (fun n (r : Obs_db.rollup) -> n + f r) 0 rollups
  in
  check_int "rollup fired unchanged" 2 (sum (fun r -> r.fired));
  check_int "rollup ok unchanged" 1 (sum (fun r -> r.ok));
  check_int "rollup failed unchanged" 1 (sum (fun r -> r.failed));
  check_int "rollup missing unchanged" 0 (sum (fun r -> r.missing))

(* ------------------------------------------------------------------ *)
(* Optional live PostgreSQL pass                                       *)
(* ------------------------------------------------------------------ *)

let live_pg () =
  match Sys.getenv_opt "SUNDIAL_OBS_DB_PG_URL" with
  | None -> ()                          (* hermetic suite: skip *)
  | Some url ->
    Eio_main.run @@ fun env ->
    Eio.Switch.run @@ fun sw ->
    match Pg_wire.parse_url url with
    | Error msg -> Alcotest.fail ("SUNDIAL_OBS_DB_PG_URL is not a database url: " ^ msg)
    | Ok params ->
      let pool = Pg_wire.create_pool ~env ~sw params in
      let b = Obs_db.make_pg_backend pool in
      let box =
        Printf.sprintf "probe-%d-%.0f" (Unix.getpid ())
          (Unix.gettimeofday () *. 1000.)
      in
      let cleanup () =
        List.iter
          (fun sql ->
            try ignore (Pg_wire.with_conn pool (fun conn -> Pg_wire.query conn sql [ Some box ]))
            with _ -> ())
          [ "DELETE FROM cron_runs WHERE box = $1::text";
            "DELETE FROM cron_heartbeats WHERE box = $1::text";
            "DELETE FROM cron_jobs WHERE box = $1::text";
            "DELETE FROM cron_rollups WHERE box = $1::text" ]
      in
      Fun.protect ~finally:cleanup @@ fun () ->
      (* Idempotent DDL. *)
      b.apply_schema ();
      b.apply_schema ();
      check_bool "live ping" true (b.ping ());
      (* Idempotent run upsert. *)
      ignore
        (b.upsert_cron_runs box
           [ make_run ~run_id:"live-1" ~job:"lj" ~occurrence:base ~exit_code:0 () ]);
      (match b.list_cron_runs ~box ~job:"lj" () with
       | [ r ] -> check_string "live first verdict" "ok"
                    (Obs_db.verdict_to_string r.verdict)
       | other -> Alcotest.failf "live: expected one run, got %d" (List.length other));
      ignore
        (b.upsert_cron_runs box
           [ make_run ~run_id:"live-1" ~job:"lj" ~occurrence:base ~exit_code:2
               ~verdict:`Failed () ]);
      (match b.list_cron_runs ~box ~job:"lj" () with
       | [ r ] ->
         check_string "live verdict replaced" "failed"
           (Obs_db.verdict_to_string r.verdict);
         check_int "live exit code replaced" 2 (Option.get r.exit_code)
       | other -> Alcotest.failf "live: expected one run, got %d" (List.length other));
      (* Snapshot replacement. *)
      ignore (b.replace_cron_jobs box [ make_job ~job:"mj" () ]);
      ignore (b.replace_cron_jobs box [ make_job ~job:"mj" () ]);
      check_int "live job snapshot" 1 (List.length (b.list_cron_jobs ~box ()));
      (* Absence synthesis inside one live window. *)
      b.insert_cron_heartbeat (make_beat ~box ~ts:9_909_570. ());
      ignore (b.sweep_missing ~now:9_909_600. ());
      check_strings "live missing run" [ "missing:mj:9909300" ]
        (run_ids (b.list_cron_runs ~box ~verdict:`Missing ()));
      (* Retention boundaries and rollup. *)
      b.insert_cron_heartbeat (make_beat ~box ~ts:9_913_199. ());
      b.insert_cron_heartbeat (make_beat ~box ~ts:9_913_200. ());
      ignore
        (b.upsert_cron_runs box
           [ make_run ~run_id:"ok-old" ~job:"j" ~occurrence:9_913_100. ~exit_code:0 ();
             make_run ~run_id:"failed-old" ~job:"j" ~occurrence:9_913_000.
               ~verdict:`Failed ();
             make_run ~run_id:"timeout-old" ~job:"j" ~occurrence:9_912_900.
               ~verdict:`Timeout ();
             make_run ~run_id:"boundary" ~job:"j" ~occurrence:9_913_200.
               ~exit_code:0 ();
             make_run ~run_id:"newer" ~job:"j" ~occurrence:9_913_300.
               ~exit_code:0 () ]);
      ignore
        (b.rollup_and_purge ~now:9_999_600. ~run_retention_days:1
           ~heartbeat_retention_days:1 ());
      check_strings "live retention boundary"
        [ "boundary"; "live-1"; "newer" ]
        (run_ids (b.list_cron_runs ~box ()));
      let rollups = b.list_cron_rollups ~box () in
      let sum f = List.fold_left (fun n (r : Obs_db.rollup) -> n + f r) 0 rollups in
      check_int "live rollup fired" 3 (sum (fun r -> r.fired));
      check_int "live rollup ok" 1 (sum (fun r -> r.ok));
      check_int "live rollup failed" 2 (sum (fun r -> r.failed));
        check_int "live rollup missing" 1 (sum (fun r -> r.missing));
        (* A second maintenance pass folds and deletes nothing. *)
        let second =
          b.rollup_and_purge ~now:9_999_600. ~run_retention_days:1
            ~heartbeat_retention_days:1 ()
        in
        check_int "live second fold folds nothing" 0 second.folded_runs;
        check_int "live second fold deletes nothing" 0 second.deleted_runs;
        let rollups = b.list_cron_rollups ~box () in
        let sum f =
          List.fold_left (fun n (r : Obs_db.rollup) -> n + f r) 0 rollups
        in
        check_int "live rollup fired after second pass" 3
          (sum (fun r -> r.fired));
        check_int "live rollup ok after second pass" 1 (sum (fun r -> r.ok));
        check_int "live rollup failed after second pass" 2
          (sum (fun r -> r.failed));
        check_int "live rollup missing after second pass" 1
          (sum (fun r -> r.missing));
      (match b.cron_summary ~box ~now:9_999_600. () with
       | [ s ] -> check_opt_float "live boundary heartbeat retained"
                    (Some 9_913_200.) s.last_beat
        | other -> Alcotest.failf "live: expected one summary, got %d" (List.length other));
        (* Several jobs at once: the summary facets are set-based. *)
        ignore
          (b.replace_cron_jobs box
             [ make_job ~job:"recent-ok" (); make_job ~job:"failing" ();
               make_job ~job:"no-run" () ]);
        ignore
          (b.upsert_cron_runs box
             [ make_run ~run_id:"multi-ok" ~job:"recent-ok"
                 ~occurrence:(base -. 120.) ();
               make_run ~run_id:"multi-newer-failed" ~job:"recent-ok"
                 ~occurrence:(base -. 60.) ~verdict:`Failed ();
               make_run ~run_id:"multi-bad" ~job:"failing"
                 ~occurrence:(base -. 90.) ~verdict:`Failed () ]);
        (match b.cron_summary ~box ~now:base () with
         | [ s ] ->
           check_strings "live summary job order"
             [ "failing"; "no-run"; "recent-ok" ]
             (List.map (fun (j : Obs_db.job_summary) -> j.job) s.jobs);
           let find job =
             match
               List.find_opt (fun (j : Obs_db.job_summary) -> j.job = job) s.jobs
             with
             | Some j -> j
             | None -> Alcotest.failf "live: missing job summary %s" job
           in
           let recent = find "recent-ok" in
           check_float "live summary latest run" (base -. 60.)
             (Option.get recent.last_run).Obs_db.occurrence;
           check_opt_float "live summary last ok" (Some (base -. 120.))
             recent.last_ok;
           check_int "live summary absences" 0 recent.missing;
           let failing = find "failing" in
           check_string "live summary failing verdict" "failed"
             (Obs_db.verdict_to_string (Option.get failing.last_run).verdict);
           check_opt_float "live summary failing has no ok" None failing.last_ok;
           let none = find "no-run" in
           check_bool "live summary job without runs" true (none.last_run = None)
         | other ->
           Alcotest.failf "live: expected one summary, got %d"
             (List.length other))

(* ------------------------------------------------------------------ *)

let () =
  Alcotest.run "obs_db"
    [ "upsert", [ Alcotest.test_case "idempotent upsert" `Quick idempotent_upsert ];
      "reads",
      [ Alcotest.test_case "per-box confinement" `Quick per_box_confinement;
        Alcotest.test_case "summary shape" `Quick summary_shape;
        Alcotest.test_case "summary several jobs" `Quick summary_several_jobs ];
      "absence", [ Alcotest.test_case "live windows only" `Quick sweep_live_only ];
      "retention",
      [ Alcotest.test_case "rollup then purge" `Quick rollup_then_purge;
        Alcotest.test_case "rollup twice" `Quick rollup_twice ];
      "postgres", [ Alcotest.test_case "live pass (opt-in)" `Quick live_pg ] ]
