(* Unit test for the Wire contract: strict JSON, timestamp forms, the
   observability/ingest.py limits and aliases, and the shared cron codecs. *)

let failures = ref 0
let checks = ref 0

let check name cond =
  incr checks;
  if not cond then begin
    incr failures;
    Printf.printf "FAIL %s\n" name
  end

let has_sub hay needle =
  let nl = String.length needle and hl = String.length hay in
  let rec go i = i + nl <= hl && (String.sub hay i nl = needle || go (i + 1)) in
  nl = 0 || go 0

let raises_validation f =
  match f () with
  | exception Wire.Validation_error m -> Some m
  | _ -> None

let rejected name f =
  match raises_validation f with
  | Some _ -> ()
  | None -> check name false

let rejected_with name needle f =
  match raises_validation f with
  | Some m when has_sub m needle -> ()
  | Some m -> check (Printf.sprintf "%s (unexpected message: %s)" name m) false
  | None -> check name false

let parse = Wire.parse_json_strict

let expect_timestamp name input expected =
  match Wire.normalize_timestamp input with
  | Some got -> check (Printf.sprintf "%s (got %s)" name got) (got = expected)
  | None -> check name false

(* ------------------------------------------------------------------ *)
(* Strict JSON                                                         *)
(* ------------------------------------------------------------------ *)

let () =
  rejected_with "duplicate object key is rejected" "duplicate JSON object keys"
      (fun () -> parse {|{"a":1,"a":2}|});
  rejected_with "nested duplicate object key is rejected" "duplicate JSON object keys"
      (fun () -> parse {|{"a":{"b":1,"b":2}}|});
  rejected_with "NaN is rejected" "non-finite JSON numbers" (fun () ->
        parse {|{"n":NaN}|});
  rejected_with "Infinity is rejected" "non-finite JSON numbers" (fun () ->
        parse {|{"n":Infinity}|});
  rejected_with "-Infinity is rejected" "non-finite JSON numbers" (fun () ->
        parse {|{"n":-Infinity}|});
  rejected_with "malformed JSON is rejected" "body must be valid JSON" (fun () ->
      parse "not json");
  check "ordinary JSON passes"
      (parse {|{"a":[1,true,null,"x"],"b":{"c":1.5}}|} <> `Null)

(* ------------------------------------------------------------------ *)
(* Timestamps: every accepted form                                     *)
(* ------------------------------------------------------------------ *)

let () =
  expect_timestamp "unix integer seconds" (`Int 1700000000)
    "2023-11-14T22:13:20+00:00";
  expect_timestamp "unix float seconds with microseconds" (`Float 1700000000.25)
    "2023-11-14T22:13:20.250000+00:00";
  expect_timestamp "negative unix float" (`Float (-0.5))
    "1969-12-31T23:59:59.500000+00:00";
  expect_timestamp "ISO offset with colon" (`String "2026-01-02T03:04:05+02:00")
    "2026-01-02T01:04:05+00:00";
  expect_timestamp "ISO Z" (`String "2026-01-01T00:00:00Z")
    "2026-01-01T00:00:00+00:00";
  expect_timestamp "ISO lowercase z" (`String "2026-01-01T00:00:00z")
    "2026-01-01T00:00:00+00:00";
  expect_timestamp "ISO naive" (`String "2026-01-01T00:00:00")
    "2026-01-01T00:00:00+00:00";
  expect_timestamp "ISO space separator" (`String "2026-01-01 00:00:00")
    "2026-01-01T00:00:00+00:00";
  expect_timestamp "ISO date only" (`String "2026-01-01")
    "2026-01-01T00:00:00+00:00";
  expect_timestamp "ISO basic date" (`String "20260101")
    "2026-01-01T00:00:00+00:00";
  expect_timestamp "ISO basic date and time" (`String "20260101T000000")
    "2026-01-01T00:00:00+00:00";
  expect_timestamp "ISO minutes without seconds" (`String "2026-01-01T00:00")
    "2026-01-01T00:00:00+00:00";
  expect_timestamp "ISO hour only" (`String "2026-01-01T00")
    "2026-01-01T00:00:00+00:00";
  expect_timestamp "ISO basic hour only" (`String "20260101T00")
    "2026-01-01T00:00:00+00:00";
  expect_timestamp "ISO arbitrary date/time separator" (`String "2026-01-01X00:00:00")
    "2026-01-01T00:00:00+00:00";
  expect_timestamp "ISO date joined by a plus-shaped time" (`String "2024-01-02+05:00")
    "2024-01-02T05:00:00+00:00";
  expect_timestamp "ISO whitespace before the offset" (`String "2026-01-01T00:00:00 +05:00")
    "2025-12-31T19:00:00+00:00";
  expect_timestamp "ISO offset seconds" (`String "2026-01-01T00:00:00+05:30:15")
    "2025-12-31T18:29:45+00:00";
  expect_timestamp "ISO offset seconds fraction" (`String "2026-01-01T00:00:00+05:30:15.5")
    "2025-12-31T18:29:44.500000+00:00";
  expect_timestamp "ISO offset seconds normalize into minutes"
    (`String "2026-01-01T00:00:00+05:30:60") "2025-12-31T18:29:00+00:00";
  expect_timestamp "ISO microseconds" (`String "2026-01-01T00:00:00.123456")
    "2026-01-01T00:00:00.123456+00:00";
  expect_timestamp "ISO comma fraction" (`String "2026-01-01T00:00:00,5")
    "2026-01-01T00:00:00.500000+00:00";
  expect_timestamp "ISO negative offset" (`String "2026-01-01T00:00:00-05:30")
    "2026-01-01T05:30:00+00:00";
  expect_timestamp "ISO offset without colon" (`String "2026-01-01T00:00:00+0530")
    "2025-12-31T18:30:00+00:00";
  expect_timestamp "ISO offset hours only" (`String "2026-01-01T00:00:00+05")
    "2025-12-31T19:00:00+00:00";
  expect_timestamp "ISO leap day" (`String "2024-02-29T12:00:00Z")
    "2024-02-29T12:00:00+00:00";
  check "null timestamp is none" (Wire.normalize_timestamp `Null = None)

(* ------------------------------------------------------------------ *)
(* Timestamps: rejected forms                                          *)
(* ------------------------------------------------------------------ *)

let () =
  List.iter
    (fun (name, value) ->
       rejected name (fun () -> ignore (Wire.normalize_timestamp value)))
    [ ("boolean timestamp is rejected", `Bool true);
      ("array timestamp is rejected", `List []);
      ("object timestamp is rejected", `Assoc []);
      ("empty timestamp string is rejected", `String "");
      ("blank timestamp string is rejected", `String "   ");
      ("garbage timestamp string is rejected", `String "not-a-time");
      ("month 13 is rejected", `String "2026-13-01T00:00:00");
      ("February 30 is rejected", `String "2026-02-30T00:00:00");
      ("non-leap February 29 is rejected", `String "2025-02-29T00:00:00");
      ("hour 24 is rejected", `String "2026-01-01T24:00:00");
      ("minute 60 is rejected", `String "2026-01-01T00:60:00");
      ("offset 24 hours is rejected", `String "2026-01-01T00:00:00+24:00");
        ("a date/time separator without a time is rejected", `String "2026-01-01T");
        ("a basic date and time without a separator is rejected", `String "20260101000000");
      ("empty fraction is rejected", `String "2026-01-01T00:00:00.");
      ("trailing junk is rejected", `String "2026-01-01T00:00:00Zjunk");
      ("numeric timestamp beyond year 9999 is rejected", `Int 253402300800);
      ("float timestamp out of range is rejected", `Float 1e13);
      ("non-finite timestamp is rejected", `Float Float.nan) ]

(* ------------------------------------------------------------------ *)
(* Ingest limits and shapes                                            *)
(* ------------------------------------------------------------------ *)

let numbered_events count =
  List.init count (fun i -> `Assoc [ ("id", `String (string_of_int i)) ])

let logs_request ?(box = "b") events =
  `Assoc [ ("box", `String box); ("events", `List events) ]

let session ?(id = "s") events =
  `Assoc [ ("session", `Assoc [ ("session_id", `String id) ]);
           ("events", `List events) ]

let sessions_request ?(box = "b") sessions =
  `Assoc [ ("box", `String box); ("sessions", `List sessions) ]

let () =
  check "200-character box is accepted"
    (match Wire.parse_logs (logs_request ~box:(String.make 200 'b') []) with
     | box, _ -> String.length box = 200
     | exception _ -> false);
  rejected "201-character box is rejected" (fun () ->
      Wire.parse_logs (logs_request ~box:(String.make 201 'b') []));
  check "256-character event id is accepted"
    (match Wire.parse_logs
             (logs_request [ `Assoc [ ("id", `String (String.make 256 'x')) ] ]) with
     | _, [ _ ] -> true
     | _ -> false);
  rejected "257-character event id is rejected" (fun () ->
      Wire.parse_logs
        (logs_request [ `Assoc [ ("id", `String (String.make 257 'x')) ] ]));
  check "500 log events are accepted"
    (match Wire.parse_logs (logs_request (numbered_events 500)) with
     | _, events -> List.length events = 500
     | exception _ -> false);
  rejected "501 log events are rejected" (fun () ->
      Wire.parse_logs (logs_request (numbered_events 501)));
  check "100 sessions are accepted"
    (match Wire.parse_sessions
             (sessions_request
                (List.init 100 (fun i -> session ~id:(string_of_int i) []))) with
     | _, sessions -> List.length sessions = 100
     | exception _ -> false);
  rejected "101 sessions are rejected" (fun () ->
      Wire.parse_sessions
        (sessions_request
           (List.init 101 (fun i -> session ~id:(string_of_int i) []))));
  check "500 events in one session are accepted"
    (match Wire.parse_sessions (sessions_request [ session (numbered_events 500) ]) with
     | _, [ s ] -> List.length s.Wire.events = 500
     | _ -> false);
  rejected "501 events in one session are rejected" (fun () ->
      Wire.parse_sessions (sessions_request [ session (numbered_events 501) ]));
  check "1000 session events in total are accepted"
    (match Wire.parse_sessions
             (sessions_request
                [ session ~id:"a" (numbered_events 500);
                  session ~id:"b" (numbered_events 500) ]) with
     | _, [ a; b ] -> List.length a.Wire.events + List.length b.Wire.events = 1000
     | _ -> false);
  rejected "1001 session events in total are rejected" (fun () ->
      Wire.parse_sessions
        (sessions_request
           [ session ~id:"a" (numbered_events 500);
             session ~id:"b" (numbered_events 500);
             session ~id:"c" (numbered_events 1) ]))

(* ------------------------------------------------------------------ *)
(* Ingest aliases, precedence, and extra fields                       *)
(* ------------------------------------------------------------------ *)

let () =
  let document =
    parse
      {|{"box":"b","future":true,"events":[{"id":"e","card_id":"c","run_id":"r","session_id":"s","ts":1700000000.25,"nested":{"keep":[1,true,null]},"future":"x"}]}|}
  in
  (match Wire.parse_logs document with
   | box, [ event ] ->
     check "unknown root field is ignored" (box = "b");
     check "event_id is extracted" (event.Wire.event_id = "e");
     check "card_id is extracted" (event.Wire.card_id = Some "c");
     check "run_id is extracted" (event.Wire.run_id = Some "r");
     check "session_id is extracted" (event.Wire.session_id = Some "s");
     check "ts is normalized"
       (event.Wire.occurred_at = Some "2023-11-14T22:13:20.250000+00:00");
     check "unknown event field is preserved in the payload"
       (has_sub event.Wire.payload_json {|"future":"x"|});
     check "nested event field is preserved in the payload"
       (has_sub event.Wire.payload_json {|"nested":{"keep":[1,true,null]}|})
   | _ -> check "one parsed event" false);
  (match Wire.parse_logs
           (logs_request
              [ `Assoc [ ("event_id", `String "factory-e");
                         ("card", `String "c");
                         ("finished", `Float 1700000012.5) ] ]) with
   | _, [ event ] ->
     check "event_id alias is accepted" (event.Wire.event_id = "factory-e");
     check "card alias is accepted" (event.Wire.card_id = Some "c");
     check "finished is a timestamp alias"
       (event.Wire.occurred_at = Some "2023-11-14T22:13:32.500000+00:00")
   | _ -> check "one aliased event" false);
  (match Wire.parse_logs
           (logs_request
              [ `Assoc [ ("id", `String "primary");
                         ("event_id", `String "secondary") ] ]) with
   | _, [ event ] ->
     check "id wins over event_id" (event.Wire.event_id = "primary")
   | _ -> check "one precedence event" false);
  (match Wire.parse_logs
           (logs_request
              [ `Assoc [ ("id", `String "e"); ("occurred_at", `Null);
                         ("timestamp", `String "2026-01-01T00:00:00Z") ] ]) with
   | _, [ event ] ->
     check "a present null occurred_at stops the alias chain"
       (event.Wire.occurred_at = None)
   | _ -> check "one null-timestamp event" false);
  (match Wire.parse_sessions
           (sessions_request
              [ `Assoc
                  [ ("session",
                     `Assoc [ ("session_id", `String "s");
                              ("card_id", `String "c");
                              ("run_id", `String "r") ]);
                    ("events", `List [ `Assoc [ ("id", `String "e") ] ]) ] ]) with
   | _, [ session ] ->
     (match session.Wire.events with
      | [ event ] ->
        check "session card is a default for its events"
          (event.Wire.card_id = Some "c");
        check "session run is a default for its events"
          (event.Wire.run_id = Some "r");
        check "session id is inherited by its events"
          (event.Wire.session_id = Some "s")
      | _ -> check "one session event" false)
   | _ -> check "one parsed session" false);
  (match Wire.parse_sessions
           (sessions_request
              [ `Assoc
                  [ ("session",
                     `Assoc [ ("session_id", `String "s");
                              ("card_id", `String "old") ]);
                    ("events",
                     `List [ `Assoc [ ("id", `String "e");
                                      ("card_id", `String "new") ] ]) ] ]) with
   | _, [ session ] ->
     (match session.Wire.events with
      | [ event ] ->
        check "event card overrides the session default"
          (event.Wire.card_id = Some "new")
      | _ -> check "one overriding event" false)
   | _ -> check "one overriding session" false);
  rejected "a mismatched event session_id is rejected" (fun () ->
      Wire.parse_sessions
        (sessions_request
           [ `Assoc
               [ ("session", `Assoc [ ("session_id", `String "s") ]);
                 ("events",
                  `List [ `Assoc [ ("id", `String "e");
                                   ("session_id", `String "other") ] ]) ] ]));
  rejected "a missing box is rejected" (fun () ->
      Wire.parse_logs (`Assoc [ ("events", `List []) ]));
  rejected "a missing events array is rejected" (fun () ->
      Wire.parse_logs (`Assoc [ ("box", `String "b") ]))

(* ------------------------------------------------------------------ *)
(* Cron run codecs                                                    *)
(* ------------------------------------------------------------------ *)

let minimal_run ?(verdict = "ok") () =
  `Assoc
    [ ("run_id", `String "r1"); ("job", `String "j");
      ("occurrence", `Int 1700000000); ("started", `Int 1700000000);
      ("verdict", `String verdict); ("attempt", `Int 1);
      ("evidence", `String "ev") ]

let runs_request ?(box = "b") runs =
  `Assoc [ ("box", `String box); ("runs", `List runs) ]

let () =
  (match Wire.parse_cron_runs_request (runs_request [ minimal_run () ]) with
   | { Wire.box; runs = [ run ] } ->
     check "cron box is parsed" (box = "b");
     check "cron run id" (run.Wire.run_id = "r1");
     check "cron verdict ok" (run.Wire.verdict = `Ok);
     check "cron occurrence" (run.Wire.occurrence = 1700000000.);
     check "cron log_tail defaults to empty" (run.Wire.log_tail = "")
   | _ -> check "one cron run" false);
  (match Wire.parse_cron_runs_request
           (runs_request
              [ `Assoc
                  [ ("run_id", `String "r"); ("job", `String "j");
                    ("occurrence", `String "2026-01-01T00:00:00Z");
                    ("started", `Float 1700000000.5);
                    ("finished", `Int 1700000001); ("exit_code", `Int 3);
                    ("signal", `Int 9); ("verdict", `String "failed");
                    ("failure_class", `String "exit:3"); ("attempt", `Int 2);
                    ("log_tail", `String "tail"); ("log_bytes", `Int 42);
                    ("evidence", `String "ev") ] ]) with
   | { Wire.runs = [ run ]; _ } ->
     check "ISO occurrence is accepted" (run.Wire.occurrence = 1767225600.);
     check "fractional started is accepted" (run.Wire.started = 1700000000.5);
     check "finished is optional-present" (run.Wire.finished = Some 1700000001.);
     check "exit_code maps to exit" (run.Wire.exit_code = Some 3);
     check "signal is parsed" (run.Wire.signal = Some 9);
     check "failed verdict" (run.Wire.verdict = `Failed);
     check "failure_class is parsed" (run.Wire.failure_class = Some "exit:3");
     check "attempt is parsed" (run.Wire.attempt = 2);
     check "log_bytes is parsed" (run.Wire.log_bytes = Some 42L)
   | _ -> check "one detailed cron run" false);
  rejected_with "a box-sent missing verdict is rejected" "missing" (fun () ->
      Wire.parse_cron_runs_request
        (runs_request [ minimal_run ~verdict:"missing" () ]));
  rejected "an unknown cron verdict is rejected" (fun () ->
      Wire.parse_cron_runs_request
        (runs_request [ minimal_run ~verdict:"bogus" () ]));
  rejected "a zero attempt is rejected" (fun () ->
      let run = minimal_run () in
      let pairs = match run with `Assoc kvs -> kvs | _ -> [] in
      let pairs =
        List.map (fun (k, v) -> (k, if k = "attempt" then `Int 0 else v)) pairs
      in
      Wire.parse_cron_runs_request (runs_request [ `Assoc pairs ]));
  check "500 cron runs are accepted"
    (match Wire.parse_cron_runs_request
             (runs_request (List.init 500 (fun _ -> minimal_run ()))) with
     | { Wire.runs; _ } -> List.length runs = 500
     | exception _ -> false);
  rejected "501 cron runs are rejected" (fun () ->
      Wire.parse_cron_runs_request
        (runs_request (List.init 501 (fun _ -> minimal_run ()))));
  let run =
    { Wire.run_id = "r1"; job = "j"; occurrence = 1700000000.;
      started = 1700000000.25; finished = Some 1700000001.; exit_code = Some 3;
      signal = None; verdict = `Failed; failure_class = Some "exit:3";
      attempt = 1; log_tail = "tail"; log_bytes = Some 42L; evidence = "ev" }
  in
  let encoded = Wire.encode_cron_runs_request { Wire.box = "b"; runs = [ run ] } in
  let decoded = Wire.parse_cron_runs_request (parse (Yojson.Safe.to_string encoded)) in
  check "cron runs request round-trips"
    (decoded = { Wire.box = "b"; runs = [ run ] });
  let spec_run =
    { Spec.box = "b"; run_id = "r1"; job = "j"; occurrence = 1700000000.;
      started = 1700000000.; finished = Some 1700000001.; exit = Some 3;
      signal = None; verdict = `Failed "exit:3"; attempt = 1; log_tail = "tail";
      evidence = "ev" }
  in
  let converted = Wire.cron_run_of_spec ~log_bytes:42L spec_run in
  check "cron_run_of_spec maps failed verdict"
    (converted.Wire.verdict = `Failed
     && converted.Wire.failure_class = Some "exit:3");
  check "cron_run_of_spec keeps the evidence" (converted.Wire.evidence = "ev");
  check "cron_run_of_spec carries log_bytes" (converted.Wire.log_bytes = Some 42L);
  check "a missing verdict never leaves a box"
    (match Wire.cron_run_of_spec { spec_run with verdict = `Missing } with
     | exception Invalid_argument _ -> true
     | _ -> false)

(* ------------------------------------------------------------------ *)
(* Cron job codecs                                                    *)
(* ------------------------------------------------------------------ *)

let job_json ~schedule =
  `Assoc
    [ ("job", `String "j"); ("schedule", `String schedule);
      ("tz", `String "UTC"); ("heartbeat_s", `Int 300);
      ("timeout_s", `Int 60); ("tags", `List [ `String "a"; `String "b" ]) ]

let () =
  (match Wire.parse_cron_jobs_request
           (`Assoc
              [ ("box", `String "b");
                ("jobs", `List [ job_json ~schedule:"*/5 * * * *" ]) ]) with
   | { Wire.box; jobs = [ job ] } ->
     check "cron job box is parsed" (box = "b");
     check "cron job schedule is parsed" (job.Wire.schedule = "*/5 * * * *");
     check "cron job heartbeat_s is parsed" (job.Wire.heartbeat_s = 300);
     check "cron job tags are parsed" (job.Wire.tags = [ "a"; "b" ])
   | _ -> check "one cron job" false);
  rejected_with "a non-cron schedule is rejected" "schedule" (fun () ->
      Wire.parse_cron_jobs_request
        (`Assoc
           [ ("box", `String "b");
             ("jobs", `List [ job_json ~schedule:"not a cron" ]) ]));
  rejected "an out-of-range cron field is rejected" (fun () ->
      Wire.parse_cron_jobs_request
        (`Assoc
           [ ("box", `String "b");
             ("jobs", `List [ job_json ~schedule:"61 * * * *" ]) ]));
  let spec_job =
    { Spec.name = "j"; schedule = "*/5 * * * *"; tz = "UTC"; cmd = [ "true" ];
      env_file = None; timeout = 60.; overlap = `Skip; on_miss = `Skip;
      retry = None; ok_codes = []; heartbeat = 300.; tags = [ "a" ];
      as_root = false }
  in
  let job = Wire.cron_job_of_spec spec_job in
  let encoded = Wire.encode_cron_jobs_request { Wire.box = "b"; jobs = [ job ] } in
  let decoded =
    Wire.parse_cron_jobs_request (parse (Yojson.Safe.to_string encoded))
  in
  check "cron jobs request round-trips"
    (decoded = { Wire.box = "b"; jobs = [ job ] })

(* ------------------------------------------------------------------ *)
(* Heartbeat codec                                                    *)
(* ------------------------------------------------------------------ *)

let () =
  let beat =
    { Heartbeat.box = "b"; ts = 1700000000.; uptime_s = 42.; jobs_loaded = 3;
      pending_outbox = 1; in_flight = 0 }
  in
  let encoded = Wire.encode_cron_heartbeat_request beat in
  let decoded =
    Wire.parse_cron_heartbeat_request (parse (Yojson.Safe.to_string encoded))
  in
  check "heartbeat round-trips" (decoded = beat);
  let beat =
    Wire.parse_cron_heartbeat_request
      (parse
         {|{"box":"b","ts":"2026-01-01T00:00:00Z","uptime_s":1,"jobs_loaded":0,"pending_outbox":0,"in_flight":0}|})
  in
  check "heartbeat accepts an ISO timestamp" (beat.Heartbeat.ts = 1767225600.);
  rejected "heartbeat needs a box" (fun () ->
      Wire.parse_cron_heartbeat_request
        (parse
           {|{"ts":1,"uptime_s":1,"jobs_loaded":0,"pending_outbox":0,"in_flight":0}|}))

(* ------------------------------------------------------------------ *)

let () =
  Printf.printf "test_wire: %d checks, %d failures\n" !checks !failures;
  if !failures > 0 then exit 1
