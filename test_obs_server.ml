(* HTTP tests for Server over Obs_db's memory backend.

   Every route and the service.py error matrix are exercised through a raw
   socket so framing (Content-Length, Transfer-Encoding, oversized bodies)
   is under test rather than hidden behind an HTTP client. *)

let base = 1_000_000.

let config ?(token = "unit-test-token") ?(boxes = []) ?public_factory_out
    ?(public_factory_cache_seconds = 15) () =
  { Obs_config.database_url = "postgresql://not-used";
    token;
    bind_host = "127.0.0.1";
    bind_port = 0;
    db_timeout_seconds = 5;
    run_retention_days = 90;
    heartbeat_retention_days = 14;
    box_token_hashes = boxes;
    public_factory_out;
    public_factory_cache_seconds }

let sha = Obs_config.sha256_hex

type response = { status : int; headers : (string * string) list; body : string }

let header response name =
  let lower = String.lowercase_ascii name in
  List.find_map
    (fun (key, value) ->
       if String.lowercase_ascii key = lower then Some value else None)
    response.headers

let json response = Yojson.Safe.from_string response.body

let member name value = Yojson.Safe.Util.member name value
let to_int value = Yojson.Safe.Util.to_int value
let to_string value = Yojson.Safe.Util.to_string value
let to_bool value = Yojson.Safe.Util.to_bool value
let to_list value = Yojson.Safe.Util.to_list value

exception Stop_server

let with_server ?(token = "unit-test-token") ?(boxes = []) ?cfg
    ?(max_body_bytes = Server.default_max_body_bytes) ?(now = base) backend f =
  Eio_main.run (fun env ->
      try
        Eio.Switch.run (fun sw ->
            let server_config =
              match cfg with
              | Some c -> c
              | None -> config ~token ~boxes ()
            in
            let t =
              Server.create ~config:server_config ~backend
                ~max_body_bytes ~now:(fun () -> now) ~maintenance:false ()
            in
            let socket =
              Server.listen ~net:(Eio.Stdenv.net env) ~sw ~host:"127.0.0.1"
                ~port:0
            in
            let port = Server.bound_port socket in
            Eio.Fiber.fork ~sw (fun () ->
                Server.serve t ~clock:(Eio.Stdenv.clock env) ~sw socket);
            f env ~sw ~port;
            raise Stop_server)
      with Stop_server -> ())

let raw_request ~env ~sw ~port ~meth ~path ?(headers = []) ?body () =
  let flow =
    Eio.Net.connect ~sw (Eio.Stdenv.net env)
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
  in
  let body = Option.value body ~default:"" in
  let has name =
    List.exists
      (fun (key, _) -> String.lowercase_ascii key = String.lowercase_ascii name)
      headers
  in
  let buffer = Buffer.create 256 in
  Buffer.add_string buffer
    (Printf.sprintf "%s %s HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nConnection: close\r\n"
       meth path port);
  List.iter
    (fun (key, value) ->
       Buffer.add_string buffer (Printf.sprintf "%s: %s\r\n" key value))
    headers;
  if body <> "" && not (has "content-length") && not (has "transfer-encoding")
  then
    Buffer.add_string buffer
      (Printf.sprintf "Content-Length: %d\r\n" (String.length body));
  Buffer.add_string buffer "\r\n";
  Buffer.add_string buffer body;
  Eio.Flow.copy_string (Buffer.contents buffer) flow;
  let reader = Eio.Buf_read.of_flow ~max_size:(20 * 1024 * 1024) flow in
  let status_line = Eio.Buf_read.line reader in
  let status =
    match String.split_on_char ' ' status_line with
    | _ :: code :: _ -> int_of_string code
    | _ -> Alcotest.failf "bad status line %S" status_line
  in
  let rec read_headers acc =
    let line = Eio.Buf_read.line reader in
    if String.trim line = "" then List.rev acc
    else
      match String.index_opt line ':' with
      | Some i ->
        read_headers
          (( String.trim (String.sub line 0 i),
             String.trim
               (String.sub line (i + 1) (String.length line - i - 1)) )
           :: acc)
      | None -> read_headers acc
  in
  let headers = read_headers [] in
  let content_length =
    List.find_map
      (fun (key, value) ->
         if String.lowercase_ascii key = "content-length" then Some value
         else None)
      headers
  in
  let body =
    match content_length with
    | Some value -> Eio.Buf_read.take (int_of_string (String.trim value)) reader
    | None -> Eio.Buf_read.take_all reader
  in
  let response = { status; headers; body } in
  Eio.Flow.close flow;
  response

let auth_headers ?(extra = []) token =
  ("Authorization", "Bearer " ^ token)
  :: ("Content-Type", "application/json")
  :: extra

let check_status expected response =
  Alcotest.(check int) "status" expected response.status

let check_headers response =
  Alcotest.(check (option string))
    "Content-Type" (Some "application/json")
    (header response "content-type");
  Alcotest.(check bool)
    "Content-Length" true
    (Option.is_some (header response "content-length"));
  Alcotest.(check (option string))
    "Cache-Control" (Some "no-store")
    (header response "cache-control")

let check_body expected response =
  Alcotest.(check string)
    "body"
    (Yojson.Safe.to_string expected)
    (Yojson.Safe.to_string (json response))

let check_error expected message response =
  check_status expected response;
  check_headers response;
  check_body
    (`Assoc [ ("ok", `Bool false); ("error", `String message) ])
    response

let expect_field ?label name expected value =
  Alcotest.(check int) (Option.value label ~default:name) expected
    (to_int (member name value))

let expect_string ?label name expected value =
  Alcotest.(check string) (Option.value label ~default:name) expected
    (to_string (member name value))

(* ------------------------------------------------------------------ *)
(* Health                                                              *)
(* ------------------------------------------------------------------ *)

let health_paths () =
  with_server (Obs_db.make_memory_backend ()) (fun env ~sw ~port ->
      List.iter
        (fun path ->
           let response = raw_request ~env ~sw ~port ~meth:"GET" ~path () in
           check_status 200 response;
           check_headers response;
           check_body
             (`Assoc [ ("status", `String "ok"); ("database", `String "ok") ])
             response)
        [ "/healthz"; "/api/healthz" ])

let health_unavailable () =
  let backend =
    { (Obs_db.make_memory_backend ()) with Obs_db.ping = (fun () -> false) }
  in
  with_server backend (fun env ~sw ~port ->
      let response = raw_request ~env ~sw ~port ~meth:"GET" ~path:"/healthz" () in
      check_status 503 response;
      check_headers response;
      check_body
        (`Assoc
           [ ("status", `String "unavailable");
             ("database", `String "unavailable") ])
        response)

let health_ping_raises () =
  let backend =
    { (Obs_db.make_memory_backend ()) with
      Obs_db.ping = (fun () -> failwith "private detail") }
  in
  with_server backend (fun env ~sw ~port ->
      let response =
        raw_request ~env ~sw ~port ~meth:"GET" ~path:"/api/healthz" ()
      in
      check_status 503 response;
        check_body
          (`Assoc
             [ ("status", `String "unavailable");
               ("database", `String "unavailable") ])
          response)

(* ------------------------------------------------------------------ *)
(* Factory ingest                                                      *)
(* ------------------------------------------------------------------ *)

let logs_counts () =
  let backend = Obs_db.make_memory_backend () in
  with_server backend (fun env ~sw ~port ->
      let body =
        {|{"box":"factory-a","events":[{"id":"e1","card_id":"c","ts":1,"nested":{"raw":true}}]}|}
      in
      let response =
        raw_request ~env ~sw ~port ~meth:"POST" ~path:"/api/logs"
          ~headers:(auth_headers "unit-test-token") ~body ()
      in
      check_status 200 response;
      check_headers response;
      let value = json response in
      Alcotest.(check bool) "ok" true (to_bool (member "ok" value));
      expect_string "box" "factory-a" value;
      expect_field "accepted" 1 value;
      expect_field "inserted" 1 value;
      expect_field "duplicates" 0 value;
      let again =
        raw_request ~env ~sw ~port ~meth:"POST" ~path:"/api/logs"
          ~headers:(auth_headers "unit-test-token") ~body ()
      in
      check_status 200 again;
      let value = json again in
      expect_field ~label:"second accepted" "accepted" 1 value;
      expect_field ~label:"second inserted" "inserted" 0 value;
      expect_field ~label:"second duplicates" "duplicates" 1 value)

let sessions_counts () =
  with_server (Obs_db.make_memory_backend ()) (fun env ~sw ~port ->
      let body =
        {|{"box":"factory-a","sessions":[{"session":{"session_id":"s","status":"complete"},"events":[{"id":"j1","kind":"call"},{"id":"j2"}]}]}|}
      in
      let response =
        raw_request ~env ~sw ~port ~meth:"POST" ~path:"/api/sessions"
          ~headers:(auth_headers "unit-test-token") ~body ()
      in
      check_status 200 response;
      let value = json response in
      expect_string "box" "factory-a" value;
      expect_field "sessions" 1 value;
      expect_field "summaries_upserted" 1 value;
      expect_field "events" 2 value;
      expect_field "events_inserted" 2 value;
      expect_field "events_duplicate" 0 value)

let cron_writes () =
  let backend = Obs_db.make_memory_backend () in
  with_server backend (fun env ~sw ~port ->
      let runs =
        {|{"box":"gregor","runs":[{"run_id":"r1","job":"nightly","occurrence":1000000,"started":1000000,"verdict":"ok","attempt":1,"evidence":""}]}|}
      in
      let response =
        raw_request ~env ~sw ~port ~meth:"POST" ~path:"/api/cron/runs"
          ~headers:(auth_headers "unit-test-token") ~body:runs ()
      in
      check_status 200 response;
      expect_field "runs" 1 (json response);
      let jobs =
        {|{"box":"gregor","jobs":[{"job":"nightly","schedule":"*/5 * * * *","tz":"UTC","heartbeat_s":300,"timeout_s":60,"tags":["a"]}]}|}
      in
      let response =
        raw_request ~env ~sw ~port ~meth:"POST" ~path:"/api/cron/jobs"
          ~headers:(auth_headers "unit-test-token") ~body:jobs ()
      in
      check_status 200 response;
      expect_field "jobs" 1 (json response);
      let beat =
        {|{"box":"gregor","ts":999970,"uptime_s":100,"jobs_loaded":1,"pending_outbox":0,"in_flight":0}|}
      in
      let response =
        raw_request ~env ~sw ~port ~meth:"POST" ~path:"/api/cron/heartbeat"
          ~headers:(auth_headers "unit-test-token") ~body:beat ()
      in
      check_status 200 response;
      expect_string "box" "gregor" (json response);
      Alcotest.(check int)
        "stored run" 1
        (List.length (backend.Obs_db.list_cron_runs ~box:"gregor" ()));
      Alcotest.(check int)
        "missing is a box-side word"
        0
        (List.length (backend.list_cron_runs ~verdict:`Missing ())))

(* A box clock may run a little fast; a beat far ahead of the server clock
   would pin liveness and suppress absence synthesis, so it is refused. Past
   timestamps stay accepted for backfill. *)
let heartbeat_skew () =
  let backend = Obs_db.make_memory_backend () in
  with_server backend (fun env ~sw ~port ->
      let post ts =
        let body =
          Printf.sprintf
            {|{"box":"gregor","ts":%.0f,"uptime_s":1,"jobs_loaded":1,"pending_outbox":0,"in_flight":0}|}
            ts
        in
        raw_request ~env ~sw ~port ~meth:"POST" ~path:"/api/cron/heartbeat"
          ~headers:(auth_headers "unit-test-token") ~body ()
      in
      let live () =
        let response =
          raw_request ~env ~sw ~port ~meth:"GET" ~path:"/api/cron/summary"
            ~headers:(auth_headers "unit-test-token") ()
        in
        check_status 200 response;
        match to_list (member "boxes" (json response)) with
        | first :: _ -> to_bool (member "live" first)
        | [] -> Alcotest.fail "expected a summary row"
      in
      check_status 200 (post (base -. 3600.));
      Alcotest.(check bool) "an old beat is not alive" false (live ());
      check_error 400 "ts is more than 300 seconds ahead of the server clock"
        (post (base +. 301.));
      Alcotest.(check bool) "a refused future beat stores nothing" false
        (live ());
      check_status 200 (post (base +. 120.));
      Alcotest.(check bool) "a beat inside the skew bound is alive" true
        (live ()))

(* ------------------------------------------------------------------ *)
(* Authentication and box confinement                                  *)
(* ------------------------------------------------------------------ *)

let auth_matrix () =
  with_server (Obs_db.make_memory_backend ()) (fun env ~sw ~port ->
      let body = {|{"box":"b","events":[{"id":"e"}]}|} in
      let cases =
        [ ("missing", [ ("Content-Type", "application/json") ]);
          ("wrong", auth_headers "wrong");
          ("basic", [ ("Authorization", "Basic nope");
                      ("Content-Type", "application/json") ]);
          ("empty", auth_headers "");
          ("raw digest", auth_headers (sha "unit-test-token")) ]
      in
      List.iter
        (fun (name, headers) ->
           let response =
             raw_request ~env ~sw ~port ~meth:"POST" ~path:"/api/logs"
               ~headers ~body ()
           in
           check_error 401 "unauthorized" response;
           match header response "www-authenticate" with
           | Some value ->
             Alcotest.(check bool)
               (name ^ " advertises Bearer") true
               (String.length value >= 6
               && String.sub value 0 6 = "Bearer")
           | None -> Alcotest.fail (name ^ ": missing WWW-Authenticate"))
        cases)

let counting_backend () =
  let calls = ref [] in
  let base_backend = Obs_db.make_memory_backend () in
  let backend =
    { base_backend with
      Obs_db.insert_logs =
        (fun box events ->
           calls := ("logs", box) :: !calls;
           base_backend.Obs_db.insert_logs box events);
      Obs_db.upsert_sessions =
        (fun box sessions ->
           calls := ("sessions", box) :: !calls;
           base_backend.Obs_db.upsert_sessions box sessions) }
  in
  (backend, calls)

let box_confinement () =
  let backend, calls = counting_backend () in
  let boxes = [ ("gregor", sha "gregor-token"); ("town", sha "town-token") ] in
  with_server ~boxes backend (fun env ~sw ~port ->
      let logs box =
        Printf.sprintf {|{"box":"%s","events":[{"id":"e1"}]}|} box
      in
      let response =
        raw_request ~env ~sw ~port ~meth:"POST" ~path:"/api/logs"
          ~headers:(auth_headers "gregor-token") ~body:(logs "gregor") ()
      in
      check_status 200 response;
      expect_string ~label:"own box" "box" "gregor" (json response);
      List.iter
        (fun (path, body) ->
           let response =
             raw_request ~env ~sw ~port ~meth:"POST" ~path
               ~headers:(auth_headers "gregor-token") ~body ()
           in
           check_error 403 "box does not match token" response)
        [ ("/api/logs", logs "town");
          ( "/api/sessions",
            {|{"box":"town","sessions":[{"session":{"session_id":"s"},"events":[]}]}|} ) ];
      Alcotest.(check int)
        "only the own box reached the store" 1 (List.length !calls);
      (* The shared token is unconfined. *)
      List.iter
        (fun box ->
           let response =
             raw_request ~env ~sw ~port ~meth:"POST" ~path:"/api/logs"
               ~headers:(auth_headers "unit-test-token") ~body:(logs box) ()
           in
           check_status 200 response)
        [ "gregor"; "town"; "factory-a" ])

let empty_bearer_never_matches_an_empty_digest () =
  let backend, calls = counting_backend () in
  let boxes = [ ("gregor", sha "") ] in
  with_server ~token:"" ~boxes backend (fun env ~sw ~port ->
      let body = {|{"box":"gregor","events":[{"id":"e1"}]}|} in
      let response =
        raw_request ~env ~sw ~port ~meth:"POST" ~path:"/api/logs"
          ~headers:(auth_headers "") ~body ()
      in
      check_error 401 "unauthorized" response;
      Alcotest.(check int) "nothing stored" 0 (List.length !calls))

(* ------------------------------------------------------------------ *)
(* Read routes and their confinement                                   *)
(* ------------------------------------------------------------------ *)

let make_run ?(run_id = "r1") ?(job = "nightly") ?(occurrence = base)
    ?(verdict = `Ok) () : Wire.cron_run =
  { Wire.run_id; job; occurrence; started = occurrence; finished = None;
    exit_code = Some 0; signal = None; verdict; failure_class = None;
    attempt = 1; log_tail = ""; log_bytes = None; evidence = "" }

let make_job ?(job = "nightly") () : Wire.cron_job =
  { Wire.job; schedule = "*/5 * * * *"; tz = "UTC"; heartbeat_s = 300;
    timeout_s = 60; tags = [ "a"; "b" ] }

let make_beat box : Heartbeat.beat =
  { Heartbeat.box; ts = base -. 10.; uptime_s = 100.; jobs_loaded = 1;
    pending_outbox = 0; in_flight = 0 }

let seed backend =
  ignore (backend.Obs_db.upsert_cron_runs "gregor" [ make_run ~run_id:"g1" () ]);
  ignore (backend.Obs_db.upsert_cron_runs "town" [ make_run ~run_id:"t1" () ]);
  ignore (backend.Obs_db.replace_cron_jobs "gregor" [ make_job () ]);
  ignore (backend.Obs_db.replace_cron_jobs "town" [ make_job () ]);
  backend.Obs_db.insert_cron_heartbeat (make_beat "gregor");
  backend.Obs_db.insert_cron_heartbeat (make_beat "town")

let read_confinement () =
  let backend = Obs_db.make_memory_backend () in
  seed backend;
  let boxes = [ ("gregor", sha "gregor-token"); ("town", sha "town-token") ] in
  with_server ~boxes backend (fun env ~sw ~port ->
      let get token path =
        raw_request ~env ~sw ~port ~meth:"GET" ~path
          ~headers:(auth_headers token) ()
      in
      let run_boxes response =
        to_list (member "runs" (json response))
        |> List.map (fun row -> to_string (member "box" row))
        |> List.sort String.compare
      in
      let response = get "unit-test-token" "/api/cron/runs" in
      check_status 200 response;
      Alcotest.(check (list string))
        "admin sees every box" [ "gregor"; "town" ] (run_boxes response);
      let response = get "gregor-token" "/api/cron/runs" in
      check_status 200 response;
      Alcotest.(check (list string))
        "box token reads only itself" [ "gregor" ] (run_boxes response);
      let response = get "gregor-token" "/api/cron/runs?box=town" in
      check_error 403 "box does not match token" response;
      let response = get "gregor-token" "/api/cron/runs?box=gregor" in
      check_status 200 response;
      let response = get "unit-test-token" "/api/cron/runs?box=town" in
      check_status 200 response;
      Alcotest.(check (list string)) "admin filters" [ "town" ] (run_boxes response);
      (* jobs *)
      let job_boxes response =
        to_list (member "jobs" (json response))
        |> List.map (fun row -> to_string (member "box" row))
        |> List.sort String.compare
      in
      let response = get "unit-test-token" "/api/cron/jobs" in
      check_status 200 response;
      Alcotest.(check (list string))
        "admin sees both job snapshots" [ "gregor"; "town" ] (job_boxes response);
      let response = get "town-token" "/api/cron/jobs" in
      Alcotest.(check (list string)) "box sees its snapshot" [ "town" ] (job_boxes response);
      let response = get "town-token" "/api/cron/jobs?box=gregor" in
      check_error 403 "box does not match token" response;
      (* summary *)
      let summary_boxes response =
        to_list (member "boxes" (json response))
        |> List.map (fun row -> to_string (member "box" row))
        |> List.sort String.compare
      in
      let response = get "gregor-token" "/api/cron/summary" in
      check_status 200 response;
      Alcotest.(check (list string))
        "summary confined" [ "gregor" ] (summary_boxes response);
      let response = get "gregor-token" "/api/cron/summary?box=town" in
      check_error 403 "box does not match token" response;
      let response = get "unit-test-token" "/api/cron/summary" in
      check_status 200 response;
      Alcotest.(check (list string))
        "admin summary sees both" [ "gregor"; "town" ] (summary_boxes response);
      (match to_list (member "boxes" (json response)) with
       | first :: _ ->
         Alcotest.(check bool) "live" true (to_bool (member "live" first));
         Alcotest.(check int)
           "one job" 1 (List.length (to_list (member "jobs" first)))
       | [] -> Alcotest.fail "expected summary rows"))

let read_filters () =
  let backend = Obs_db.make_memory_backend () in
  ignore
    (backend.Obs_db.upsert_cron_runs "b"
       [ make_run ~run_id:"ok" ~job:"a" ();
         make_run ~run_id:"bad" ~job:"b" ~verdict:`Failed () ]);
  with_server backend (fun env ~sw ~port ->
      let get path =
        raw_request ~env ~sw ~port ~meth:"GET" ~path
          ~headers:(auth_headers "unit-test-token") ()
      in
      let response = get "/api/cron/runs?job=b" in
      check_status 200 response;
      Alcotest.(check int) "job filter" 1 (List.length (to_list (member "runs" (json response))));
      let response = get "/api/cron/runs?verdict=failed" in
      check_status 200 response;
      Alcotest.(check int) "verdict filter" 1 (List.length (to_list (member "runs" (json response))));
      let response = get "/api/cron/runs?since=1000001" in
      check_status 200 response;
      Alcotest.(check int) "since filter" 0 (List.length (to_list (member "runs" (json response))));
      let response = get "/api/cron/runs?limit=1" in
      check_status 200 response;
      Alcotest.(check int) "limit" 1 (List.length (to_list (member "runs" (json response))));
      let response = get "/api/cron/runs?verdict=nope" in
      check_status 400 response;
      let response = get "/api/cron/runs?since=soon" in
      check_status 400 response;
      let response = get "/api/cron/runs?limit=0" in
      check_status 400 response)

let read_limit_bounds () =
  let backend = Obs_db.make_memory_backend () in
  let total = Obs_db.max_limit + 200 in
  ignore
    (backend.Obs_db.upsert_cron_runs "b"
       (List.init total (fun i ->
            make_run ~run_id:(Printf.sprintf "r%05d" i)
              ~occurrence:(base +. float_of_int i) ())));
  with_server backend (fun env ~sw ~port ->
      let count path =
        let response =
          raw_request ~env ~sw ~port ~meth:"GET" ~path
            ~headers:(auth_headers "unit-test-token") ()
        in
        check_status 200 response;
        List.length (to_list (member "runs" (json response)))
      in
      Alcotest.(check int)
        "omitted limit reads the default window" Obs_db.default_limit
        (count "/api/cron/runs");
      Alcotest.(check int)
        "empty limit reads the default window" Obs_db.default_limit
        (count "/api/cron/runs?limit=");
      Alcotest.(check int) "explicit limit is honoured" 250
        (count "/api/cron/runs?limit=250");
      Alcotest.(check int) "explicit limit clamps to max_limit"
        Obs_db.max_limit
        (count "/api/cron/runs?limit=10000"))

let read_requires_auth () =
  with_server (Obs_db.make_memory_backend ()) (fun env ~sw ~port ->
      List.iter
        (fun path ->
           let response =
             raw_request ~env ~sw ~port ~meth:"GET" ~path ()
           in
           check_error 401 "unauthorized" response;
           Alcotest.(check bool)
             "advertises Bearer" true
             (Option.is_some (header response "www-authenticate")))
        [ "/api/cron/runs"; "/api/cron/jobs"; "/api/cron/summary" ])

(* ------------------------------------------------------------------ *)
(* Maintenance                                                         *)
(* ------------------------------------------------------------------ *)

let maintenance_admin_only () =
  let backend = Obs_db.make_memory_backend () in
  seed backend;
  let boxes = [ ("gregor", sha "gregor-token") ] in
  with_server ~boxes backend (fun env ~sw ~port ->
      let post token =
        raw_request ~env ~sw ~port ~meth:"POST" ~path:"/api/cron/maintenance"
          ~headers:(auth_headers token) ~body:"" ()
      in
      check_error 403 "admin token required" (post "gregor-token");
      check_error 401 "unauthorized" (post "wrong");
      let response = post "unit-test-token" in
      check_status 200 response;
      check_headers response;
      let value = json response in
      Alcotest.(check bool) "ok" true (to_bool (member "ok" value));
      Alcotest.(check bool)
        "swept present" true
        (Option.is_some (Yojson.Safe.Util.to_int_option (member "swept" value))))

(* ------------------------------------------------------------------ *)
(* Validation and framing                                              *)
(* ------------------------------------------------------------------ *)

let validation_matrix () =
  let backend, calls = counting_backend () in
  with_server backend (fun env ~sw ~port ->
      let bodies =
        [ "not json";
          "[]";
          {|{"box":"b","events":[],"events":[]}|};
          {|{"box":"b","events":[{"id":"e","value":NaN}]}|};
          {|{"box":"b","events":[{}]}|};
          {|{"box":"b","sessions":[]}|} ]
      in
      List.iter
        (fun body ->
           let response =
             raw_request ~env ~sw ~port ~meth:"POST" ~path:"/api/logs"
               ~headers:(auth_headers "unit-test-token") ~body ()
           in
           check_status 400 response;
           check_headers response;
           let value = json response in
           Alcotest.(check bool) "not ok" false (to_bool (member "ok" value));
           Alcotest.(check bool)
             "has error" true
             (String.length (to_string (member "error" value)) > 0))
        bodies;
      Alcotest.(check int) "invalid bodies never reach the store" 0 (List.length !calls))

let framing_matrix () =
  let backend, calls = counting_backend () in
  with_server ~max_body_bytes:64 backend (fun env ~sw ~port ->
      let send ?(headers = []) ?body () =
        raw_request ~env ~sw ~port ~meth:"POST" ~path:"/api/logs"
          ~headers:(auth_headers "unit-test-token" @ headers) ?body ()
      in
      (* wrong Content-Type *)
      let response =
        raw_request ~env ~sw ~port ~meth:"POST" ~path:"/api/logs"
          ~headers:
            [ ("Authorization", "Bearer unit-test-token");
              ("Content-Type", "text/plain") ]
          ~body:"{}" ()
      in
      check_status 400 response;
      Alcotest.(check bool)
        "mentions application/json" true
        (let error = to_string (member "error" (json response)) in
         String.length error > 0
         && (let needle = "application/json" in
             let n = String.length needle in
             let rec find i =
               i + n <= String.length error
               && (String.sub error i n = needle || find (i + 1))
             in
             find 0));
      (* Transfer-Encoding is refused *)
      let response =
        raw_request ~env ~sw ~port ~meth:"POST" ~path:"/api/logs"
          ~headers:
            [ ("Authorization", "Bearer unit-test-token");
              ("Content-Type", "application/json");
              ("Transfer-Encoding", "chunked") ]
          ~body:"0\r\n\r\n" ()
      in
      check_status 400 response;
      Alcotest.(check bool)
        "transfer encoding message" true
        (String.length (to_string (member "error" (json response))) > 0);
      (* missing Content-Length *)
      let response =
        raw_request ~env ~sw ~port ~meth:"POST" ~path:"/api/logs"
          ~headers:
            [ ("Authorization", "Bearer unit-test-token");
              ("Content-Type", "application/json") ]
          ()
      in
      check_status 400 response;
      (* non-integer and negative Content-Length *)
      List.iter
        (fun value ->
           let response =
             raw_request ~env ~sw ~port ~meth:"POST" ~path:"/api/logs"
               ~headers:
                 [ ("Authorization", "Bearer unit-test-token");
                   ("Content-Type", "application/json");
                   ("Content-Length", value) ]
               ()
           in
           check_status 400 response)
        [ "abc"; "-1" ];
      (* oversized body *)
      let response = send ~body:(String.make 65 ' ') () in
      check_error 413 "payload too large" response;
      Alcotest.(check (option string))
        "413 closes" (Some "close") (header response "connection");
      Alcotest.(check int) "nothing reached the store" 0 (List.length !calls))

let database_errors () =
  let base_backend = Obs_db.make_memory_backend () in
  let connection_backend =
    { base_backend with
      Obs_db.insert_logs =
        (fun _ _ -> raise (Pg_wire.Connection_error "private detail")) }
  in
  let body = {|{"box":"b","events":[{"id":"e"}]}|} in
  with_server connection_backend (fun env ~sw ~port ->
      let response =
        raw_request ~env ~sw ~port ~meth:"POST" ~path:"/api/logs"
          ~headers:(auth_headers "unit-test-token") ~body ()
      in
      check_error 503 "database unavailable" response;
      Alcotest.(check bool)
        "connection detail never leaks" false
        (String.length response.body >= 7
        && String.sub response.body 0 7 = "private"));
  let query_backend =
    { base_backend with
      Obs_db.insert_logs =
        (fun _ _ -> raise (Pg_wire.Query_error "private detail")) }
  in
  with_server query_backend (fun env ~sw ~port ->
      let response =
        raw_request ~env ~sw ~port ~meth:"POST" ~path:"/api/logs"
          ~headers:(auth_headers "unit-test-token") ~body ()
      in
      check_error 502 "database operation failed" response)

(* ------------------------------------------------------------------ *)
(* Routing                                                             *)
(* ------------------------------------------------------------------ *)

let routing () =
  with_server (Obs_db.make_memory_backend ()) (fun env ~sw ~port ->
      let request meth path ?(headers = []) ?body () =
        raw_request ~env ~sw ~port ~meth ~path ~headers ?body ()
      in
      let response = request "GET" "/not-an-api" () in
      check_error 404 "not found" response;
      let response = request "GET" "/api/logs" () in
      check_error 405 "method not allowed" response;
      Alcotest.(check (option string)) "Allow POST" (Some "POST") (header response "allow");
      let response = request "POST" "/healthz" ~body:"{}" () in
      check_error 405 "method not allowed" response;
      Alcotest.(check (option string)) "Allow GET" (Some "GET") (header response "allow");
      let response = request "POST" "/api/healthz" ~body:"{}" () in
      check_error 405 "method not allowed" response;
      Alcotest.(check (option string)) "Allow GET alias" (Some "GET") (header response "allow");
      let response = request "DELETE" "/api/logs" () in
      check_error 405 "method not allowed" response;
      Alcotest.(check (option string)) "Allow POST delete" (Some "POST") (header response "allow");
      let response = request "GET" "/api/cron/heartbeat" () in
      check_error 405 "method not allowed" response;
      Alcotest.(check (option string)) "heartbeat POST only" (Some "POST") (header response "allow");
      let response = request "GET" "/api/cron/maintenance" () in
      check_error 405 "method not allowed" response;
      let response = request "POST" "/api/cron/summary" ~body:"{}" () in
      check_error 405 "method not allowed" response;
      Alcotest.(check (option string)) "summary GET only" (Some "GET") (header response "allow");
      let response = request "PUT" "/api/cron/runs" ~body:"{}" () in
      check_error 405 "method not allowed" response;
      Alcotest.(check (option string))
        "runs GET and POST" (Some "GET, POST") (header response "allow"))

(* ------------------------------------------------------------------ *)

let public_factory () =
  let tmp_dir = Filename.temp_file "sundial-pub-factory-" "" in
  Sys.remove tmp_dir;
  Unix.mkdir tmp_dir 0o755;
  let out_path = Filename.concat (Filename.concat tmp_dir "data") "factory-live.json" in
  let calls = ref 0 in
  let mem = Obs_db.make_memory_backend () in
  let counting_backend =
    { mem with
      Obs_db.latest_public_factory =
        (fun () ->
          incr calls;
          mem.Obs_db.latest_public_factory ()) }
  in
  Fun.protect
    ~finally:(fun () ->
      (try Sys.remove out_path with _ -> ());
      (try Unix.rmdir (Filename.dirname out_path) with _ -> ());
      (try Unix.rmdir tmp_dir with _ -> ()))
    (fun () ->
      with_server
        ~cfg:(config ~public_factory_out:out_path ~public_factory_cache_seconds:60 ())
        counting_backend
        (fun env ~sw ~port ->
          let r0 = raw_request ~env ~sw ~port ~meth:"GET" ~path:"/api/public/factory" () in
          Alcotest.(check int) "empty 200" 200 r0.status;
          Alcotest.(check (option string))
            "cache-control public" (Some "public, max-age=60")
            (header r0 "cache-control");
          let j0 = Yojson.Safe.from_string r0.body in
          let open Yojson.Safe.Util in
          Alcotest.(check bool) "ok true" true (j0 |> member "ok" |> to_bool);
          Alcotest.(check bool) "snapshot null" true (j0 |> member "snapshot" = `Null);
          Alcotest.(check int) "initial db read count" 1 !calls;
          let body =
            {|{"box":"laptop-a","events":[{"id":"fl-1","occurred_at":"2026-12-01T00:00:00Z","kind":"factory-live","snapshot":{"velocity":{"commits_24h":17}}}]}|}
          in
          let r1 =
            raw_request ~env ~sw ~port ~meth:"POST" ~path:"/api/logs"
              ~headers:[ ("Authorization", "Bearer unit-test-token");
                         ("Content-Type", "application/json") ]
              ~body ()
          in
          Alcotest.(check int) "ingest 200" 200 r1.status;
          Alcotest.(check bool) "static json materialized on ingest" true
            (Sys.file_exists out_path);
          let on_disk =
            In_channel.with_open_bin out_path In_channel.input_all
            |> Yojson.Safe.from_string
          in
          Alcotest.(check int) "on-disk commits_24h" 17
            (on_disk |> member "snapshot" |> member "velocity" |> member "commits_24h" |> to_int);
          let calls_after_ingest = !calls in
          List.iter
            (fun path ->
              let r = raw_request ~env ~sw ~port ~meth:"GET" ~path () in
              Alcotest.(check int) ("public 200 " ^ path) 200 r.status;
              let j = Yojson.Safe.from_string r.body in
              Alcotest.(check string) "box" "laptop-a" (j |> member "box" |> to_string);
              Alcotest.(check int) "commits_24h" 17
                (j |> member "snapshot" |> member "velocity" |> member "commits_24h" |> to_int);
              Alcotest.(check int) "log_events_stored" 1
                (j |> member "archive" |> member "log_events_stored" |> to_int))
            [ "/api/public/factory"; "/api/logs/public/factory" ];
          Alcotest.(check int) "GETs served from cache without extra DB reads"
            calls_after_ingest !calls;
          (* Older replay does not overwrite the newer snapshot. *)
          let older =
            {|{"box":"laptop-a","events":[{"id":"fl-0","occurred_at":"2026-11-30T00:00:00Z","kind":"factory-live","snapshot":{"velocity":{"commits_24h":3}}}]}|}
          in
          let r2 =
            raw_request ~env ~sw ~port ~meth:"POST" ~path:"/api/logs"
              ~headers:[ ("Authorization", "Bearer unit-test-token");
                         ("Content-Type", "application/json") ]
              ~body:older ()
          in
          Alcotest.(check int) "older replay 200" 200 r2.status;
          let r3 = raw_request ~env ~sw ~port ~meth:"GET" ~path:"/api/public/factory" () in
          let j3 = Yojson.Safe.from_string r3.body in
          Alcotest.(check int) "newer snapshot preserved" 17
            (j3 |> member "snapshot" |> member "velocity" |> member "commits_24h" |> to_int)))

let () =
  Alcotest.run "obs_server"
    [ ( "health",
        [ Alcotest.test_case "both paths" `Quick health_paths;
          Alcotest.test_case "unavailable" `Quick health_unavailable;
          Alcotest.test_case "ping raises" `Quick health_ping_raises ] );
      ( "ingest",
        [ Alcotest.test_case "logs counts and idempotency" `Quick logs_counts;
          Alcotest.test_case "sessions counts" `Quick sessions_counts;
          Alcotest.test_case "cron writes" `Quick cron_writes;
          Alcotest.test_case "heartbeat skew" `Quick heartbeat_skew ] );
      ( "auth",
        [ Alcotest.test_case "bearer matrix" `Quick auth_matrix;
          Alcotest.test_case "box confinement" `Quick box_confinement;
          Alcotest.test_case "empty bearer" `Quick empty_bearer_never_matches_an_empty_digest ] );
      ( "reads",
        [ Alcotest.test_case "confinement" `Quick read_confinement;
          Alcotest.test_case "filters" `Quick read_filters;
          Alcotest.test_case "requires auth" `Quick read_requires_auth;
          Alcotest.test_case "limit bounds" `Quick read_limit_bounds ] );
      ("maintenance", [ Alcotest.test_case "admin only" `Quick maintenance_admin_only ]);
      ( "framing",
        [ Alcotest.test_case "validation" `Quick validation_matrix;
          Alcotest.test_case "content and length" `Quick framing_matrix;
          Alcotest.test_case "database errors" `Quick database_errors ] );
      ("routing", [ Alcotest.test_case "methods and 404" `Quick routing ]);
      ("public", [ Alcotest.test_case "public factory snapshot" `Quick public_factory ]) ]
