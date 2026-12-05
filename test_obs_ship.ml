(* Box-side shipper and daemon retention tests.

   Hermetic by default: no fork, no listening socket. The one end-to-end
   pass starts an httpun-eio stub on 127.0.0.1 and is gated behind
   SUNDIAL_OBS_SHIP_E2E=1, mirroring the opt-in PostgreSQL test. *)

let base_dir =
  Filename.concat (Filename.get_temp_dir_name ())
    (Printf.sprintf "pp-cron-ship-%d" (Unix.getpid ()))

let rec mkdir_p path =
  if path <> "" && path <> "/" && not (Sys.file_exists path) then begin
    mkdir_p (Filename.dirname path);
    try Unix.mkdir path 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
  end

let fresh name =
  let d = Filename.concat base_dir name in
  mkdir_p d;
  d

let write_file path content =
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let read_file_exn path =
  match Spec.read_file path with Ok s -> s | Error m -> Alcotest.fail m

let has_sub hay needle =
  let nl = String.length needle and hl = String.length hay in
  let rec go i =
    i + nl <= hl && (String.sub hay i nl = needle || go (i + 1))
  in
  nl = 0 || go 0

let now = 1_800_000_000.

let job_sexp name =
  Printf.sprintf
    {|(job "%s"
  (schedule "*/5 * * * *")
  (tz "UTC")
  (cmd "/bin/true")
  (timeout 60)
  (heartbeat 300))|}
    name

let make_record run_id =
  let start =
    Spec.begin_run ~box:"box" ~job:"j" ~occurrence:1_700_000_000.
      ~now:1_700_000_000. ~attempt:1 ~run_id ()
  in
  Spec.finish_run ~start `Ok ~finished:1_700_000_005. ~exit:0 ()

let dummy_cfg state_dir : Shipper.config =
  { state_dir;
    box = "box";
    central = "http://127.0.0.1:9";
    token = "test-token";
    poll_interval = 5. }

(* ------------------------------------------------------------------ *)
(* Gate A9: prune runs/ and never touch outbox/                        *)
(* ------------------------------------------------------------------ *)

let test_prune () =
  let state_dir = fresh "prune" in
  let runs = Filename.concat state_dir "runs" in
  let outbox = Filename.concat state_dir "outbox" in
  mkdir_p runs;
  mkdir_p outbox;
  let old = Filename.concat runs "old.run" in
  let fresh_run = Filename.concat runs "fresh.run" in
  let keep = Filename.concat outbox "keep.run" in
  write_file old "old";
  write_file fresh_run "fresh";
  write_file keep "unsent";
  let day = 86400. in
  let t_old = now -. (40. *. day) in
  let t_fresh = now -. day in
  Unix.utimes old t_old t_old;
  Unix.utimes keep t_old t_old;
  Unix.utimes fresh_run t_fresh t_fresh;
  let pruned = Daemon.prune_local_runs ~state_dir ~now ~retention_days:30 in
  Alcotest.(check int) "one old run pruned" 1 pruned;
  Alcotest.(check bool) "old run removed" false (Sys.file_exists old);
  Alcotest.(check bool) "fresh run kept" true (Sys.file_exists fresh_run);
  Alcotest.(check bool) "unsent outbox row untouched" true (Sys.file_exists keep)

(* ------------------------------------------------------------------ *)
(* SIGHUP reload rewrites the schedule snapshot                        *)
(* ------------------------------------------------------------------ *)

let test_snapshot_reload () =
  let state_dir = fresh "snap" in
  let jobs_dir = fresh "snap-jobs" in
  write_file (Filename.concat jobs_dir "a.sexp") (job_sexp "joba");
  let ordered =
    match Daemon.load_job_table jobs_dir with
    | Ok o -> o
    | Error errs -> Alcotest.fail (String.concat "; " errs)
  in
  let jobs = Hashtbl.create 17 in
  List.iter
    (fun e ->
      let (j : Spec.job) = e.Daemon.job in
      Hashtbl.replace jobs j.Spec.name e)
    ordered;
  let cfg : Daemon.config =
    { Daemon.jobs_dir;
      state_dir;
      box = "box";
      fire_now = [];
      max_ticks = None;
      central = None;
      token_file = None;
      retention_days = 30;
      log_file = None;
      doas_conf = None;
      daemon_user = Deploy.default_daemon_user;
      require_unprivileged = false }
  in
  let state =
    Daemon.make_state ~cfg ~now ~jobs ~ordered ~last_fired:(Hashtbl.create 17)
  in
  Daemon.write_jobs_snapshot ~state_dir ~box:"box" state.Daemon.ordered_jobs;
  let snap = Filename.concat state_dir "jobs-snapshot.json" in
  Alcotest.(check bool) "initial snapshot names joba" true
    (has_sub (read_file_exn snap) "\"job\":\"joba\"");
  Sys.remove (Filename.concat jobs_dir "a.sexp");
  write_file (Filename.concat jobs_dir "b.sexp") (job_sexp "jobb");
  Daemon.reload_jobs ~now state;
  let after = read_file_exn snap in
  Alcotest.(check bool) "reload snapshot names jobb" true
    (has_sub after "\"jobb\"");
  Alcotest.(check bool) "reload snapshot drops joba" false
    (has_sub after "\"joba\"");
  match Yojson.Safe.from_string after with
  | `Assoc fields -> (
    (match List.assoc_opt "box" fields with
     | Some (`String "box") -> ()
     | _ -> Alcotest.fail "snapshot box");
    match List.assoc_opt "jobs" fields with
    | Some (`List [ `Assoc j ]) -> (
      match List.assoc_opt "job" j with
      | Some (`String "jobb") -> ()
      | _ -> Alcotest.fail "snapshot job name")
    | _ -> Alcotest.fail "snapshot has exactly one job")
  | _ -> Alcotest.fail "snapshot is a JSON object"

(* ------------------------------------------------------------------ *)
(* Batch selection is oldest-first and capped at 200                    *)
(* ------------------------------------------------------------------ *)

let test_batch () =
  let make_entry i =
    let run : Spec.run =
      { Spec.box = "box";
        run_id = Printf.sprintf "R%03d" i;
        job = "j";
        occurrence = float_of_int i;
        started = float_of_int i;
        finished = None;
        exit = None;
        signal = None;
        verdict = `Ok;
        attempt = 1;
        log_tail = "";
        evidence = "" }
    in
    { Shipper.file = Printf.sprintf "/nonexistent/R%03d.run" i;
      run;
      created_at = float_of_int i }
  in
  let entries = List.init 205 make_entry in
  let attempts = Hashtbl.create 17 in
  let batch = Shipper.select_batch ~attempts entries in
  Alcotest.(check int) "batch capped at 200" 200 (List.length batch);
  (match batch with
   | first :: _ ->
     Alcotest.(check string) "oldest first" "R000" first.Outbox.run_id
   | [] -> Alcotest.fail "empty batch");
  match List.rev batch with
  | last :: _ ->
    Alcotest.(check string) "200th is R199" "R199" last.Outbox.run_id
  | [] -> Alcotest.fail "empty batch"

(* ------------------------------------------------------------------ *)
(* A malformed .run is dead-lettered before any HTTP                    *)
(* ------------------------------------------------------------------ *)

let test_malformed () =
  let state_dir = fresh "malformed" in
  let outbox = Filename.concat state_dir "outbox" in
  mkdir_p outbox;
  let bad = Filename.concat outbox "bad.run" in
  write_file bad "not a record";
  let cfg = dummy_cfg state_dir in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let st = Shipper.initial_status cfg in
  let result = Shipper.drain_outbox ~env ~sw ~cfg ~st ~now in
  Alcotest.(check bool) "no post for a malformed file" true (result = `Done);
  Alcotest.(check bool) "file left the outbox" false (Sys.file_exists bad);
  let dead = Filename.concat state_dir "dead_letter/bad.run" in
  Alcotest.(check bool) "file moved to dead_letter" true (Sys.file_exists dead);
  Alcotest.(check bool) "reason written" true
    (Sys.file_exists (dead ^ ".reason"));
  Alcotest.(check int) "dead letter counted" 1 st.Shipper.st_dead_letter

(* ------------------------------------------------------------------ *)
(* Outcomes: only 2xx deletes; 5xx backs off; three 4xx dead-letters    *)
(* ------------------------------------------------------------------ *)

let test_decisions () =
  let state_dir = fresh "decisions" in
  let outbox = Filename.concat state_dir "outbox" in
  mkdir_p outbox;
  let cfg = dummy_cfg state_dir in
  let st = Shipper.initial_status cfg in
  let attempts = Hashtbl.create 17 in
  let mk run_id =
    let r = make_record run_id in
    let file = Filename.concat outbox (run_id ^ ".run") in
    Spec.write_record_file file r;
    ({ Shipper.file; run = r; created_at = 1_700_000_000. }, file)
  in
  let ok_entry, ok_file = mk "OK" in
  let backoff =
    Shipper.apply_decisions ~state_dir ~st ~attempts [ ok_entry ] `Ok
  in
  Alcotest.(check (float 1e-9)) "2xx has no backoff" 0. backoff;
  Alcotest.(check bool) "2xx deletes" false (Sys.file_exists ok_file);
  let srv_entry, srv_file = mk "SRV" in
  let backoff =
    Shipper.apply_decisions ~state_dir ~st ~attempts [ srv_entry ]
      (`Server_error 503)
  in
  Alcotest.(check bool) "5xx backs off" true (backoff > 0.);
  Alcotest.(check bool) "5xx keeps the file" true (Sys.file_exists srv_file);
  (match Hashtbl.find_opt attempts "SRV" with
   | Some a -> Alcotest.(check int) "5xx attempt counted" 1 a.Shipper.total
   | None -> Alcotest.fail "5xx attempts missing");
  let cli_entry, cli_file = mk "CLI" in
  ignore
    (Shipper.apply_decisions ~state_dir ~st ~attempts [ cli_entry ]
       (`Client_error 400));
  Alcotest.(check bool) "first 4xx keeps the file" true
    (Sys.file_exists cli_file);
  ignore
    (Shipper.apply_decisions ~state_dir ~st ~attempts [ cli_entry ]
       (`Client_error 400));
  Alcotest.(check bool) "second 4xx keeps the file" true
    (Sys.file_exists cli_file);
  ignore
    (Shipper.apply_decisions ~state_dir ~st ~attempts [ cli_entry ]
       (`Client_error 400));
  Alcotest.(check bool) "third 4xx removes the file" false
    (Sys.file_exists cli_file);
  let dead = Filename.concat state_dir "dead_letter/CLI.run" in
  Alcotest.(check bool) "third 4xx dead-letters" true (Sys.file_exists dead);
  Alcotest.(check bool) "dead-letter reason" true
    (Sys.file_exists (dead ^ ".reason"));
  Alcotest.(check bool) "dead-letter attempts cleared" true
    (Hashtbl.find_opt attempts "CLI" = None);
  Alcotest.(check int) "one dead letter" 1 st.Shipper.st_dead_letter

(* ------------------------------------------------------------------ *)
(* Opt-in end-to-end pass against an in-process httpun-eio stub         *)
(* ------------------------------------------------------------------ *)

let respond reqd status body =
  let headers =
    Httpun.Headers.of_list [ ("content-type", "application/json") ]
  in
  let response = Httpun.Response.create ~headers status in
  Httpun.Reqd.respond_with_string reqd response body

let start_stub ~sw ~env ~paths ~runs_status =
  let net = Eio.Stdenv.net env in
  let socket =
    Eio.Net.listen ~reuse_addr:true ~reuse_port:false ~backlog:8 ~sw net
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr socket with `Tcp (_, p) -> p | _ -> 0
  in
  let request_handler _sa (g : Httpun.Reqd.t Gluten.reqd) =
    let reqd = g.Gluten.reqd in
    let req = Httpun.Reqd.request reqd in
    let path = req.Httpun.Request.target in
    paths := path :: !paths;
    let body = Httpun.Reqd.request_body reqd in
    let rec read () =
      Httpun.Body.Reader.schedule_read body
        ~on_eof:(fun () ->
          let status =
            if path = "/api/cron/runs" then
              if !runs_status = 200 then `OK else `Internal_server_error
            else `OK
          in
          respond reqd status "{}")
        ~on_read:(fun _bs ~off:_ ~len:_ -> read ())
    in
    read ()
  in
  let error_handler _sa ?request:_ _err respond_writer =
    let body = "error" in
    let w =
      respond_writer
        (Httpun.Headers.of_list
           [ ("content-length", string_of_int (String.length body)) ])
    in
    Httpun.Body.Writer.write_string w body;
    Httpun.Body.Writer.close w
  in
  let conn_handler =
    Httpun_eio.Server.create_connection_handler ~request_handler
      ~error_handler ~sw
  in
  (* A daemon fiber: the switch cancels it once the test body is done, so a
     client test never waits on the accept loop. Each connection is handled
     to completion before the next accept. *)
  let accept_loop () =
    let rec loop () =
      let flow, addr = Eio.Net.accept ~sw socket in
      Fun.protect
        ~finally:(fun () -> try Eio.Flow.close flow with _ -> ())
        (fun () -> try conn_handler addr flow with _ -> ());
      loop ()
    in
    try loop () with Eio.Cancel.Cancelled _ -> `Stop_daemon
  in
  Eio.Fiber.fork_daemon ~sw accept_loop;
  port

let test_e2e () =
  if Sys.getenv_opt "SUNDIAL_OBS_SHIP_E2E" <> Some "1" then
    Printf.printf "SKIP test_e2e (set SUNDIAL_OBS_SHIP_E2E=1)\n%!"
  else begin
    let state_dir = fresh "e2e" in
    let outbox = Filename.concat state_dir "outbox" in
    mkdir_p outbox;
    write_file
      (Filename.concat state_dir "jobs-snapshot.json")
      {|{"box":"box","jobs":[]}|};
    write_file
      (Filename.concat state_dir "heartbeat.json")
      {|{"box":"box","ts":1700000000,"uptime_s":1,"jobs_loaded":0,"pending_outbox":1,"in_flight":0}|};
    Spec.write_record outbox (make_record "E2E1");
    Eio_main.run @@ fun env ->
    Eio.Switch.run @@ fun sw ->
    let paths = ref [] and runs_status = ref 500 in
    let port = start_stub ~sw ~env ~paths ~runs_status in
    let cfg : Shipper.config =
      { state_dir;
        box = "box";
        central = Printf.sprintf "http://127.0.0.1:%d" port;
        token = "test-token";
        poll_interval = 5. }
    in
    ignore
      (Shipper.ship_once ~env ~sw ~now:1_800_000_000.
         ~force_heartbeat:true cfg);
    Alcotest.(check bool) "snapshot posted" true
      (List.mem "/api/cron/jobs" !paths);
    Alcotest.(check bool) "heartbeat posted" true
      (List.mem "/api/cron/heartbeat" !paths);
    Alcotest.(check bool) "runs batch posted" true
      (List.mem "/api/cron/runs" !paths);
    Alcotest.(check bool) "5xx keeps outbox file" true
      (Sys.file_exists (Filename.concat outbox "E2E1.run"));
    let status =
      Yojson.Safe.from_string
        (read_file_exn (Filename.concat state_dir "shipper-status.json"))
    in
    (match status with
     | `Assoc fields -> (
       match List.assoc_opt "state" fields with
       | Some (`String "backoff") -> ()
       | _ -> Alcotest.fail "status reports backoff after 5xx")
     | _ -> Alcotest.fail "status is an object");
    paths := [];
    runs_status := 200;
    ignore
      (Shipper.ship_once ~env ~sw ~now:1_800_000_060.
         ~force_heartbeat:false cfg);
    Alcotest.(check bool) "2xx removes outbox file" false
      (Sys.file_exists (Filename.concat outbox "E2E1.run"));
    Alcotest.(check bool) "runs retried after 5xx" true
      (List.mem "/api/cron/runs" !paths);
    Alcotest.(check bool) "snapshot not reposted unchanged" false
      (List.mem "/api/cron/jobs" !paths)
  end

let () =
  Alcotest.run "obs_ship"
    [ ( "ship",
        [ Alcotest.test_case "A9 prune keeps outbox" `Quick test_prune;
          Alcotest.test_case "SIGHUP reload rewrites snapshot" `Quick
            test_snapshot_reload;
          Alcotest.test_case "batch is oldest-first and capped" `Quick
            test_batch;
          Alcotest.test_case "malformed file dead-letters" `Quick
            test_malformed;
          Alcotest.test_case "2xx only delete; backoff; 3x4xx" `Quick
            test_decisions;
          Alcotest.test_case "ship_once end-to-end" `Quick test_e2e ] ) ]
