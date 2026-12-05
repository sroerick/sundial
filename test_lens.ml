(* Tests for sundial/pp-cron.borg#lens:
   - Pure read-only projection of cron_runs into PP prims (space series, own type)
   - Per-run and per-day granularities, deterministic hashes, central missing rows
   - Read-only filespun materialization (mode 0444) and tamper-evidence verification
   - HTTP GET /api/cron/lens: auth, box confinement, filters, strict 405 on writes
   - CLI `pp-cron lens`: read-only store projection without touching outbox
   - Structural isolation (lens library does not link daemon/exec/shipper/outbox)
     and borg section pin. *)

let base = 1_700_000_000.

let rec rm_rf path =
  if Sys.file_exists path then
    match (Unix.lstat path).Unix.st_kind with
    | Unix.S_DIR ->
      Array.iter (fun n -> rm_rf (Filename.concat path n)) (Sys.readdir path);
      Unix.rmdir path
    | _ ->
      (try Unix.chmod path 0o600 with _ -> ());
      Unix.unlink path

let with_temp_dir prefix f =
  let dir =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "%s-%d-%d" prefix (Unix.getpid ()) (Random.bits ()))
  in
  Unix.mkdir dir 0o755;
  Fun.protect ~finally:(fun () -> rm_rf dir) (fun () -> f dir)

let read_file path =
  match Spec.read_file path with
  | Ok s -> s
  | Error m -> Alcotest.failf "cannot read %s: %s" path m

let has_sub hay needle =
  let nl = String.length needle and hl = String.length hay in
  let rec go i =
    i + nl <= hl && (String.sub hay i nl = needle || go (i + 1))
  in
  nl = 0 || go 0

let sample_row ?(box = "gregor") ?(run_id = "01RUNA") ?(job = "acme-renew")
    ?(occurrence = base) ?(verdict : Obs_db.verdict = `Ok) ?failure_class
    ?(attempt = 1) ?(log_tail = "ok\n") () : Obs_db.run_row =
  { Obs_db.box;
    run_id;
    job;
    occurrence;
    started = occurrence +. 1.;
    finished = if verdict = `Missing then None else Some (occurrence +. 3.);
    exit_code = (match verdict with `Ok -> Some 0 | `Failed -> Some 1 | _ -> None);
    signal = None;
    verdict;
    failure_class;
    attempt;
    log_tail;
    log_bytes = Some (Int64.of_int (String.length log_tail));
    evidence = "ev-" ^ run_id;
    received_at = occurrence +. 5. }

(* ------------------------------------------------------------------ *)
(* Pure projection unit tests                                          *)
(* ------------------------------------------------------------------ *)

let test_project_runs_shape () =
  let r1 = sample_row ~box:"gregor" ~run_id:"01RUN1" ~occurrence:base ~verdict:`Ok () in
  let r2 =
    sample_row ~box:"gregor" ~run_id:"01RUN2" ~occurrence:(base +. 3600.)
      ~verdict:`Missing ~log_tail:"" ()
  in
  let proj = Lens.project_runs ~space:"ops" ~granularity:Lens.Run [ r1; r2 ] in
  Alcotest.(check string) "schema" "sundial.lens/1" proj.schema;
  Alcotest.(check bool) "read_only" true proj.read_only;
  Alcotest.(check bool) "sync_participant is false" false proj.sync_participant;
  Alcotest.(check string) "authority" "central" proj.authority;
  Alcotest.(check string) "space" "ops" proj.space;
  Alcotest.(check string) "own prim type" "cron_run" proj.prim_type;
  Alcotest.(check int) "two prims" 2 (List.length proj.prims);
  let p_latest = List.hd proj.prims in
  Alcotest.(check string) "newest occurrence first" "lens.ops.cron_run.gregor.01RUN2"
    p_latest.path;
  Alcotest.(check string) "kind is datum" "datum" p_latest.kind;
  Alcotest.(check bool) "prim read_only" true p_latest.read_only;
  Alcotest.(check bool) "prim not sync participant" false p_latest.sync_participant;
  Alcotest.(check int) "sha256 hex digest" 64 (String.length p_latest.hash);
  let p_older = List.nth proj.prims 1 in
  Alcotest.(check bool) "distinct hashes for distinct bodies" true
    (p_latest.hash <> p_older.hash);
  let json = Lens.to_json proj in
  Alcotest.(check bool) "json ok" true Yojson.Safe.Util.(json |> member "ok" |> to_bool);
  Alcotest.(check bool) "json read_only" true
    Yojson.Safe.Util.(json |> member "read_only" |> to_bool);
  Alcotest.(check bool) "json sync_participant" false
    Yojson.Safe.Util.(json |> member "sync_participant" |> to_bool);
  Alcotest.(check int) "json count" 2 Yojson.Safe.Util.(json |> member "count" |> to_int)

let test_project_day_granularity () =
  let day1 = 1_700_006_400. in (* 2023-11-15T00:00:00Z *)
  let rows =
    [ sample_row ~box:"gregor" ~run_id:"R1" ~job:"j1" ~occurrence:(day1 +. 60.) ~verdict:`Ok ();
      sample_row ~box:"gregor" ~run_id:"R2" ~job:"j1" ~occurrence:(day1 +. 120.) ~verdict:`Failed ();
      sample_row ~box:"gregor" ~run_id:"R3" ~job:"j1" ~occurrence:(day1 +. 180.) ~verdict:`Missing ();
      sample_row ~box:"gregor" ~run_id:"R4" ~job:"j1" ~occurrence:(day1 +. 86460.) ~verdict:`Timeout () ]
  in
  let proj = Lens.project_runs ~granularity:Lens.Day rows in
  Alcotest.(check int) "two day buckets" 2 (List.length proj.prims);
  let newest = List.hd proj.prims in
  Alcotest.(check bool) "newest day path" true
    (has_sub newest.path "lens.sundial.cron_run.day.gregor.j1.2023-11-16");
  let older = List.nth proj.prims 1 in
  Alcotest.(check bool) "older day path" true
    (has_sub older.path "lens.sundial.cron_run.day.gregor.j1.2023-11-15");
  let open Yojson.Safe.Util in
  Alcotest.(check int) "fired=2 (ok+failed, missing not counted as fired)" 2
    (older.body |> member "fired" |> to_int);
  Alcotest.(check int) "ok=1" 1 (older.body |> member "ok" |> to_int);
  Alcotest.(check int) "failed=1" 1 (older.body |> member "failed" |> to_int);
  Alcotest.(check int) "missing=1" 1 (older.body |> member "missing" |> to_int);
  Alcotest.(check string) "last_verdict=missing" "missing"
    (older.body |> member "last_verdict" |> to_string)

let test_validate_space_and_granularity () =
  Alcotest.(check bool) "valid space" true (Result.is_ok (Lens.validate_space "ops_1-a"));
  Alcotest.(check bool) "empty space rejected" true (Result.is_error (Lens.validate_space "  "));
  Alcotest.(check bool) "path traversal rejected" true (Result.is_error (Lens.validate_space "../etc"));
  Alcotest.(check bool) "leading dash rejected" true (Result.is_error (Lens.validate_space "-bad"));
  Alcotest.(check bool) "run ok" true (Lens.granularity_of_string "run" = Ok Lens.Run);
  Alcotest.(check bool) "day ok" true (Lens.granularity_of_string "DAY" = Ok Lens.Day);
  Alcotest.(check bool) "bad granularity rejected" true
    (Result.is_error (Lens.granularity_of_string "hour"))

let test_materialize_readonly_and_store_verify () =
  with_temp_dir "sundial-lens-mat" (fun dir ->
      let state = Filename.concat dir "state" in
      let runs = Filename.concat state "runs" in
      let outbox = Filename.concat state "outbox" in
      Unix.mkdir state 0o755;
      Unix.mkdir runs 0o755;
      Unix.mkdir outbox 0o755;
      let start =
        Spec.begin_run ~box:"gregor" ~job:"acme" ~occurrence:base ~now:(base +. 1.) ()
      in
      let r = Spec.finish_run ~start `Ok ~finished:(base +. 2.) ~exit:0 ~log_tail:"done\n" () in
      Spec.write_record runs r;
      (* Loading local store succeeds and leaves outbox empty *)
      let rows =
        match Lens.load_store_runs state with
        | Ok rs -> rs
        | Error errs -> Alcotest.failf "load_store_runs failed: %s" (String.concat "; " errs)
      in
      Alcotest.(check int) "one row loaded" 1 (List.length rows);
      Alcotest.(check int) "outbox untouched" 0 (Array.length (Sys.readdir outbox));
      (* Materialize read-only filespun snapshot *)
      let snap = Filename.concat dir "lens-snap" in
      let proj = Lens.project_runs rows in
      let files = Lens.materialize_readonly ~root:snap proj in
      Alcotest.(check int) "manifest + 1 prim file" 2 (List.length files);
      List.iter
        (fun f ->
           let perm = (Unix.stat f).Unix.st_perm land 0o777 in
           Alcotest.(check int) ("file is mode 0444: " ^ f) 0o444 perm)
        files;
      (* Re-materializing over 0444 files AND a stale 0444 .tmp succeeds cleanly *)
      let manifest_tmp = Filename.concat snap "manifest.json.tmp" in
      let oc_tmp = open_out_bin manifest_tmp in
      output_string oc_tmp "stale";
      close_out oc_tmp;
      Unix.chmod manifest_tmp 0o444;
      let files2 = Lens.materialize_readonly ~root:snap proj in
      Alcotest.(check int) "re-materialized cleanly over 0444 and stale .tmp" 2
        (List.length files2);
      (* Tampering with stored .run record causes load_store_runs to refuse *)
      let rpath = Spec.record_path runs r.run_id in
      let tampered =
        let src = read_file rpath in
        let b = Bytes.of_string src in
        let idx = String.index src 'd' in
        Bytes.set b idx 'D';
        Bytes.to_string b
      in
      let oc = open_out_bin rpath in
      output_string oc tampered;
      close_out oc;
      match Lens.load_store_runs state with
      | Ok _ -> Alcotest.fail "tampered run record must be refused by Lens.load_store_runs"
      | Error _ -> ())

(* ------------------------------------------------------------------ *)
(* HTTP integration tests for GET /api/cron/lens                       *)
(* ------------------------------------------------------------------ *)

type response = { status : int; headers : (string * string) list; body : string }

let header response name =
  let lower = String.lowercase_ascii name in
  List.find_map
    (fun (key, value) ->
       if String.lowercase_ascii key = lower then Some value else None)
    response.headers

exception Stop_server

let with_server ~token ~boxes backend f =
  Eio_main.run (fun env ->
      try
        Eio.Switch.run (fun sw ->
            let cfg : Obs_config.t =
              { Obs_config.database_url = "postgresql://not-used";
                token;
                bind_host = "127.0.0.1";
                bind_port = 0;
                db_timeout_seconds = 5;
                run_retention_days = 90;
                heartbeat_retention_days = 14;
                box_token_hashes = boxes;
                public_factory_out = None;
                public_factory_cache_seconds = 0 }
            in
            let t =
              Server.create ~config:cfg ~backend ~now:(fun () -> base +. 600.)
                ~maintenance:false ()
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

let raw_request ~env ~sw ~port ~meth ~path ?(headers = []) ?(body = "") () =
  let flow =
    Eio.Net.connect ~sw (Eio.Stdenv.net env)
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
  in
  let buf = Buffer.create 256 in
  Buffer.add_string buf
    (Printf.sprintf "%s %s HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nConnection: close\r\n"
       meth path port);
  List.iter (fun (k, v) -> Buffer.add_string buf (Printf.sprintf "%s: %s\r\n" k v)) headers;
  if body <> "" then
    Buffer.add_string buf (Printf.sprintf "Content-Length: %d\r\n" (String.length body));
  Buffer.add_string buf "\r\n";
  Buffer.add_string buf body;
  Eio.Flow.copy_string (Buffer.contents buf) flow;
  let reader = Eio.Buf_read.of_flow ~max_size:(4 * 1024 * 1024) flow in
  let status_line = Eio.Buf_read.line reader in
  let status =
    match String.split_on_char ' ' status_line with
    | _ :: code :: _ -> int_of_string code
    | _ -> Alcotest.failf "bad status line %S" status_line
  in
  let rec read_hdrs acc =
    let line = Eio.Buf_read.line reader in
    if String.trim line = "" then List.rev acc
    else
      match String.index_opt line ':' with
      | Some i ->
        read_hdrs
          (( String.trim (String.sub line 0 i),
             String.trim (String.sub line (i + 1) (String.length line - i - 1)) )
           :: acc)
      | None -> read_hdrs acc
  in
  let headers = read_hdrs [] in
  let body =
    match header { status; headers; body = "" } "content-length" with
    | Some v -> Eio.Buf_read.take (int_of_string (String.trim v)) reader
    | None -> Eio.Buf_read.take_all reader
  in
  Eio.Flow.close flow;
  { status; headers; body }

let test_http_lens_readonly_and_confinement () =
  let backend = Obs_db.make_memory_backend ~clock:(fun () -> base +. 10.) () in
  ignore
    (backend.Obs_db.upsert_cron_runs "gregor"
       [ { Wire.run_id = "01GR1"; job = "acme"; occurrence = base;
           started = base +. 1.; finished = Some (base +. 2.);
           exit_code = Some 0; signal = None; verdict = `Ok;
           failure_class = None; attempt = 1; log_tail = "ok";
           log_bytes = Some 2L; evidence = "ev1" } ]);
  ignore
    (backend.Obs_db.upsert_cron_runs "wyo"
       [ { Wire.run_id = "01WY1"; job = "sync"; occurrence = base +. 60.;
           started = base +. 61.; finished = Some (base +. 62.);
           exit_code = Some 1; signal = None; verdict = `Failed;
           failure_class = Some "exit 1"; attempt = 1; log_tail = "boom";
           log_bytes = Some 4L; evidence = "ev2" } ]);
  let admin = "admin-tok" in
  let gregor_tok = "gregor-tok" in
  let boxes = [ ("gregor", Obs_config.sha256_hex gregor_tok) ] in
  with_server ~token:admin ~boxes backend (fun env ~sw ~port ->
      let auth t = [ ("Authorization", "Bearer " ^ t) ] in
      (* Unauthenticated is 401 *)
      let r_unauth = raw_request ~env ~sw ~port ~meth:"GET" ~path:"/api/cron/lens" () in
      Alcotest.(check int) "401 without bearer" 401 r_unauth.status;

      (* Strictly read-only: POST, PUT, DELETE all return 405 with Allow: GET *)
      List.iter
        (fun meth ->
           let r =
             raw_request ~env ~sw ~port ~meth ~path:"/api/cron/lens"
               ~headers:(("Content-Type", "application/json") :: auth admin)
               ~body:{|{"box":"gregor","runs":[]}|} ()
           in
           Alcotest.(check int) (meth ^ " returns 405") 405 r.status;
           Alcotest.(check (option string)) (meth ^ " Allow: GET") (Some "GET")
             (header r "allow"))
        [ "POST"; "PUT"; "DELETE" ];

      (* Admin GET projects both boxes *)
      let r_all =
        raw_request ~env ~sw ~port ~meth:"GET"
          ~path:"/api/cron/lens?space=board&granularity=run"
          ~headers:(auth admin) ()
      in
      Alcotest.(check int) "200 ok" 200 r_all.status;
      let j = Yojson.Safe.from_string r_all.body in
      let open Yojson.Safe.Util in
      Alcotest.(check string) "schema" "sundial.lens/1" (j |> member "schema" |> to_string);
      Alcotest.(check bool) "read_only" true (j |> member "read_only" |> to_bool);
      Alcotest.(check bool) "sync_participant" false
        (j |> member "sync_participant" |> to_bool);
      Alcotest.(check string) "space" "board" (j |> member "space" |> to_string);
      Alcotest.(check int) "2 prims" 2 (j |> member "count" |> to_int);

      (* Day granularity works via HTTP *)
      let r_day =
        raw_request ~env ~sw ~port ~meth:"GET"
          ~path:"/api/cron/lens?granularity=day&verdict=failed"
          ~headers:(auth admin) ()
      in
      Alcotest.(check int) "200 day" 200 r_day.status;
      let jd = Yojson.Safe.from_string r_day.body in
      Alcotest.(check string) "granularity=day" "day"
        (jd |> member "granularity" |> to_string);
      Alcotest.(check int) "1 failed day bucket" 1 (jd |> member "count" |> to_int);

      (* Bad params -> 400 *)
      let r_bad_space =
        raw_request ~env ~sw ~port ~meth:"GET"
          ~path:"/api/cron/lens?space=../bad"
          ~headers:(auth admin) ()
      in
      Alcotest.(check int) "400 bad space" 400 r_bad_space.status;
      let r_bad_gran =
        raw_request ~env ~sw ~port ~meth:"GET"
          ~path:"/api/cron/lens?granularity=minute"
          ~headers:(auth admin) ()
      in
      Alcotest.(check int) "400 bad granularity" 400 r_bad_gran.status;
      List.iter
        (fun bad_since ->
           let r_nf =
             raw_request ~env ~sw ~port ~meth:"GET"
               ~path:("/api/cron/lens?since=" ^ bad_since)
               ~headers:(auth admin) ()
           in
           Alcotest.(check int) ("400 non-finite since=" ^ bad_since) 400 r_nf.status)
        [ "nan"; "inf"; "-inf" ];

      (* Box token is confined to its own box; foreign box -> 403 *)
      let r_own =
        raw_request ~env ~sw ~port ~meth:"GET" ~path:"/api/cron/lens"
          ~headers:(auth gregor_tok) ()
      in
      Alcotest.(check int) "200 own box" 200 r_own.status;
      let j_own = Yojson.Safe.from_string r_own.body in
      Alcotest.(check int) "only gregor's 1 prim" 1 (j_own |> member "count" |> to_int);
      let r_foreign =
        raw_request ~env ~sw ~port ~meth:"GET" ~path:"/api/cron/lens?box=wyo"
          ~headers:(auth gregor_tok) ()
      in
      Alcotest.(check int) "403 foreign box" 403 r_foreign.status)

(* ------------------------------------------------------------------ *)
(* CLI `pp-cron lens`, structural isolation, and spec pin              *)
(* ------------------------------------------------------------------ *)

let test_cli_lens_and_isolation () =
  with_temp_dir "sundial-lens-cli" (fun dir ->
      let state = Filename.concat dir "state" in
      let runs = Filename.concat state "runs" in
      let outbox = Filename.concat state "outbox" in
      let out_json = Filename.concat dir "proj.json" in
      let mat_dir = Filename.concat dir "mat" in
      Unix.mkdir state 0o755;
      Unix.mkdir runs 0o755;
      Unix.mkdir outbox 0o755;
      let start =
        Spec.begin_run ~box:"gregor" ~job:"backup" ~occurrence:base ~now:(base +. 1.) ()
      in
      let r = Spec.finish_run ~start `Ok ~finished:(base +. 2.) ~exit:0 () in
      Spec.write_record runs r;
      let cmd =
        Printf.sprintf
          "./pp_cron.exe lens --store %s --space ops --granularity run --out %s --materialize %s >/dev/null"
          (Filename.quote state) (Filename.quote out_json) (Filename.quote mat_dir)
      in
      let rc = Sys.command cmd in
      Alcotest.(check int) "pp-cron lens exits 0" 0 rc;
      let j = Yojson.Safe.from_file out_json in
      let open Yojson.Safe.Util in
      Alcotest.(check bool) "cli read_only" true (j |> member "read_only" |> to_bool);
      Alcotest.(check bool) "cli sync_participant=false" false
        (j |> member "sync_participant" |> to_bool);
      Alcotest.(check int) "cli count=1" 1 (j |> member "count" |> to_int);
      Alcotest.(check int) "cli did not touch outbox" 0
        (Array.length (Sys.readdir outbox));
      Alcotest.(check bool) "manifest materialized" true
        (Sys.file_exists (Filename.concat mat_dir "manifest.json")));

  (* Structural isolation: parse the exact (library (name lens) ...) stanza
     from dune and verify its (libraries ...) list excludes daemon/exec/shipper/outbox *)
  let dune = read_file "dune" in
  let forms = Spec.parse_sexp "dune" dune in
  let lens_libs =
    List.find_map
      (function
        | Spec.List (Spec.Atom ("library", _) :: fields, _) ->
          let is_lens =
            List.exists
              (function
                | Spec.List ([ Spec.Atom ("name", _); Spec.Atom ("lens", _) ], _) ->
                  true
                | _ -> false)
              fields
          in
          if not is_lens then None
          else
            List.find_map
              (function
                | Spec.List (Spec.Atom ("libraries", _) :: libs, _) ->
                  Some
                    (List.filter_map
                       (function Spec.Atom (s, _) -> Some s | _ -> None)
                       libs)
                | _ -> None)
              fields
        | _ -> None)
      forms
  in
  let lens_libs =
    match lens_libs with
    | Some libs -> libs
    | None -> Alcotest.fail "(library (name lens) (libraries ...)) stanza missing in dune"
  in
  List.iter
    (fun forbidden ->
       Alcotest.(check bool) ("lens does not link " ^ forbidden) false
         (List.mem forbidden lens_libs))
    [ "daemon"; "exec"; "shipper"; "outbox" ];

  (* Spec pin *)
  let spec = read_file "pp-cron.borg" in
  Alcotest.(check bool) "lens subsection is implemented in pp-cron.borg" true
    (has_sub spec
       "(subsection lens\n   (doc \"PP sees cron_runs read-only through the lens; it is not a sync participant\")\n   (status implemented)")

let () =
  Random.self_init ();
  Alcotest.run "lens"
    [ ( "projection",
        [ Alcotest.test_case "run granularity shape and hashes" `Quick
            test_project_runs_shape;
          Alcotest.test_case "day granularity rollups" `Quick
            test_project_day_granularity;
          Alcotest.test_case "space and granularity validation" `Quick
            test_validate_space_and_granularity;
          Alcotest.test_case "materialize 0444 and tamper verify" `Quick
            test_materialize_readonly_and_store_verify ] );
      ( "http",
        [ Alcotest.test_case "GET /api/cron/lens read-only and confinement" `Quick
            test_http_lens_readonly_and_confinement ] );
      ( "cli-and-isolation",
        [ Alcotest.test_case "CLI lens, structural isolation, and spec pin" `Quick
            test_cli_lens_and_isolation ] ) ]
