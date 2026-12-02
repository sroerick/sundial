(* pp-cron command line: check, ingest, verify, run (scheduler daemon),
   status, ship (outbox shipper), serve (central receiver).

   Commands live in one table so a new subcommand is a table entry rather
   than another arm of a growing match. *)

let usage =
  "usage: pp-cron check [<jobs-dir>...]\n\
  \       pp-cron ingest <store-dir> <record-file>...\n\
  \       pp-cron verify <store-dir>\n\
  \       pp-cron run [--jobs DIR] [--state DIR] [--box ID] [--fire-now JOB]\n\
  \                   [--central URL] [--token-file FILE] [--retention-days N]\n\
\       pp-cron status [--state DIR]
\       pp-cron task-surface [--lane cards|borg|all] [--state S] [--project P]
\                           [--borg-dir DIR] [--ledger FILE] [--audit-dir DIR]
\                           [--requirements FILE] [--out FILE] [--ship]
\                           [--state-dir DIR]
\       pp-cron serve [--env-file FILE] [--apply-schema]
\       pp-cron materialize-factory [--env-file FILE] [--out PATH]
\       pp-cron ship [--state DIR] [--box ID] [--central URL]\n\
\                    [--token-file FILE] [--once]\n\
  \  (default jobs directory: /etc/pp-cron/jobs, or <state>/jobs)"

let default_state_dir () =
  match Sys.getenv_opt "SUNDIAL_STATE_ROOT" with
  | Some s when String.trim s <> "" -> String.trim s
  | _ ->
    let home = Option.value (Sys.getenv_opt "HOME") ~default:"." in
    Filename.concat
      (Filename.concat (Filename.concat home ".local") "share")
      "sundial"

let default_jobs_dir ~state_explicit ~state_dir =
  let state_jobs = Filename.concat state_dir "jobs" in
  if
    state_explicit
    || Option.is_some (Sys.getenv_opt "SUNDIAL_STATE_ROOT")
    || (not (Sys.file_exists "/etc/pp-cron/jobs")) && Sys.file_exists state_jobs
  then state_jobs
  else "/etc/pp-cron/jobs"

let trimmed_env name =
  match Sys.getenv_opt name with
  | Some s ->
    let s = String.trim s in
    if s = "" then None else Some s
  | None -> None

let env_int name default =
  match trimmed_env name with
  | Some s -> (
    match int_of_string_opt s with
    | Some n when n >= 0 -> n
    | _ -> default)
  | None -> default

let first_some a b = match a with Some _ -> a | None -> b

let parse_run_args args =
  let jobs = ref None and state = ref None and box = ref "" in
  let fire_now = ref [] in
  let central = ref None and token_file = ref None in
  let retention_days = ref (env_int "SUNDIAL_RETENTION_DAYS" 30) in
  let rec go = function
    | [] -> Ok ()
    | "--jobs" :: d :: rest ->
      jobs := Some d;
      go rest
    | "--state" :: d :: rest ->
      state := Some d;
      go rest
    | "--box" :: b :: rest ->
      box := b;
      go rest
    | "--fire-now" :: j :: rest ->
      fire_now := j :: !fire_now;
      go rest
    | "--central" :: u :: rest ->
      central := Some u;
      go rest
    | "--token-file" :: f :: rest ->
      token_file := Some f;
      go rest
    | "--retention-days" :: n :: rest -> (
      match int_of_string_opt n with
      | Some v when v >= 0 ->
        retention_days := v;
        go rest
      | _ ->
        Error "pp-cron run: --retention-days expects a non-negative integer")
    | flag :: _ -> Error ("pp-cron run: unknown or incomplete option " ^ flag)
  in
  match go args with
  | Error m -> Error m
  | Ok () ->
    let state_explicit = Option.is_some !state in
    let state_dir = Option.value !state ~default:(default_state_dir ()) in
    let jobs_dir =
      match !jobs with
      | Some d -> d
      | None -> default_jobs_dir ~state_explicit ~state_dir
    in
    let central = first_some !central (trimmed_env "SUNDIAL_CENTRAL_URL") in
    let token_file = first_some !token_file (trimmed_env "SUNDIAL_TOKEN_FILE") in
    if Option.is_some central && Option.is_none token_file then
      Error
        "pp-cron run: --token-file (or SUNDIAL_TOKEN_FILE) is required with \
         --central"
    else
      Ok
        { Daemon.jobs_dir;
          state_dir;
          box = !box;
          fire_now = List.rev !fire_now;
          max_ticks = None;
          central;
          token_file;
          retention_days = !retention_days }

let parse_status_args = function
  | [] -> Ok (default_state_dir ())
  | [ "--state"; d ] -> Ok d
  | flag :: _ -> Error ("pp-cron status: unknown or incomplete option " ^ flag)

let parse_serve_args args =
  let env_file = ref None and apply_schema = ref false in
  let rec go = function
    | [] -> Ok (!env_file, !apply_schema)
    | "--env-file" :: path :: rest ->
      env_file := Some path;
      go rest
    | "--apply-schema" :: rest ->
      apply_schema := true;
      go rest
    | flag :: _ -> Error ("pp-cron serve: unknown or incomplete option " ^ flag)
  in
  go args

let parse_ship_args args =
  let state = ref None and box = ref "" in
  let central = ref None and token_file = ref None and once = ref false in
  let rec go = function
    | [] -> Ok ()
    | "--state" :: d :: rest ->
      state := Some d;
      go rest
    | "--box" :: b :: rest ->
      box := b;
      go rest
    | "--central" :: u :: rest ->
      central := Some u;
      go rest
    | "--token-file" :: f :: rest ->
      token_file := Some f;
      go rest
    | "--once" :: rest ->
      once := true;
      go rest
    | flag :: _ -> Error ("pp-cron ship: unknown or incomplete option " ^ flag)
  in
  match go args with
  | Error m -> Error m
  | Ok () -> (
    let state_dir = Option.value !state ~default:(default_state_dir ()) in
    let central = first_some !central (trimmed_env "SUNDIAL_CENTRAL_URL") in
    let token_file = first_some !token_file (trimmed_env "SUNDIAL_TOKEN_FILE") in
    match (central, token_file) with
    | None, _ ->
      Error "pp-cron ship: --central (or SUNDIAL_CENTRAL_URL) is required"
    | Some _, None ->
      Error "pp-cron ship: --token-file (or SUNDIAL_TOKEN_FILE) is required"
    | Some central, Some token_file -> (
      match Spec.read_file token_file with
      | Error m -> Error ("pp-cron ship: cannot read token file: " ^ m)
      | Ok raw ->
        let token = String.trim raw in
        if token = "" then Error "pp-cron ship: token file is empty"
        else (
          match Daemon.resolve_box ~state_dir ~explicit:!box with
          | Error m -> Error ("pp-cron ship: " ^ m)
          | Ok box ->
            Ok
              ( Shipper.
                  { state_dir;
                    box;
                    central;
                    token;
                    poll_interval = Shipper.default_poll_interval },
                !once ))))

(* ------------------------------------------------------------------ *)
(* Commands                                                            *)
(* ------------------------------------------------------------------ *)

let cmd_check rest =
  let dirs = match rest with [] -> [ "/etc/pp-cron/jobs" ] | l -> l in
  let bad = ref false in
  List.iter
    (fun dir ->
      match Spec.check_dir dir with
      | Ok jobs -> Printf.printf "%s: %d job(s) ok\n" dir (List.length jobs)
      | Error errs ->
        bad := true;
        List.iter (fun e -> prerr_endline ("pp-cron: " ^ e)) errs)
    dirs;
  if !bad then 1 else 0

let cmd_ingest = function
  | [] ->
    prerr_endline usage;
    2
  | dir :: records ->
    let bad = ref false in
    List.iter
      (fun file ->
        match Spec.read_record file with
        | Error m ->
          bad := true;
          prerr_endline ("pp-cron: REJECTED record: " ^ m)
        | Ok r -> (
          match Spec.ingest dir r with
          | Ok () -> Printf.printf "stored run %s\n" r.Spec.run_id
          | Error _ -> bad := true))
      records;
    if !bad then 1 else 0

let cmd_verify = function
  | [ dir ] -> (
    match Spec.verify_store dir with
    | [] ->
      Printf.printf "%s: store ok, evidence matches\n" dir;
      0
    | errs ->
      List.iter (fun e -> prerr_endline ("pp-cron: " ^ e)) errs;
      1)
  | _ ->
    prerr_endline usage;
    2

let cmd_run rest =
  match parse_run_args rest with
  | Error m ->
    prerr_endline m;
    2
  | Ok cfg -> Daemon.run_daemon cfg

let cmd_status rest =
  match parse_status_args rest with
  | Error m ->
    prerr_endline m;
    2
  | Ok state_dir -> Daemon.status ~state_dir

let cmd_ship rest =
  match parse_ship_args rest with
  | Error m ->
    prerr_endline m;
    2
  | Ok (cfg, once) -> Shipper.run ~once cfg

let cmd_serve rest =
  match parse_serve_args rest with
  | Error m ->
    prerr_endline m;
    2
  | Ok (env_file, apply_schema) -> (
    let environ =
      match env_file with
      | None -> Ok None
      | Some path -> (
        match Obs_config.read_env_file path with
        | Ok env -> Ok (Some env)
        | Error m -> Error m)
    in
    match environ with
    | Error m ->
      prerr_endline ("pp-cron serve: " ^ m);
      2
    | Ok environ -> (
      match Obs_config.from_env ?environ () with
      | Error m ->
        prerr_endline ("pp-cron serve: " ^ m);
        2
      | Ok config -> (
        try
            ignore
              (Server.run ~apply_schema
                 ~task_surface:(Task_surface.sources_of_env ())
                 config);
          0
        with
        | Pg_wire.Connection_error _ ->
          prerr_endline "pp-cron serve: database connection failed";
          1
        | Pg_wire.Query_error _ ->
          prerr_endline "pp-cron serve: database operation failed";
          1
        | _ ->
          prerr_endline "pp-cron serve: fatal error";
          1)))

let parse_task_surface_args args =
  let default = Task_surface.sources_of_env () in
  let borg_dir = ref default.Task_surface.borg_dir in
  let ledger = ref default.Task_surface.ledger in
  let audit_dir = ref default.Task_surface.audit_dir in
  let requirements = ref default.Task_surface.requirements in
  let lane = ref "all" and state = ref None and project = ref None in
  let out = ref None and ship = ref false and state_dir = ref None in
  let rec go = function
    | [] -> Ok ()
    | "--borg-dir" :: value :: rest ->
      borg_dir := value;
      go rest
    | "--ledger" :: value :: rest ->
      ledger := value;
      go rest
    | "--audit-dir" :: value :: rest ->
      audit_dir := value;
      go rest
    | "--requirements" :: value :: rest ->
      requirements := value;
      go rest
    | "--lane" :: value :: rest ->
      lane := value;
      go rest
    | "--state" :: value :: rest ->
      state := Some value;
      go rest
    | "--project" :: value :: rest ->
      project := Some value;
      go rest
    | "--out" :: value :: rest ->
      out := Some value;
      go rest
    | "--state-dir" :: value :: rest ->
      state_dir := Some value;
      go rest
    | "--ship" :: rest ->
      ship := true;
      go rest
    | flag :: _ ->
      Error ("pp-cron task-surface: unknown or incomplete option " ^ flag)
  in
  match go args with
  | Error message -> Error message
  | Ok () ->
    if not (List.mem !lane Task_surface.all_lanes) then
      Error "pp-cron task-surface: --lane expects cards, borg or all"
    else
      Ok
        ( { Task_surface.borg_dir = !borg_dir;
            ledger = !ledger;
            audit_dir = !audit_dir;
            requirements = !requirements },
          { Task_surface.lane = !lane; state = !state; project = !project },
          !out,
          !ship,
          !state_dir )

let cmd_task_surface rest =
  match parse_task_surface_args rest with
  | Error message ->
    prerr_endline message;
    2
  | Ok (sources, selection, out, ship, state_dir) -> (
    match (try Ok (Task_surface.load sources) with Sys_error m -> Error m) with
    | Error message ->
      prerr_endline ("pp-cron task-surface: " ^ message);
      1
    | Ok model ->
      let json = Task_surface.render ~selection model in
      (match out with
       | None -> print_endline (Yojson.Safe.pretty_to_string json)
       | Some path ->
         let channel = open_out_bin path in
         Fun.protect
           ~finally:(fun () -> close_out_noerr channel)
           (fun () ->
             output_string channel (Yojson.Safe.pretty_to_string json);
             output_char channel '\n');
         Printf.printf "wrote %s\n" path);
      if ship then begin
        let outbox, id = Task_surface.ship ?state_dir json in
        Printf.printf "queued %s in %s\n" id outbox
      end;
      0)

let parse_materialize_factory_args args =
  let env_file = ref None and out = ref None in
  let rec go = function
    | [] -> Ok (!env_file, !out)
    | "--env-file" :: path :: rest ->
      env_file := Some path;
      go rest
    | "--out" :: path :: rest ->
      out := Some path;
      go rest
    | flag :: _ ->
      Error ("pp-cron materialize-factory: unknown or incomplete option " ^ flag)
  in
  go args

let cmd_materialize_factory rest =
  match parse_materialize_factory_args rest with
  | Error m ->
    prerr_endline m;
    2
  | Ok (env_file, out_override) -> (
    let environ =
      match env_file with
      | None -> Ok None
      | Some path -> (
        match Obs_config.read_env_file path with
        | Ok env -> Ok (Some env)
        | Error m -> Error m)
    in
    match environ with
    | Error m ->
      prerr_endline ("pp-cron materialize-factory: " ^ m);
      2
    | Ok environ -> (
      match Obs_config.from_env ?environ () with
      | Error m ->
        prerr_endline ("pp-cron materialize-factory: " ^ m);
        2
      | Ok config -> (
        let out_path =
          match out_override with
          | Some p when String.trim p <> "" -> Some (String.trim p)
          | _ -> config.Obs_config.public_factory_out
        in
        match out_path with
        | None ->
          prerr_endline
            "pp-cron materialize-factory: --out or OBSERVABILITY_PUBLIC_FACTORY_OUT is required";
          2
        | Some path -> (
          try
            Server.materialize_public_factory config ~out_path:path;
            0
          with
          | Pg_wire.Connection_error _ ->
            prerr_endline "pp-cron materialize-factory: database connection failed";
            1
          | Pg_wire.Query_error _ ->
            prerr_endline "pp-cron materialize-factory: database operation failed";
            1
          | exn ->
            prerr_endline
              ("pp-cron materialize-factory: " ^ Printexc.to_string exn);
            1))))

let commands : (string * (string list -> int)) list =
  [ ("check", cmd_check);
    ("ingest", cmd_ingest);
    ("verify", cmd_verify);
    ("run", cmd_run);
    ("status", cmd_status);
    ("ship", cmd_ship);
    ("task-surface", cmd_task_surface);
    ("serve", cmd_serve);
    ("materialize-factory", cmd_materialize_factory) ]

let () =
  match Array.to_list Sys.argv with
  | _ :: name :: rest -> (
    match List.assoc_opt name commands with
    | Some handler -> exit (handler rest)
    | None ->
      prerr_endline usage;
      exit 2)
  | _ ->
    prerr_endline usage;
    exit 2
