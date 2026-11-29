(* pp-cron command line: check, ingest, verify, run (scheduler daemon), status. *)

let usage =
  "usage: pp-cron check [<jobs-dir>...]\n\
  \       pp-cron ingest <store-dir> <record-file>...\n\
  \       pp-cron verify <store-dir>\n\
  \       pp-cron run [--jobs DIR] [--state DIR] [--box ID] [--fire-now JOB]\n\
  \       pp-cron status [--state DIR]\n\
\       pp-cron serve [--env-file FILE] [--apply-schema]\n\
  \  (default jobs directory: /etc/pp-cron/jobs, or <state>/jobs)"

let default_state_dir () =
  match Sys.getenv_opt "SUNDIAL_STATE_ROOT" with
  | Some s when String.trim s <> "" -> String.trim s
  | _ ->
    let home = Option.value (Sys.getenv_opt "HOME") ~default:"." in
    Filename.concat (Filename.concat (Filename.concat home ".local") "share") "sundial"

let default_jobs_dir ~state_explicit ~state_dir =
  let state_jobs = Filename.concat state_dir "jobs" in
  if state_explicit || Option.is_some (Sys.getenv_opt "SUNDIAL_STATE_ROOT")
     || (not (Sys.file_exists "/etc/pp-cron/jobs") && Sys.file_exists state_jobs)
  then state_jobs
  else "/etc/pp-cron/jobs"

let parse_run_args args =
  let jobs = ref None and state = ref None and box = ref "" and fire_now = ref [] in
  let rec go = function
    | [] -> Ok ()
    | "--jobs" :: d :: rest -> jobs := Some d; go rest
    | "--state" :: d :: rest -> state := Some d; go rest
    | "--box" :: b :: rest -> box := b; go rest
    | "--fire-now" :: j :: rest -> fire_now := j :: !fire_now; go rest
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
    Ok
      { Daemon.jobs_dir;
        state_dir;
        box = !box;
        fire_now = List.rev !fire_now;
        max_ticks = None }

let parse_status_args args =
  match args with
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

let () =
  match Array.to_list Sys.argv with
  | _ :: "check" :: rest ->
    let dirs = match rest with [] -> [ "/etc/pp-cron/jobs" ] | l -> l in
    let bad = ref false in
    List.iter
      (fun dir ->
         match Spec.check_dir dir with
         | Ok jobs ->
           Printf.printf "%s: %d job(s) ok\n" dir (List.length jobs)
         | Error errs ->
           bad := true;
           List.iter (fun e -> prerr_endline ("pp-cron: " ^ e)) errs)
      dirs;
    exit (if !bad then 1 else 0)
  | _ :: "ingest" :: dir :: records ->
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
    exit (if !bad then 1 else 0)
  | _ :: "verify" :: [ dir ] -> (
    match Spec.verify_store dir with
    | [] ->
      Printf.printf "%s: store ok, evidence matches\n" dir;
      exit 0
    | errs ->
      List.iter (fun e -> prerr_endline ("pp-cron: " ^ e)) errs;
      exit 1)
  | _ :: "run" :: rest -> (
    match parse_run_args rest with
    | Error m ->
      prerr_endline m;
      exit 2
    | Ok cfg -> exit (Daemon.run_daemon cfg))
  | _ :: "status" :: rest -> (
    match parse_status_args rest with
    | Error m ->
      prerr_endline m;
      exit 2
    | Ok state_dir -> exit (Daemon.status ~state_dir))
  | _ :: "serve" :: rest -> (
    match parse_serve_args rest with
    | Error m ->
      prerr_endline m;
      exit 2
    | Ok (env_file, apply_schema) -> (
      let environ =
        match env_file with
        | None -> None
        | Some path -> (
          match Obs_config.read_env_file path with
          | Ok env -> Some env
          | Error m ->
            prerr_endline ("pp-cron serve: " ^ m);
            exit 2)
      in
      match Obs_config.from_env ?environ () with
      | Error m ->
        prerr_endline ("pp-cron serve: " ^ m);
        exit 2
      | Ok config -> (
        try
          ignore (Server.run ~apply_schema config);
          exit 0
        with
        | Pg_wire.Connection_error _ ->
          prerr_endline "pp-cron serve: database connection failed";
          exit 1
        | Pg_wire.Query_error _ ->
          prerr_endline "pp-cron serve: database operation failed";
          exit 1
        | _ ->
          prerr_endline "pp-cron serve: fatal error";
          exit 1)))
  | _ ->
    prerr_endline usage;
    exit 2
