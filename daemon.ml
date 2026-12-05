(* pp-cron daemon: local scheduler loop, crash recovery, status, and reload.

   The loop touches nothing off-box: it reads local .sexp jobs, maintains a
   min-heap of next fire times via [Sched], dispatches children via [Exec],
   and writes tamper-evident [.run] records to [runs/] and [outbox/]. *)

type config = {
  jobs_dir : string;
  state_dir : string;
  box : string;
  fire_now : string list;
  max_ticks : int option;
  central : string option;          (* set -> supervise `pp-cron ship` *)
  token_file : string option;
  retention_days : int;             (* local runs/ retention, default 30 *)
  log_file : string option;         (* optional log file reopened on SIGUSR1 *)
  doas_conf : string option;        (* explicit doas.conf path for privileged jobs *)
  daemon_user : string;             (* expected unprivileged user, default _ppcron *)
  require_unprivileged : bool;      (* refuse euid 0 when true *)
}

type loaded_job = {
  job : Spec.job;
  cron : Spec.cron;
  env : Envfile.binding list;
}

type inflight = {
  start : Spec.run_start;
  running : Exec.running;
}

type retry_entry = {
  due : float;
  job_name : string;
  occurrence : float;
  run_id : string;
  attempt : int;
}

type ship_child = { pid : int; started : float }

type state = {
  cfg : config;
  started_at : float;
  mutable last_wall : float;
  mutable last_beat : float;
  mutable jobs : (string, loaded_job) Hashtbl.t;
  mutable ordered_jobs : loaded_job list;
  mutable heap : Sched.t;
  next_fire : (string, float) Hashtbl.t;
  last_fired : (string, float) Hashtbl.t;
  in_flight : (string, inflight) Hashtbl.t;
  queued : (string, float) Hashtbl.t;
  mutable retries : retry_entry list;
  mutable dirty : bool;
  mutable ship : ship_child option;
  mutable next_ship_spawn : float;
  mutable last_prune : float;
}

let log_sink : out_channel option ref = ref None

let close_log_file () =
  match !log_sink with
  | None -> ()
  | Some oc ->
    log_sink := None;
    close_out_noerr oc

let open_log_file path =
  let parent = Filename.dirname path in
  if parent <> "" && parent <> "." && not (Sys.file_exists parent) then (
    let rec mk d =
      if d <> "" && d <> "/" && d <> "." && not (Sys.file_exists d) then begin
        mk (Filename.dirname d);
        try Unix.mkdir d 0o750 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
      end
    in
    mk parent);
  let oc =
    open_out_gen [ Open_wronly; Open_append; Open_creat; Open_binary ] 0o640 path
  in
  close_log_file ();
  log_sink := Some oc

let open_log_file_res path : (unit, string) result =
  try
    open_log_file path;
    Ok ()
  with
  | Sys_error m -> Error (Printf.sprintf "cannot open log file %s: %s" path m)
  | Unix.Unix_error (e, fn, arg) ->
    Error
      (Printf.sprintf "cannot open log file %s (%s %s: %s)" path fn arg
         (Unix.error_message e))

let log_msg msg =
  let tm = Unix.gmtime (Unix.gettimeofday ()) in
  let oc = match !log_sink with Some c -> c | None -> stderr in
  Printf.fprintf oc "%04d-%02d-%02dT%02d:%02d:%02dZ pp-cron: %s\n%!"
    (tm.Unix.tm_year + 1900) (tm.Unix.tm_mon + 1) tm.Unix.tm_mday
    tm.Unix.tm_hour tm.Unix.tm_min tm.Unix.tm_sec msg

let rec mkdir_p path =
  if path <> "" && path <> "/" && not (Sys.file_exists path) then begin
    mkdir_p (Filename.dirname path);
    try Unix.mkdir path 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
  end

let write_atomic ~path content =
  let tmp = path ^ ".tmp" in
  let oc = open_out_bin tmp in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () -> output_string oc content);
  Sys.rename tmp path

let runs_dir state_dir = Filename.concat state_dir "runs"
let outbox_dir state_dir = Filename.concat state_dir "outbox"
let spool_dir state_dir = Filename.concat state_dir "spool"
let pid_path state_dir = Filename.concat state_dir "pid"
let last_fired_path state_dir = Filename.concat state_dir "last-fired.sexp"
let running_path state_dir = Filename.concat state_dir "running.sexp"
let heartbeat_path state_dir = Filename.concat state_dir "heartbeat.json"
let status_path state_dir = Filename.concat state_dir "status.json"
let jobs_snapshot_path state_dir = Filename.concat state_dir "jobs-snapshot.json"

(** Resolve the stable box identity from [--box] or [<state_dir>/box-id]. *)
let resolve_box ~state_dir ~explicit =
  let explicit = String.trim explicit in
  if explicit <> "" then Ok explicit
  else
    let path = Filename.concat state_dir "box-id" in
    match Spec.read_file path with
    | Error m ->
      Error
        (Printf.sprintf "box identity missing at %s (%s); pass --box or initialize box-id"
           path m)
    | Ok s ->
      let trimmed = String.trim s in
      if trimmed = "" then
        Error (Printf.sprintf "box identity at %s is empty" path)
      else Ok trimmed

let count_run_files dir =
  match (try Ok (Sys.readdir dir) with Sys_error _ -> Error ()) with
  | Error () -> 0
  | Ok arr ->
    Array.fold_left
      (fun acc name ->
         if Filename.check_suffix name Spec.record_suffix then acc + 1 else acc)
      0 arr

(* The schedule snapshot central reasons over: written at start and after
   every successful SIGHUP reload, never derived from observed runs. *)
let jobs_snapshot_json ~box jobs =
  let jobs = List.map (fun e -> Wire.cron_job_of_spec e.job) jobs in
  Yojson.Safe.to_string (Wire.encode_cron_jobs_request { Wire.box; jobs })

let write_jobs_snapshot ~state_dir ~box jobs =
  write_atomic ~path:(jobs_snapshot_path state_dir)
    (jobs_snapshot_json ~box jobs ^ "\n")

(* Gate A9: prune only terminal copies in runs/; outbox/ is never touched,
   unsent rows stay until the shipper removes them on a 2xx. *)
let prune_local_runs ~state_dir ~now ~retention_days =
  let dir = runs_dir state_dir in
  let cutoff = now -. (float_of_int (max 0 retention_days) *. 86400.) in
  match Sys.readdir dir with
  | exception Sys_error _ -> 0
  | names ->
    Array.fold_left
      (fun pruned name ->
        if not (Filename.check_suffix name Spec.record_suffix) then pruned
        else
          let file = Filename.concat dir name in
          match Unix.stat file with
          | st when st.Unix.st_mtime < cutoff ->
            (try Sys.remove file; pruned + 1 with Sys_error _ -> pruned)
          | _ -> pruned
          | exception Unix.Unix_error _ -> pruned)
      0 names

let load_job_table ?doas_conf ?(daemon_user = Deploy.default_daemon_user)
    jobs_dir : (loaded_job list, string list) result =
  match Spec.check_dir jobs_dir with
  | Error errs -> Error errs
  | Ok jobs ->
    let doas_res =
      match doas_conf with
      | Some path ->
        Deploy.verify_jobs_against_doas ~daemon_user ~doas_conf:path
          ~require_file:true jobs
      | None ->
        Deploy.verify_jobs_against_doas ~daemon_user ~require_file:false jobs
    in
    (match doas_res with
     | Error errs -> Error errs
     | Ok () ->
       let loaded = ref [] and errs = ref [] in
       List.iter
         (fun (job : Spec.job) ->
            try
              let cron = Spec.parse_cron ~file:job.name ~line:1 job.schedule in
              let env_res =
                match job.env_file with
                | None -> Ok []
                | Some path -> Envfile.load path
              in
              match env_res with
              | Ok env -> loaded := { job; cron; env } :: !loaded
              | Error e -> errs := e :: !errs
            with Spec.Refused m -> errs := m :: !errs)
         jobs;
       if !errs <> [] then Error (List.rev !errs)
       else Ok (List.rev !loaded))

let load_last_fired path =
  let tbl = Hashtbl.create 17 in
  (match Spec.read_file path with
   | Error _ -> ()
   | Ok src -> (
     try
       match Spec.parse_sexp path src with
       | [ Spec.List (Spec.Atom ("last-fired", _) :: entries, _) ] ->
         List.iter
           (function
             | Spec.List ([ Spec.Atom (name, _); Spec.Atom (ts_s, _) ], _) -> (
               match float_of_string_opt ts_s with
               | Some ts -> Hashtbl.replace tbl name ts
               | None -> ())
             | _ -> ())
           entries
       | _ -> ()
     with Spec.Refused m ->
       log_msg (Printf.sprintf "ignoring malformed %s: %s" path m)));
  tbl

let save_last_fired path tbl =
  let entries =
    Hashtbl.fold (fun k v acc -> (k, v) :: acc) tbl []
    |> List.sort (fun (a, _) (b, _) -> String.compare a b)
  in
  let buf = Buffer.create 256 in
  Buffer.add_string buf "(last-fired\n";
  List.iter
    (fun (k, v) ->
       Buffer.add_string buf
         (Printf.sprintf " (%s %.6f)\n" (Spec.quote k) v))
    entries;
  Buffer.add_string buf ")\n";
  write_atomic ~path (Buffer.contents buf)

let parse_running_starts path =
  match Spec.read_file path with
  | Error _ -> []
  | Ok src -> (
    try
      match Spec.parse_sexp path src with
      | [ Spec.List (Spec.Atom ("running", _) :: items, _) ] ->
        List.filter_map
          (function
            | Spec.List (Spec.Atom ("active", _) :: fields, _) ->
              let find k =
                List.find_map
                  (function
                    | Spec.List ([ Spec.Atom (fk, _); Spec.Atom (fv, _) ], _)
                      when fk = k -> Some fv
                    | _ -> None)
                  fields
              in
              (match
                 ( find "box",
                   find "run-id",
                   find "job",
                   find "occurrence",
                   find "started",
                   find "attempt" )
               with
               | Some box, Some run_id, Some job, Some occ_s, Some st_s, Some att_s -> (
                 match
                   ( float_of_string_opt occ_s,
                     float_of_string_opt st_s,
                     int_of_string_opt att_s )
                 with
                 | Some occurrence, Some started, Some attempt ->
                   Some { Spec.box; run_id; job; occurrence; started; attempt }
                 | _ -> None)
               | _ -> None)
            | _ -> None)
          items
      | _ -> []
    with Spec.Refused m ->
      log_msg (Printf.sprintf "ignoring malformed %s: %s" path m);
      [])

let save_running state =
  let starts =
    Hashtbl.fold (fun _ inf acc -> inf.start :: acc) state.in_flight []
    |> List.sort (fun (a : Spec.run_start) (b : Spec.run_start) ->
           String.compare a.job b.job)
  in
  let buf = Buffer.create 256 in
  Buffer.add_string buf "(running\n";
  List.iter
    (fun (s : Spec.run_start) ->
       Buffer.add_string buf
         (Printf.sprintf
            " (active (box %s) (run-id %s) (job %s) (occurrence %.6f) \
             (started %.6f) (attempt %d))\n"
            (Spec.quote s.box) (Spec.quote s.run_id) (Spec.quote s.job)
            s.occurrence s.started s.attempt))
    starts;
  Buffer.add_string buf ")\n";
  write_atomic ~path:(running_path state.cfg.state_dir) (Buffer.contents buf)

let record_terminal ~state_dir ~(start : Spec.run_start)
    (verdict : Spec.box_verdict) ~finished ?exit ?signal ?log_tail () =
  let r =
    Spec.finish_run ~start verdict ~finished ?exit ?signal ?log_tail ()
  in
  Spec.write_record (runs_dir state_dir) r;
  Spec.write_record (outbox_dir state_dir) r;
  r

let finalize_crashed_runs ~state_dir ~now =
  let path = running_path state_dir in
  let stale = parse_running_starts path in
  List.iter
    (fun (start : Spec.run_start) ->
       ignore
         (record_terminal ~state_dir ~start (`Failed "daemon-restart")
            ~finished:now ());
       log_msg
         (Printf.sprintf "finalized interrupted run %s for job %s"
            start.run_id start.job))
    stale;
  if stale <> [] then
    write_atomic ~path "(running\n)\n"

let write_status ~running_flag ~now state =
  let pending = count_run_files (outbox_dir state.cfg.state_dir) in
  let in_flight = Hashtbl.length state.in_flight in
  let jobs_loaded = List.length state.ordered_jobs in
  let uptime_s = Float.max 0. (now -. state.started_at) in
  let beat : Heartbeat.beat =
    { box = state.cfg.box;
      ts = now;
      uptime_s;
      jobs_loaded;
      pending_outbox = pending;
      in_flight }
  in
  write_atomic ~path:(heartbeat_path state.cfg.state_dir)
    (Heartbeat.payload beat ^ "\n");
  let job_items =
    List.map
      (fun entry ->
         let next_s =
           match Hashtbl.find_opt state.next_fire entry.job.Spec.name with
           | Some t -> Printf.sprintf "%.0f" t
           | None -> "null"
         in
         Printf.sprintf {|{"name":"%s","schedule":"%s","tz":"%s","next_fire":%s}|}
           (Heartbeat.escape entry.job.Spec.name)
           (Heartbeat.escape entry.job.Spec.schedule)
           (Heartbeat.escape entry.job.Spec.tz)
           next_s)
      state.ordered_jobs
  in
  let status_json =
    Printf.sprintf
      {|{"box":"%s","pid":%d,"running":%b,"started":%.0f,"ts":%.0f,"uptime_s":%.0f,"jobs_loaded":%d,"pending_outbox":%d,"in_flight":%d,"jobs":[%s]}|}
      (Heartbeat.escape state.cfg.box) (Unix.getpid ()) running_flag
      state.started_at now uptime_s jobs_loaded pending in_flight
      (String.concat "," job_items)
  in
  write_atomic ~path:(status_path state.cfg.state_dir) (status_json ^ "\n");
  state.last_beat <- now;
  state.dirty <- false

let schedule_jobs_into_heap ~include_catchup ~now state =
  state.heap <- Sched.create ~capacity:(max 16 (List.length state.ordered_jobs)) ();
  Hashtbl.clear state.next_fire;
  List.iter
    (fun entry ->
       let name = entry.job.Spec.name in
       if include_catchup then (
         match Hashtbl.find_opt state.last_fired name with
         | Some lf when lf < now ->
           let missed =
             Sched.replay ~tz:entry.job.tz ~cron:entry.cron ~last_fired:lf
               ~now ()
           in
           let to_run = Policies.catch_up entry.job.on_miss ~missed in
           List.iter (fun occ -> Sched.push state.heap (occ, name)) to_run
         | _ -> ());
       match Sched.next_occurrence ~tz:entry.job.tz ~cron:entry.cron ~after:now () with
       | Some nxt ->
         Hashtbl.replace state.next_fire name nxt;
         Sched.push state.heap (nxt, name)
       | None -> ())
    state.ordered_jobs

let dispatch_job ~now ~occurrence ~attempt ?run_id state entry =
  let name = entry.job.Spec.name in
  let start =
    Spec.begin_run ~box:state.cfg.box ~job:name ~occurrence ~now ~attempt
      ?run_id ()
  in
  let env = Envfile.child_env ~base:entry.env entry.job start in
  try
    let running =
      Exec.spawn ~spool_dir:(spool_dir state.cfg.state_dir)
        ~ok_codes:entry.job.ok_codes ~env:(Some env) ~name
        ~timeout:entry.job.timeout ~cmd:(Deploy.effective_cmd entry.job) ()
    in
    Hashtbl.replace state.in_flight name { start; running };
    save_running state;
    state.dirty <- true;
    log_msg
      (Printf.sprintf "spawn job=%s run_id=%s attempt=%d pid=%d" name
         start.run_id start.attempt running.pid)
  with exn ->
    let msg = Printexc.to_string exn in
    ignore
      (record_terminal ~state_dir:state.cfg.state_dir ~start
         (`Failed ("spawn: " ^ msg)) ~finished:(Unix.gettimeofday ()) ());
    state.dirty <- true;
    log_msg (Printf.sprintf "spawn failed job=%s: %s" name msg)

let record_skipped ~now state job_name occurrence =
  let start =
    Spec.begin_run ~box:state.cfg.box ~job:job_name ~occurrence ~now ~attempt:1
      ()
  in
  ignore
    (record_terminal ~state_dir:state.cfg.state_dir ~start
       Policies.skipped_verdict ~finished:now ());
  state.dirty <- true;
  log_msg (Printf.sprintf "overlap-skip job=%s occurrence=%.0f" job_name occurrence)

let enqueue_bounded ~now state job_name occurrence =
  (match Hashtbl.find_opt state.queued job_name with
   | Some displaced -> record_skipped ~now state job_name displaced
   | None -> ());
  Hashtbl.replace state.queued job_name occurrence

let handle_due_occurrence ~now state job_name occ =
  match Hashtbl.find_opt state.jobs job_name with
  | None -> ()
  | Some entry -> (
    Hashtbl.replace state.last_fired job_name occ;
    save_last_fired (last_fired_path state.cfg.state_dir) state.last_fired;
    (match Hashtbl.find_opt state.next_fire job_name with
     | Some expected when Float.abs (occ -. expected) < 1. -> (
       match
         Sched.next_occurrence ~tz:entry.job.tz ~cron:entry.cron ~after:occ ()
       with
       | Some nxt ->
         Hashtbl.replace state.next_fire job_name nxt;
         Sched.push state.heap (nxt, job_name)
       | None -> Hashtbl.remove state.next_fire job_name)
     | _ -> ());
    state.dirty <- true;
    let pred =
      match Hashtbl.find_opt state.in_flight job_name with
      | None -> `Done
      | Some inf -> `Running inf.start.started
    in
    match Policies.overlap_action entry.job.overlap pred with
    | `Dispatch -> dispatch_job ~now ~occurrence:occ ~attempt:1 state entry
    | `Skip_recorded -> record_skipped ~now state job_name occ
    | `Queue -> enqueue_bounded ~now state job_name occ
    | `Kill_after grace ->
      (match Hashtbl.find_opt state.in_flight job_name with
       | Some inf -> Exec.request_kill ~grace ~by_policy:true ~now inf.running
       | None -> ());
      enqueue_bounded ~now state job_name occ)

let poll_children ~now state =
  let finished_list =
    Hashtbl.fold
      (fun job_name inf acc ->
         match Exec.poll ~now inf.running with
         | None -> acc
         | Some res -> (job_name, inf, res) :: acc)
      state.in_flight []
  in
  List.iter
    (fun (job_name, inf, (res : Exec.result)) ->
       Hashtbl.remove state.in_flight job_name;
       let r =
         record_terminal ~state_dir:state.cfg.state_dir ~start:inf.start
           res.verdict ~finished:res.finished ?exit:res.exit ?signal:res.signal
           ~log_tail:res.log_tail ()
       in
       save_running state;
       state.dirty <- true;
       log_msg
         (Printf.sprintf "done job=%s run_id=%s attempt=%d verdict=%s bytes=%d"
            job_name inf.start.run_id inf.start.attempt
            (Spec.wire_verdict r.verdict) res.log_bytes);
       (match Hashtbl.find_opt state.jobs job_name with
        | None -> ()
        | Some entry -> (
          match
            Policies.after_verdict ~retry:entry.job.retry
              ~attempt:inf.start.attempt res.verdict
          with
          | `Final -> ()
          | `Retry_after delay ->
            state.retries <-
              { due = now +. delay;
                job_name;
                occurrence = inf.start.occurrence;
                run_id = inf.start.run_id;
                attempt = inf.start.attempt + 1 }
              :: state.retries));
       match Hashtbl.find_opt state.queued job_name with
       | None -> ()
       | Some queued_occ -> (
         Hashtbl.remove state.queued job_name;
         match Hashtbl.find_opt state.jobs job_name with
         | Some entry ->
           dispatch_job ~now ~occurrence:queued_occ ~attempt:1 state entry
         | None -> ()))
    finished_list

let fire_due_retries ~now state =
  let due, later = List.partition (fun r -> r.due <= now) state.retries in
  state.retries <- later;
  List.iter
    (fun r ->
       match Hashtbl.find_opt state.jobs r.job_name with
       | None -> ()
       | Some entry ->
         if Hashtbl.mem state.in_flight r.job_name then
           state.retries <- { r with due = now +. 1. } :: state.retries
         else
           dispatch_job ~now ~occurrence:r.occurrence ~attempt:r.attempt
             ~run_id:r.run_id state entry)
    due

let pop_due_heap ~now state =
  let rec loop () =
    match Sched.peek state.heap with
    | Some (due, name) when due <= now ->
      ignore (Sched.pop state.heap);
      handle_due_occurrence ~now state name due;
      loop ()
    | _ -> ()
  in
  loop ()

(* `pp-cron ship` is a child process: fork and exec immediately, so this
   address space stays a single-threaded Unix daemon (handoff section 3.2). *)
let executable_path name =
  if String.contains name '/' then name
  else
    let path = Option.value (Sys.getenv_opt "PATH") ~default:"/usr/bin:/bin" in
    match
      List.find_map
        (fun dir ->
          let p = Filename.concat dir name in
          if Sys.file_exists p then Some p else None)
        (String.split_on_char ':' path)
    with
    | Some p -> p
    | None -> name

let self_executable () =
  let exe = executable_path Sys.executable_name in
  try Unix.realpath exe with Unix.Unix_error _ -> exe

let describe_wait = function
  | Unix.WEXITED n -> Printf.sprintf "exit %d" n
  | Unix.WSIGNALED n -> Printf.sprintf "signal %d" n
  | Unix.WSTOPPED n -> Printf.sprintf "stopped %d" n

let ship_argv cfg =
  let args = [ "ship"; "--state"; cfg.state_dir; "--box"; cfg.box ] in
  let args =
    match cfg.central with Some u -> args @ [ "--central"; u ] | None -> args
  in
  match cfg.token_file with
  | Some f -> args @ [ "--token-file"; f ]
  | None -> args

let spawn_ship state =
  match state.cfg.central with
  | None -> ()
  | Some _ -> (
    match state.ship with
    | Some _ -> ()
    | None ->
      let exe = self_executable () in
      let argv = Array.of_list (exe :: ship_argv state.cfg) in
      match Unix.fork () with
      | 0 -> (try Unix.execv exe argv with _ -> Unix._exit 127)
      | pid ->
        state.ship <- Some { pid; started = Unix.gettimeofday () };
        log_msg (Printf.sprintf "spawned shipper pid=%d" pid))

let poll_ship ~now state =
  match state.ship with
  | None ->
    if Option.is_some state.cfg.central && now >= state.next_ship_spawn then
      spawn_ship state
  | Some child -> (
    match Unix.waitpid [ Unix.WNOHANG ] child.pid with
    | 0, _ -> ()
    | _, status ->
      state.ship <- None;
      state.next_ship_spawn <- now +. 5.;
      log_msg (Printf.sprintf "shipper exited: %s" (describe_wait status)))

let terminate_ship state =
  match state.ship with
  | None -> ()
  | Some child ->
    state.ship <- None;
    (try Unix.kill child.pid Sys.sigterm with Unix.Unix_error _ -> ());
    let deadline = Unix.gettimeofday () +. 5. in
    let rec wait () =
      match Unix.waitpid [ Unix.WNOHANG ] child.pid with
      | 0, _ when Unix.gettimeofday () < deadline ->
        (try Unix.sleepf 0.05 with Unix.Unix_error (Unix.EINTR, _, _) -> ());
        wait ()
      | 0, _ ->
        (try Unix.kill child.pid Sys.sigkill with Unix.Unix_error _ -> ());
        (try ignore (Unix.waitpid [] child.pid) with Unix.Unix_error _ -> ())
      | _ -> ()
    in
    wait ()
(* Advance one scheduler step at wall time [now]. *)
let step ~(now : float) (state : state) =
  if Float.abs (now -. state.last_wall) > 5.0 then begin
    log_msg
      (Printf.sprintf "wall clock stepped by %.1fs; rebuilding schedule"
         (now -. state.last_wall));
    schedule_jobs_into_heap ~include_catchup:true ~now state;
    state.dirty <- true
  end;
  state.last_wall <- now;
  poll_children ~now state;
  fire_due_retries ~now state;
  pop_due_heap ~now state;
  poll_ship ~now state;
  if now -. state.last_prune >= 3600. then begin
    let pruned =
      prune_local_runs ~state_dir:state.cfg.state_dir ~now
        ~retention_days:state.cfg.retention_days
    in
    state.last_prune <- now;
    if pruned > 0 then
      log_msg (Printf.sprintf "pruned %d old run record(s)" pruned)
  end;
  if state.dirty || now -. state.last_beat >= Heartbeat.interval then
    write_status ~running_flag:true ~now state

let reload_jobs ~now state =
  match
    load_job_table ?doas_conf:state.cfg.doas_conf
      ~daemon_user:state.cfg.daemon_user state.cfg.jobs_dir
  with
  | Error errs ->
    List.iter (fun e -> log_msg ("reload refused: " ^ e)) errs;
    log_msg
      (Printf.sprintf "reload kept previous %d job(s)"
         (List.length state.ordered_jobs))
  | Ok ordered ->
    let tbl = Hashtbl.create 17 in
    List.iter (fun e -> Hashtbl.replace tbl e.job.Spec.name e) ordered;
    state.jobs <- tbl;
    state.ordered_jobs <- ordered;
    schedule_jobs_into_heap ~include_catchup:false ~now state;
    write_jobs_snapshot ~state_dir:state.cfg.state_dir ~box:state.cfg.box
      state.ordered_jobs;
    state.dirty <- true;
    log_msg (Printf.sprintf "reloaded %d job(s)" (List.length ordered))

let shutdown_children state =
  terminate_ship state;
  let now = Unix.gettimeofday () in
  Hashtbl.iter
    (fun _ inf -> Exec.request_kill ~grace:5. ~by_policy:false ~now inf.running)
    state.in_flight;
  let deadline = now +. 5.5 in
  while Hashtbl.length state.in_flight > 0 && Unix.gettimeofday () < deadline do
    poll_children ~now:(Unix.gettimeofday ()) state;
    if Hashtbl.length state.in_flight > 0 then
      try Unix.sleepf 0.05 with Unix.Unix_error (Unix.EINTR, _, _) -> ()
  done;
  poll_children ~now:(Unix.gettimeofday ()) state;
  write_status ~running_flag:false ~now:(Unix.gettimeofday ()) state

let sleep_until_next ~now state =
  let next_wake =
    let w = ref (now +. 0.2) in
    (match Sched.peek state.heap with
     | Some (due, _) when due < !w -> w := due
     | _ -> ());
    List.iter
      (fun r -> if r.due < !w then w := r.due)
      state.retries;
    Float.max 0.01 (Float.min 0.2 (!w -. now))
  in
  try Unix.sleepf next_wake with Unix.Unix_error (Unix.EINTR, _, _) -> ()

let make_state ~cfg ~now ~jobs ~ordered ~last_fired =
  { cfg;
    started_at = now;
    last_wall = now;
    last_beat = 0.;
    jobs;
    ordered_jobs = ordered;
    heap = Sched.create ~capacity:(max 16 (List.length ordered)) ();
    next_fire = Hashtbl.create 17;
    last_fired;
    in_flight = Hashtbl.create 17;
    queued = Hashtbl.create 17;
    retries = [];
    dirty = true;
    ship = None;
    next_ship_spawn = 0.;
    last_prune = 0. }

(** Run the single-instance scheduler loop until SIGTERM/SIGINT or [max_ticks]. *)
let run_daemon (cfg : config) : int =
  let unpriv_res =
    if cfg.require_unprivileged then Deploy.check_unprivileged () else Ok ()
  in
  match unpriv_res with
  | Error m ->
    prerr_endline ("pp-cron: " ^ m);
    1
  | Ok () ->
    mkdir_p cfg.state_dir;
    mkdir_p (runs_dir cfg.state_dir);
    mkdir_p (outbox_dir cfg.state_dir);
    mkdir_p (spool_dir cfg.state_dir);
    (* Read-only pre-check before touching the pid lock so a newer or corrupt
       store fails fast; forward migration itself runs only after acquiring
       the single-instance lock. *)
    let precheck_res =
      match Deploy.read_store_version ~state_dir:cfg.state_dir with
      | Error m -> Error m
      | Ok (Some v) when v > Deploy.current_store_version ->
        Error
          (Printf.sprintf
             "%s: store user_version %d is newer than supported version %d (refusing to start)"
             (Deploy.user_version_path cfg.state_dir) v
             Deploy.current_store_version)
      | Ok _ -> Ok ()
    in
    match precheck_res with
    | Error m ->
      prerr_endline ("pp-cron: " ^ m);
      1
    | Ok () -> (
      match resolve_box ~state_dir:cfg.state_dir ~explicit:cfg.box with
      | Error m ->
        prerr_endline ("pp-cron: " ^ m);
        1
      | Ok box -> (
        let cfg = { cfg with box } in
        match
          load_job_table ?doas_conf:cfg.doas_conf ~daemon_user:cfg.daemon_user
            cfg.jobs_dir
        with
        | Error errs ->
          List.iter (fun e -> prerr_endline ("pp-cron: " ^ e)) errs;
          1
        | Ok ordered -> (
          let jobs = Hashtbl.create 17 in
          List.iter (fun e -> Hashtbl.replace jobs e.job.Spec.name e) ordered;
          let missing_fire =
            List.filter (fun name -> not (Hashtbl.mem jobs name)) cfg.fire_now
          in
          if missing_fire <> [] then begin
            List.iter
              (fun name ->
                 prerr_endline
                   (Printf.sprintf "pp-cron: --fire-now unknown job %S" name))
              missing_fire;
            1
          end
          else
            match Sched.single_instance (pid_path cfg.state_dir) with
            | `Running ->
              print_endline "pp-cron: already running";
              0
            | `Acquired lock -> (
              match Deploy.check_and_migrate_store ~state_dir:cfg.state_dir with
              | Error m ->
                Sched.release lock;
                prerr_endline ("pp-cron: " ^ m);
                1
              | Ok (from_ver, to_ver) -> (
                let open_res =
                  match cfg.log_file with
                  | None -> Ok ()
                  | Some path -> open_log_file_res path
                in
                match open_res with
                | Error m ->
                  Sched.release lock;
                  prerr_endline ("pp-cron: " ^ m);
                  1
                | Ok () ->
                  let stop_flag = ref false
                  and reload_flag = ref false
                  and reopen_flag = ref false in
                  Sys.set_signal Sys.sighup
                    (Sys.Signal_handle (fun _ -> reload_flag := true));
                  Sys.set_signal Sys.sigusr1
                    (Sys.Signal_handle (fun _ -> reopen_flag := true));
                  Sys.set_signal Sys.sigterm
                    (Sys.Signal_handle (fun _ -> stop_flag := true));
                  Sys.set_signal Sys.sigint
                    (Sys.Signal_handle (fun _ -> stop_flag := true));
                  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
                  let now = Unix.gettimeofday () in
                  if from_ver < to_ver then
                    log_msg
                      (Printf.sprintf "migrated store user_version %d -> %d"
                         from_ver to_ver);
                  finalize_crashed_runs ~state_dir:cfg.state_dir ~now;
                  let last_fired = load_last_fired (last_fired_path cfg.state_dir) in
                  let state = make_state ~cfg ~now ~jobs ~ordered ~last_fired in
                  schedule_jobs_into_heap ~include_catchup:true ~now state;
                  List.iter (fun name -> Sched.push state.heap (now, name)) cfg.fire_now;
                  write_jobs_snapshot ~state_dir:cfg.state_dir ~box:cfg.box
                    state.ordered_jobs;
                  write_status ~running_flag:true ~now state;
                  log_msg
                    (Printf.sprintf "started box=%s pid=%d jobs=%d" cfg.box
                       (Unix.getpid ()) (List.length ordered));
                  let ticks = ref 0 in
                  let keep_going () =
                    not !stop_flag
                    && match cfg.max_ticks with Some m -> !ticks < m | None -> true
                  in
                  Fun.protect
                    ~finally:(fun () ->
                      shutdown_children state;
                      Sched.release lock;
                      log_msg "stopped";
                      close_log_file ())
                    (fun () ->
                      while keep_going () do
                        if !reopen_flag then begin
                          reopen_flag := false;
                          match cfg.log_file with
                          | Some path -> (
                            match open_log_file_res path with
                            | Ok () -> log_msg ("reopened log file " ^ path)
                            | Error m ->
                              prerr_endline ("pp-cron: failed reopening: " ^ m))
                          | None -> log_msg "received SIGUSR1 (logging to stderr)"
                        end;
                        if !reload_flag then begin
                          reload_flag := false;
                          reload_jobs ~now:(Unix.gettimeofday ()) state
                        end;
                        step ~now:(Unix.gettimeofday ()) state;
                        incr ticks;
                        if keep_going () then
                          sleep_until_next ~now:(Unix.gettimeofday ()) state
                      done);
                  0)))))

let pid_alive pid =
  if pid <= 0 then false
  else
    try
      Unix.kill pid 0;
      true
    with
    | Unix.Unix_error (Unix.EPERM, _, _) -> true
    | Unix.Unix_error _ -> false

let json_field key src =
  let needle = "\"" ^ key ^ "\":" in
  let nlen = String.length needle and slen = String.length src in
  let rec find i =
    if i + nlen > slen then None
    else if String.sub src i nlen = needle then Some (i + nlen)
    else find (i + 1)
  in
  match find 0 with
  | None -> None
  | Some idx ->
    if idx < slen && src.[idx] = '"' then (
      let rec end_str j =
        if j >= slen then slen
        else if src.[j] = '\\' then end_str (j + 2)
        else if src.[j] = '"' then j
        else end_str (j + 1)
      in
      let e = end_str (idx + 1) in
      Some (String.sub src (idx + 1) (e - idx - 1)))
    else
      let rec end_num j =
        if j >= slen then j
        else match src.[j] with ',' | '}' | ']' | ' ' | '\n' -> j | _ -> end_num (j + 1)
      in
      let e = end_num idx in
      Some (String.sub src idx (e - idx))

(** Read local daemon status and exit 0 when alive, 1 when stopped/missing. *)
let status ~(state_dir : string) : int =
  let spath = status_path state_dir in
  let pid_from_file =
    match Spec.read_file (pid_path state_dir) with
    | Ok s -> int_of_string_opt (String.trim s)
    | Error _ -> None
  in
  match Spec.read_file spath with
  | Error _ -> (
    match pid_from_file with
    | Some pid when pid_alive pid ->
      Printf.printf "state: alive\npid: %d\nstate_dir: %s\n" pid state_dir;
      0
    | _ ->
      Printf.printf "state: stopped\nstate_dir: %s\n" state_dir;
      1)
  | Ok raw ->
    let box = Option.value (json_field "box" raw) ~default:"unknown" in
    let running_s = Option.value (json_field "running" raw) ~default:"false" in
    let pid =
      match json_field "pid" raw |> Fun.flip Option.bind int_of_string_opt with
      | Some p -> Some p
      | None -> pid_from_file
    in
    let ts = json_field "ts" raw |> Fun.flip Option.bind float_of_string_opt in
    let jobs_loaded =
      Option.value (json_field "jobs_loaded" raw) ~default:"0"
    in
    let in_flight = Option.value (json_field "in_flight" raw) ~default:"0" in
    let pending = Option.value (json_field "pending_outbox" raw) ~default:"0" in
    let uptime = Option.value (json_field "uptime_s" raw) ~default:"0" in
    let alive =
      running_s = "true"
      && (match pid with Some p -> pid_alive p | None -> false)
      && Heartbeat.liveness ~last_beat:ts ~now:(Unix.gettimeofday ()) = `Alive
    in
    let shipper =
      match Spec.read_file (Filename.concat state_dir "shipper-status.json") with
      | Ok shipper_raw ->
        Option.value (json_field "state" shipper_raw) ~default:"unknown"
      | Error _ -> "none"
    in
    let dead_letter = count_run_files (Filename.concat state_dir "dead_letter") in
    let pending_n = count_run_files (outbox_dir state_dir) in
    let backpressure = Outbox.backpressured ~pending:pending_n () in
    Printf.printf
      "state: %s\nbox: %s\npid: %s\nuptime_s: %s\njobs_loaded: %s\nin_flight: %s\npending_outbox: %s\nshipper: %s\ndead_letter: %d\nbackpressure: %b\nstatus_json: %s\n"
      (if alive then "alive" else "stopped")
      box
      (match pid with Some p -> string_of_int p | None -> "none")
      uptime jobs_loaded in_flight pending shipper dead_letter backpressure spath;
    if alive then 0 else 1
