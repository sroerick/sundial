(* pp-cron ship: the box-side shipper.

   One process, one Eio runtime, no threads. The scheduler daemon runs it as
   a child through Unix.fork + Unix.execv, so `pp-cron run` never touches Eio
   and never forks after Eio starts (handoff section 3.2).

   The loop is deliberately dumb: post the schedule snapshot when it changed,
   drain the outbox in batches of [Outbox.batch_size], post a heartbeat every
   60s, and let [Outbox.decide] own backoff and dead-lettering. Only a 2xx
   removes an outbox file. Nothing here logs a token or a payload. *)

let default_poll_interval = 5.0
let heartbeat_interval = Heartbeat.interval
let default_dead_letter_dir = "dead_letter"

type config = {
  state_dir : string;
  box : string;
  central : string;          (* base URL, e.g. https://www.wyo.town *)
  token : string;            (* never printed, never persisted here *)
  poll_interval : float;
}

(* Two counters per run: [total] feeds exponential backoff on 5xx and
   transport errors, [client_errors] feeds the three-4xx dead-letter rule.
   Keeping them apart means two network failures do not shorten the client
   error budget. *)
type attempts = { total : int; client_errors : int }

let zero_attempts = { total = 0; client_errors = 0 }

type status = {
  mutable st_box : string;
  mutable st_pid : int;
  mutable st_ts : float;
  mutable st_state : string;        (* starting | idle | backoff | stopped *)
  mutable st_pending : int;
  mutable st_dead_letter : int;
  mutable st_backpressure : bool;
  mutable st_last_snapshot : float option;
  mutable st_last_heartbeat : float option;
  mutable st_last_error : string option;
}

type entry = { file : string; run : Spec.run; created_at : float }

type drain = [ `Done | `Backoff of float ]

(* ------------------------------------------------------------------ *)
(* Files                                                               *)
(* ------------------------------------------------------------------ *)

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

let read_file_opt path =
  match Spec.read_file path with Ok s -> Some s | Error _ -> None

let outbox_dir state_dir = Filename.concat state_dir "outbox"
let dead_letter_dir state_dir = Filename.concat state_dir default_dead_letter_dir
let snapshot_path state_dir = Filename.concat state_dir "jobs-snapshot.json"
let shipped_path state_dir = Filename.concat state_dir "jobs-snapshot.shipped"
let heartbeat_path state_dir = Filename.concat state_dir "heartbeat.json"
let status_path state_dir = Filename.concat state_dir "shipper-status.json"
let attempts_path state_dir = Filename.concat state_dir "shipper-attempts.json"

let run_files dir =
  match Sys.readdir dir with
  | exception Sys_error _ -> []
  | names ->
    Array.to_list names
    |> List.filter (fun n -> Filename.check_suffix n Spec.record_suffix)
    |> List.sort String.compare

let count_run_files dir = List.length (run_files dir)

(* ------------------------------------------------------------------ *)
(* Status                                                              *)
(* ------------------------------------------------------------------ *)

let initial_status cfg =
  { st_box = cfg.box;
    st_pid = Unix.getpid ();
    st_ts = Unix.gettimeofday ();
    st_state = "starting";
    st_pending = 0;
    st_dead_letter = 0;
    st_backpressure = false;
    st_last_snapshot = None;
    st_last_heartbeat = None;
    st_last_error = None }

let json_float_opt = function Some f -> `Float f | None -> `Null
let json_string_opt = function Some s -> `String s | None -> `Null

let status_json st =
  `Assoc
    [ ("box", `String st.st_box);
      ("pid", `Int st.st_pid);
      ("ts", `Float st.st_ts);
      ("state", `String st.st_state);
      ("pending_outbox", `Int st.st_pending);
      ("dead_letter", `Int st.st_dead_letter);
      ("backpressure", `Bool st.st_backpressure);
      ("last_snapshot_ts", json_float_opt st.st_last_snapshot);
      ("last_heartbeat_ts", json_float_opt st.st_last_heartbeat);
      ("last_error", json_string_opt st.st_last_error) ]

let write_status state_dir st =
  mkdir_p state_dir;
  write_atomic ~path:(status_path state_dir)
    (Yojson.Safe.to_string (status_json st) ^ "\n")

let refresh_counts state_dir st =
  st.st_pending <- count_run_files (outbox_dir state_dir);
  st.st_dead_letter <- count_run_files (dead_letter_dir state_dir);
  st.st_backpressure <- Outbox.backpressured ~pending:st.st_pending ()

(* ------------------------------------------------------------------ *)
(* Attempts (survives restarts so three 4xx stay three 4xx)            *)
(* ------------------------------------------------------------------ *)

let attempts_of_json = function
  | `Assoc fields ->
    let tbl = Hashtbl.create 64 in
    List.iter
      (fun (k, v) ->
        match v with
        | `Assoc fs ->
          let get key =
            match List.assoc_opt key fs with
            | Some (`Int n) -> n
            | Some (`Intlit s) -> Option.value (int_of_string_opt s) ~default:0
            | _ -> 0
          in
          Hashtbl.replace tbl k
            { total = get "total"; client_errors = get "client_errors" }
        | _ -> ())
      fields;
    tbl
  | _ -> Hashtbl.create 64

let load_attempts state_dir =
  match read_file_opt (attempts_path state_dir) with
  | None -> Hashtbl.create 64
  | Some raw -> (
    try attempts_of_json (Yojson.Safe.from_string raw)
    with _ -> Hashtbl.create 64)

let save_attempts state_dir tbl =
  let fields =
    Hashtbl.fold
      (fun k v acc ->
        ( k,
          `Assoc [ ("total", `Int v.total);
                   ("client_errors", `Int v.client_errors) ] )
        :: acc)
      tbl []
    |> List.sort (fun (a, _) (b, _) -> String.compare a b)
  in
  write_atomic ~path:(attempts_path state_dir)
    (Yojson.Safe.to_string (`Assoc fields) ^ "\n")

(* ------------------------------------------------------------------ *)
(* HTTP                                                                *)
(* ------------------------------------------------------------------ *)

let join_url base path =
  let n = String.length base in
  let base =
    if n > 0 && base.[n - 1] = '/' then String.sub base 0 (n - 1) else base
  in
  base ^ path

let http_ok code = code >= 200 && code <= 299

let post ~env ~sw ~cfg ~path ~body =
  Http_client.request ~env ~sw
    ~headers:
      [ ("authorization", "Bearer " ^ cfg.token);
        ("content-type", "application/json");
        ("user-agent", "pp-cron-ship") ]
    ~body ~meth:"POST" ~url:(join_url cfg.central path) ()

let ship_snapshot ~env ~sw ~cfg ~st ~now =
  match read_file_opt (snapshot_path cfg.state_dir) with
  | None -> ()
  | Some body ->
    let digest = Digest.to_hex (Digest.string body) in
    if read_file_opt (shipped_path cfg.state_dir) = Some digest then ()
    else (
      match post ~env ~sw ~cfg ~path:"/api/cron/jobs" ~body with
      | Ok (code, _) when http_ok code ->
        write_atomic ~path:(shipped_path cfg.state_dir) digest;
        st.st_last_snapshot <- Some now
      | Ok (code, _) ->
        st.st_last_error <- Some (Printf.sprintf "jobs snapshot: http %d" code)
      | Error m -> st.st_last_error <- Some ("jobs snapshot: " ^ m))

let ship_heartbeat ~env ~sw ~cfg ~st ~now =
  match read_file_opt (heartbeat_path cfg.state_dir) with
  | None -> ()
  | Some body -> (
    match post ~env ~sw ~cfg ~path:"/api/cron/heartbeat" ~body with
    | Ok (code, _) when http_ok code -> st.st_last_heartbeat <- Some now
    | Ok (code, _) ->
      st.st_last_error <- Some (Printf.sprintf "heartbeat: http %d" code)
    | Error m -> st.st_last_error <- Some ("heartbeat: " ^ m))

let heartbeat_due st now =
  match st.st_last_heartbeat with
  | None -> true
  | Some t -> now -. t >= heartbeat_interval

(* ------------------------------------------------------------------ *)
(* Outbox                                                              *)
(* ------------------------------------------------------------------ *)

let collect_outbox state_dir =
  let dir = outbox_dir state_dir in
  let good = ref [] and bad = ref [] in
  List.iter
    (fun name ->
      let file = Filename.concat dir name in
      match Spec.read_record file with
      | Error m -> bad := (file, m) :: !bad
      | Ok r ->
        if not (Spec.record_matches_evidence r) then
          bad := (file, "evidence does not match the record's payload") :: !bad
        else
          let created_at =
            match Unix.stat file with
            | st -> st.Unix.st_mtime
            | exception Unix.Unix_error _ -> r.Spec.started
          in
          good := { file; run = r; created_at } :: !good)
    (run_files dir);
  (List.rev !good, List.rev !bad)

let unique_dest dir base =
  let rec go i =
    let name = if i = 0 then base else Printf.sprintf "%s.%d" base i in
    let path = Filename.concat dir name in
    if Sys.file_exists path then go (i + 1) else path
  in
  go 0

(* The reason is a parse or policy message, never the payload. *)
let dead_letter_file ~state_dir ~st file reason =
  let dir = dead_letter_dir state_dir in
  mkdir_p dir;
  let dest = unique_dest dir (Filename.basename file) in
  (try Sys.rename file dest with Sys_error _ -> ());
  write_atomic ~path:(dest ^ ".reason") (reason ^ "\n");
  st.st_dead_letter <- st.st_dead_letter + 1

let row_of_entry ~attempts (e : entry) =
  let a =
    match Hashtbl.find_opt attempts e.run.Spec.run_id with
    | Some a -> a
    | None -> zero_attempts
  in
  ( Outbox.
      { run_id = e.run.Spec.run_id;
        payload = "";
        created_at = e.created_at;
        attempts = a.total },
    a )

let sort_entries entries =
  List.sort
    (fun a b ->
      match Float.compare a.created_at b.created_at with
      | 0 -> String.compare a.run.Spec.run_id b.run.Spec.run_id
      | c -> c)
    entries

(* Batch selection is Outbox.batch over the verified entries, oldest first. *)
let select_batch ~attempts entries =
  let entries = sort_entries entries in
  Outbox.batch (List.map (fun e -> fst (row_of_entry ~attempts e)) entries)

let take n xs =
  let rec go n = function
    | [] -> []
    | _ when n <= 0 -> []
    | x :: rest -> x :: go (n - 1) rest
  in
  go n xs

let outcome_of_status code =
  if code >= 400 && code < 500 then `Client_error code else `Server_error code

let apply_decisions ~state_dir ~st ~attempts batch outcome =
  let backoff = ref 0.0 in
  List.iter
    (fun e ->
      let row, a = row_of_entry ~attempts e in
      let decision_row =
        match outcome with
        | `Client_error _ -> { row with Outbox.attempts = a.client_errors }
        | _ -> row
      in
      match
        Outbox.decide ~rand:(fun () -> Random.float 1.0) decision_row outcome
      with
      | `Delete ->
        (try Sys.remove e.file with Sys_error _ -> ());
        Hashtbl.remove attempts e.run.Spec.run_id
      | `Retry_after delay ->
        let next =
          match outcome with
          | `Client_error _ ->
            { total = a.total + 1; client_errors = a.client_errors + 1 }
          | _ -> { a with total = a.total + 1 }
        in
        Hashtbl.replace attempts e.run.Spec.run_id next;
        if delay > !backoff then backoff := delay
      | `Dead_letter reason ->
        Hashtbl.remove attempts e.run.Spec.run_id;
        dead_letter_file ~state_dir ~st e.file reason)
    batch;
  !backoff

let drop n xs =
  let rec go n = function
    | [] -> []
    | xs when n <= 0 -> xs
    | _ :: rest -> go (n - 1) rest
  in
  go n xs

let drain_outbox ~env ~sw ~cfg ~st ~now =
  st.st_ts <- now;
  let attempts = load_attempts cfg.state_dir in
  let good, bad = collect_outbox cfg.state_dir in
  List.iter
    (fun (file, reason) ->
      dead_letter_file ~state_dir:cfg.state_dir ~st file reason)
    bad;
  let rec post_batches rows =
    match rows with
    | [] -> `Done
      | _ ->
        let rows = sort_entries rows in
        let selected =
          Outbox.batch (List.map (fun e -> fst (row_of_entry ~attempts e)) rows)
        in
        let batch = take (List.length selected) rows in
        let request : Wire.cron_runs_request =
          { box = cfg.box;
            runs = List.map (fun e -> Wire.cron_run_of_spec e.run) batch }
        in
        let body = Yojson.Safe.to_string (Wire.encode_cron_runs_request request) in
        (match post ~env ~sw ~cfg ~path:"/api/cron/runs" ~body with
         | Ok (code, _) when http_ok code ->
           List.iter
             (fun e ->
               (try Sys.remove e.file with Sys_error _ -> ());
               Hashtbl.remove attempts e.run.Spec.run_id)
             batch;
           save_attempts cfg.state_dir attempts;
           let rest = drop (List.length batch) rows in
           if rest = [] then `Done else post_batches rest
       | Ok (code, _) ->
         let delay =
           apply_decisions ~state_dir:cfg.state_dir ~st ~attempts batch
             (outcome_of_status code)
         in
         save_attempts cfg.state_dir attempts;
         `Backoff delay
       | Error m ->
         let delay =
           apply_decisions ~state_dir:cfg.state_dir ~st ~attempts batch
             (`Transport m)
         in
         save_attempts cfg.state_dir attempts;
         `Backoff delay)
  in
  let result = post_batches good in
  (match result with
   | `Done -> ()
   | `Backoff d ->
     st.st_last_error <- Some (Printf.sprintf "outbox: retrying in %.0fs" d));
  refresh_counts cfg.state_dir st;
  result

(* ------------------------------------------------------------------ *)
(* One pass / the loop                                                 *)
(* ------------------------------------------------------------------ *)

let ship_once ~env ~sw ?(now = Unix.gettimeofday ()) ~force_heartbeat cfg =
  let st = initial_status cfg in
  st.st_ts <- now;
  st.st_last_error <- None;
  ship_snapshot ~env ~sw ~cfg ~st ~now;
  let result = drain_outbox ~env ~sw ~cfg ~st ~now in
  (match result with
   | `Done -> st.st_state <- "idle"
   | `Backoff _ -> st.st_state <- "backoff");
  if force_heartbeat || heartbeat_due st now then
    ship_heartbeat ~env ~sw ~cfg ~st ~now;
  st.st_ts <- Unix.gettimeofday ();
  refresh_counts cfg.state_dir st;
  write_status cfg.state_dir st;
  result

let nap clock stop seconds =
  let deadline = Unix.gettimeofday () +. seconds in
  let rec go () =
    if (not !stop) && Unix.gettimeofday () < deadline then begin
      let remaining = deadline -. Unix.gettimeofday () in
      Eio.Time.sleep clock (Float.min 0.2 (Float.max 0.0 remaining));
      go ()
    end
  in
  go ()

let install_signals stop =
  let handler _ = stop := true in
  Sys.set_signal Sys.sigterm (Sys.Signal_handle handler);
  Sys.set_signal Sys.sigint (Sys.Signal_handle handler);
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore

let run_loop cfg =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  mkdir_p (outbox_dir cfg.state_dir);
  mkdir_p (dead_letter_dir cfg.state_dir);
  let clock = Eio.Stdenv.clock env in
  let stop = ref false in
  install_signals stop;
  let st = initial_status cfg in
  let next_drain = ref 0.0 in
  while not !stop do
    let now = Unix.gettimeofday () in
    st.st_ts <- now;
    st.st_last_error <- None;
    ship_snapshot ~env ~sw ~cfg ~st ~now;
    if now >= !next_drain then (
      match drain_outbox ~env ~sw ~cfg ~st ~now with
      | `Done ->
        st.st_state <- "idle";
        next_drain := now
      | `Backoff d ->
        st.st_state <- "backoff";
        next_drain := now +. Float.max 1.0 d);
    if heartbeat_due st now then ship_heartbeat ~env ~sw ~cfg ~st ~now;
    refresh_counts cfg.state_dir st;
    write_status cfg.state_dir st;
    nap clock stop cfg.poll_interval
  done;
  st.st_state <- "stopped";
  st.st_ts <- Unix.gettimeofday ();
  refresh_counts cfg.state_dir st;
  write_status cfg.state_dir st;
  0

let run ?(once = false) cfg =
  if once then begin
    Eio_main.run @@ fun env ->
    Eio.Switch.run @@ fun sw ->
    ignore (ship_once ~env ~sw ~force_heartbeat:true cfg);
    0
  end
  else run_loop cfg
