(* pp-cron serve: the central observability HTTP node.

   The factory surface (/healthz, /api/healthz, /api/logs, /api/sessions) and
   its error mapping mirror observability/service.py; the Sundial telemetry
   surface (/api/cron/) uses the same envelope. Every response is JSON with
   Content-Length and Cache-Control: no-store, request bodies are never
   logged, and exception text never reaches a response.

   Connection shape follows tuna/server/lib/web.ml: one connection switch per
   socket, one handler fiber forked on that switch, a body cap that answers
   413 + Connection: close before reading, a body deadline, and an error
   handler that always answers so a bad request cannot leave the connection
   in httpun's error state. *)

let default_max_body_bytes = 16 * 1024 * 1024
let default_body_timeout = 30.0

type t = {
  config : Obs_config.t;
  backend : Obs_db.backend;
  max_body_bytes : int;
  body_timeout : float;
  now : unit -> float;
  maintenance : bool;
  task_surface : Task_surface.sources option;
  public_factory_cache : (float * string) option ref;
  public_factory_mutex : Eio.Mutex.t;
}

let create ?(max_body_bytes = default_max_body_bytes)
    ?(body_timeout = default_body_timeout) ?(now = Unix.gettimeofday)
    ?(maintenance = true) ?task_surface ~config ~backend () =
  { config;
    backend;
    max_body_bytes;
    body_timeout;
    now;
    maintenance;
    task_surface;
    public_factory_cache = ref None;
    public_factory_mutex = Eio.Mutex.create () }

exception Bad_request of string
exception Payload_too_large
exception Forbidden of string
exception Unauthorized
exception Unavailable of string

(* ------------------------------------------------------------------ *)
(* Request helpers                                                     *)
(* ------------------------------------------------------------------ *)

let header_ci headers name =
  let lower = String.lowercase_ascii name in
  List.find_map
    (fun (key, value) ->
       if String.lowercase_ascii key = lower then Some value else None)
    headers

let hex_value = function
  | '0' .. '9' as c -> Some (Char.code c - Char.code '0')
  | 'a' .. 'f' as c -> Some (Char.code c - Char.code 'a' + 10)
  | 'A' .. 'F' as c -> Some (Char.code c - Char.code 'A' + 10)
  | _ -> None

let pct_decode s =
  let buffer = Buffer.create (String.length s) in
  let length = String.length s in
  let rec go i =
    if i >= length then Buffer.contents buffer
    else if s.[i] = '%' && i + 2 < length then
      match (hex_value s.[i + 1], hex_value s.[i + 2]) with
      | Some high, Some low ->
        Buffer.add_char buffer (Char.chr ((high lsl 4) lor low));
        go (i + 3)
      | _ ->
        Buffer.add_char buffer s.[i];
        go (i + 1)
    else if s.[i] = '+' then begin
      Buffer.add_char buffer ' ';
      go (i + 1)
    end
    else begin
      Buffer.add_char buffer s.[i];
      go (i + 1)
    end
  in
  go 0

let path_of_target target =
  match String.index_opt target '?' with
  | None -> target
  | Some i -> String.sub target 0 i

let query_of_target target =
  match String.index_opt target '?' with
  | None -> []
  | Some i ->
    let query = String.sub target (i + 1) (String.length target - i - 1) in
    if query = "" then []
    else
      String.split_on_char '&' query
      |> List.filter_map (fun pair ->
          if pair = "" then None
          else
            match String.index_opt pair '=' with
            | None -> Some (pct_decode pair, "")
            | Some j ->
              Some
                ( pct_decode (String.sub pair 0 j),
                  pct_decode
                    (String.sub pair (j + 1) (String.length pair - j - 1)) ))

(* ------------------------------------------------------------------ *)
(* JSON                                                                *)
(* ------------------------------------------------------------------ *)

let error_body message =
  `Assoc [ ("ok", `Bool false); ("error", `String message) ]

let json_of_int_option = function None -> `Null | Some n -> `Int n
let json_of_float_option = function None -> `Null | Some f -> `Float f
let json_of_string_option = function None -> `Null | Some s -> `String s

let json_of_int64_option = function
  | None -> `Null
  | Some n -> `Intlit (Int64.to_string n)

let json_of_run (row : Obs_db.run_row) =
  `Assoc
    [ ("box", `String row.Obs_db.box);
      ("run_id", `String row.run_id);
      ("job", `String row.job);
      ("occurrence", `Float row.occurrence);
      ("started", `Float row.started);
      ("finished", json_of_float_option row.finished);
      ("exit_code", json_of_int_option row.exit_code);
      ("signal", json_of_int_option row.signal);
      ("verdict", `String (Obs_db.verdict_to_string row.verdict));
      ("failure_class", json_of_string_option row.failure_class);
      ("attempt", `Int row.attempt);
      ("log_tail", `String row.log_tail);
      ("log_bytes", json_of_int64_option row.log_bytes);
      ("evidence", `String row.evidence);
      ("received_at", `Float row.received_at) ]

let json_of_job_row (row : Obs_db.job_row) =
  `Assoc
    [ ("box", `String row.Obs_db.box);
      ("job", `String row.job);
      ("schedule", `String row.schedule);
      ("tz", `String row.tz);
      ("heartbeat_s", `Int row.heartbeat_s);
      ("timeout_s", `Int row.timeout_s);
      ("tags", `List (List.map (fun tag -> `String tag) row.tags));
      ("seen_at", `Float row.seen_at) ]

let json_of_job_summary (job : Obs_db.job_summary) =
  `Assoc
    [ ("job", `String job.Obs_db.job);
      ("schedule", `String job.schedule);
      ("tz", `String job.tz);
      ("heartbeat_s", `Int job.heartbeat_s);
      ("timeout_s", `Int job.timeout_s);
      ("tags", `List (List.map (fun tag -> `String tag) job.tags));
      ("last_run", (match job.last_run with None -> `Null | Some r -> json_of_run r));
      ("last_ok", json_of_float_option job.last_ok);
      ("missing", `Int job.missing) ]

let json_of_box_summary (box : Obs_db.box_summary) =
  `Assoc
    [ ("box", `String box.Obs_db.box);
      ("live", `Bool box.live);
      ("last_beat", json_of_float_option box.last_beat);
      ("jobs_loaded", json_of_int_option box.jobs_loaded);
      ("pending_outbox", json_of_int_option box.pending_outbox);
      ("in_flight", json_of_int_option box.in_flight);
      ("jobs", `List (List.map json_of_job_summary box.jobs)) ]

(* ------------------------------------------------------------------ *)
(* Responses                                                           *)
(* ------------------------------------------------------------------ *)

let send_raw_json ?(cache_control = "no-store") ?(headers = []) reqd status body =
  let headers =
    ("Content-Type", "application/json")
    :: ("Content-Length", string_of_int (String.length body))
    :: ("Cache-Control", cache_control)
    :: headers
  in
  let response =
    Httpun.Response.create
      ~headers:(Httpun.Headers.of_list headers)
      (Httpun.Status.of_code status)
  in
  try Httpun.Reqd.respond_with_string reqd response body with _ -> ()

let send_json ?(headers = []) reqd status json =
  send_raw_json ~headers reqd status (Yojson.Safe.to_string json)

let tmp_seq = Atomic.make 0

let rec mkdir_p dir =
  if dir = "" || dir = "/" || dir = "." then ()
  else if Sys.file_exists dir then ()
  else begin
    mkdir_p (Filename.dirname dir);
    try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
  end

let write_file_atomic path content =
  let dir = Filename.dirname path in
  let base = Filename.basename path in
  mkdir_p dir;
  let seq = Atomic.fetch_and_add tmp_seq 1 in
  let tmp =
    Filename.concat dir
      (Printf.sprintf ".%s.tmp.%d.%d" base (Unix.getpid ()) seq)
  in
  try
    let oc = open_out_bin tmp in
    Fun.protect
      ~finally:(fun () -> close_out_noerr oc)
      (fun () ->
        output_string oc content;
        flush oc);
    Unix.chmod tmp 0o644;
    Unix.rename tmp path
  with exn ->
    (try Unix.unlink tmp with _ -> ());
    raise exn

let get_public_factory_body t ~force_refresh =
  let ttl = t.config.Obs_config.public_factory_cache_seconds in
  let now = t.now () in
  let cached =
    if force_refresh || ttl <= 0 then None
    else
      Eio.Mutex.use_ro t.public_factory_mutex (fun () ->
          match !(t.public_factory_cache) with
          | Some (ts, body) when now -. ts < float_of_int ttl -> Some body
          | _ -> None)
  in
  match cached with
  | Some body -> body
  | None ->
    let doc = t.backend.Obs_db.latest_public_factory () in
    let body = Yojson.Safe.to_string doc in
    let fetched_at = t.now () in
    Eio.Mutex.use_rw ~protect:true t.public_factory_mutex (fun () ->
        if ttl > 0 then t.public_factory_cache := Some (fetched_at, body)
        else t.public_factory_cache := None);
    (match t.config.Obs_config.public_factory_out with
     | Some path -> (
       try write_file_atomic path body
       with
       | Eio.Cancel.Cancelled _ as exn -> raise exn
       | exn ->
         Printf.eprintf "pp-cron serve: failed writing %s: %s\n%!" path
           (Printexc.to_string exn))
     | None -> ());
    body

let invalidate_public_factory t ~refresh_file =
  Eio.Mutex.use_rw ~protect:true t.public_factory_mutex (fun () ->
      t.public_factory_cache := None);
  if refresh_file && Option.is_some t.config.Obs_config.public_factory_out then
    try ignore (get_public_factory_body t ~force_refresh:true)
    with Eio.Cancel.Cancelled _ as exn -> raise exn | _ -> ()

let close_header = [ ("Connection", "close") ]

(* ------------------------------------------------------------------ *)
(* Authentication                                                      *)
(* ------------------------------------------------------------------ *)

let bearer_of_headers headers =
  match header_ci headers "authorization" with
  | Some header
    when String.length header >= 7
         && String.sub header 0 7 = "Bearer " ->
    Some (String.sub header 7 (String.length header - 7))
  | _ -> None

let authenticate t headers =
  match bearer_of_headers headers with
  | None -> None
  | Some bearer -> Obs_config.authenticate t.config bearer

let require_box principal box =
  match principal with
  | Obs_config.Admin -> ()
  | Obs_config.Box own ->
    if not (String.equal own box) then
      raise (Forbidden "box does not match token")

let confine principal wanted =
  match (principal, wanted) with
  | Obs_config.Admin, box -> box
  | Obs_config.Box own, None -> Some own
  | Obs_config.Box own, Some other ->
    if String.equal own other then Some own
    else raise (Forbidden "box does not match token")

(* ------------------------------------------------------------------ *)
(* Body reading                                                        *)
(* ------------------------------------------------------------------ *)

let read_body ?(max_bytes = max_int) reqd =
  let body = Httpun.Reqd.request_body reqd in
  let promise, resolver = Eio.Promise.create () in
  let buffer = Buffer.create 1024 in
  let settled = ref false in
  let resolve value =
    if not !settled then begin
      settled := true;
      Eio.Promise.resolve resolver value
    end
  in
  let rec schedule () =
    Httpun.Body.Reader.schedule_read body
      ~on_eof:(fun () -> resolve (`Ok (Buffer.contents buffer)))
      ~on_read:(fun chunk ~off ~len ->
        if Buffer.length buffer + len > max_bytes then resolve `Too_large
        else begin
          Buffer.add_string buffer (Bigstringaf.substring chunk ~off ~len);
          schedule ()
        end)
  in
  schedule ();
  Eio.Promise.await promise

let read_json t ~clock reqd headers =
  if Option.is_some (header_ci headers "transfer-encoding") then
    raise (Bad_request "transfer encoding is not supported");
  let length_header =
    match header_ci headers "content-length" with
    | Some value -> value
    | None -> raise (Bad_request "Content-Length is required")
  in
  let length =
    match int_of_string_opt (String.trim length_header) with
    | Some value -> value
    | None -> raise (Bad_request "Content-Length must be an integer")
  in
  if length < 0 then raise (Bad_request "Content-Length must not be negative");
  if length > t.max_body_bytes then raise Payload_too_large;
  let content_type =
    match header_ci headers "content-type" with Some value -> value | None -> ""
  in
  let media_type =
    match String.index_opt content_type ';' with
    | Some i -> String.sub content_type 0 i
    | None -> content_type
  in
  if String.lowercase_ascii (String.trim media_type) <> "application/json" then
    raise (Bad_request "Content-Type must be application/json");
  let body =
    match
      Eio.Time.with_timeout_exn clock t.body_timeout (fun () ->
          read_body ~max_bytes:t.max_body_bytes reqd)
    with
    | `Ok body -> body
    | `Too_large -> raise Payload_too_large
  in
  if String.length body <> length then
    raise (Bad_request "incomplete request body");
  try Wire.parse_json_strict body
  with Wire.Validation_error message -> raise (Bad_request message)

(* ------------------------------------------------------------------ *)
(* Routes                                                              *)
(* ------------------------------------------------------------------ *)

type route =
  | Health
  | Logs
  | Sessions
  | Cron_runs
  | Cron_jobs
  | Cron_heartbeat
  | Cron_summary
  | Cron_lens
  | Cron_maintenance
  | Task_surface
  | Public_factory

let route_of_path = function
  | "/healthz" | "/api/healthz" -> Some Health
  | "/api/logs" -> Some Logs
  | "/api/sessions" -> Some Sessions
  | "/api/cron/runs" -> Some Cron_runs
  | "/api/cron/jobs" -> Some Cron_jobs
  | "/api/cron/heartbeat" -> Some Cron_heartbeat
  | "/api/cron/summary" -> Some Cron_summary
  | "/api/cron/lens" -> Some Cron_lens
  | "/api/cron/maintenance" -> Some Cron_maintenance
  | "/api/task-surface" -> Some Task_surface
  | "/api/public/factory" | "/api/logs/public/factory" -> Some Public_factory
  | _ -> None

let methods_of = function
  | Health -> [ "GET" ]
  | Logs | Sessions | Cron_heartbeat | Cron_maintenance -> [ "POST" ]
  | Cron_runs | Cron_jobs -> [ "GET"; "POST" ]
  | Cron_summary | Cron_lens -> [ "GET" ]
  | Task_surface -> [ "GET" ]
  | Public_factory -> [ "GET" ]

(* ------------------------------------------------------------------ *)
(* Handlers                                                            *)
(* ------------------------------------------------------------------ *)

let health t reqd =
  let healthy = try t.backend.Obs_db.ping () with _ -> false in
  if healthy then
    send_json reqd 200
      (`Assoc [ ("status", `String "ok"); ("database", `String "ok") ])
  else
    send_json reqd 503
      (`Assoc
         [ ("status", `String "unavailable");
           ("database", `String "unavailable") ])

let write_logs t ~clock reqd principal headers =
  let document = read_json t ~clock reqd headers in
  let box, events = Wire.parse_logs document in
  require_box principal box;
  let counts = t.backend.Obs_db.insert_logs box events in
  if List.exists (fun (e : Wire.event) -> Obs_db.is_factory_live_payload e.payload_json) events then
    invalidate_public_factory t ~refresh_file:true;
  send_json reqd 200
    (`Assoc
       [ ("ok", `Bool true);
         ("box", `String box);
         ("accepted", `Int counts.Obs_db.accepted);
         ("inserted", `Int counts.inserted);
         ("duplicates", `Int counts.duplicates) ])

let write_sessions t ~clock reqd principal headers =
  let document = read_json t ~clock reqd headers in
  let box, sessions = Wire.parse_sessions document in
  require_box principal box;
  let counts = t.backend.Obs_db.upsert_sessions box sessions in
  send_json reqd 200
    (`Assoc
       [ ("ok", `Bool true);
         ("box", `String box);
         ("sessions", `Int counts.Obs_db.sessions);
         ("summaries_upserted", `Int counts.summaries_upserted);
         ("events", `Int counts.events);
         ("events_inserted", `Int counts.events_inserted);
         ("events_duplicate", `Int counts.events_duplicate) ])

let write_cron_runs t ~clock reqd principal headers =
  let document = read_json t ~clock reqd headers in
  let request = Wire.parse_cron_runs_request document in
  require_box principal request.Wire.box;
  let count = t.backend.Obs_db.upsert_cron_runs request.box request.runs in
  send_json reqd 200
    (`Assoc
       [ ("ok", `Bool true);
         ("box", `String request.box);
         ("runs", `Int count) ])

let write_cron_jobs t ~clock reqd principal headers =
  let document = read_json t ~clock reqd headers in
  let request = Wire.parse_cron_jobs_request document in
  require_box principal request.Wire.box;
  let count = t.backend.Obs_db.replace_cron_jobs request.box request.jobs in
  send_json reqd 200
    (`Assoc
       [ ("ok", `Bool true);
         ("box", `String request.box);
         ("jobs", `Int count) ])

let write_cron_heartbeat t ~clock reqd principal headers =
  let document = read_json t ~clock reqd headers in
  let beat = Wire.parse_cron_heartbeat_request ~now:(t.now ()) document in
  require_box principal beat.Heartbeat.box;
  t.backend.Obs_db.insert_cron_heartbeat beat;
  send_json reqd 200
    (`Assoc
       [ ("ok", `Bool true);
         ("box", `String beat.Heartbeat.box) ])

let run_maintenance t reqd principal =
  (match principal with
   | Obs_config.Admin -> ()
   | Obs_config.Box _ -> raise (Forbidden "admin token required"));
  let now = t.now () in
  let swept = t.backend.Obs_db.sweep_missing ~now () in
  let purge =
    t.backend.Obs_db.rollup_and_purge ~now
      ~run_retention_days:t.config.Obs_config.run_retention_days
      ~heartbeat_retention_days:t.config.Obs_config.heartbeat_retention_days ()
  in
  send_json ~headers:close_header reqd 200
    (`Assoc
       [ ("ok", `Bool true);
         ("swept", `Int swept);
         ("folded_runs", `Int purge.Obs_db.folded_runs);
         ("deleted_runs", `Int purge.deleted_runs);
         ("deleted_heartbeats", `Int purge.deleted_heartbeats) ])

let read_cron_runs t reqd principal query =
  let box = confine principal (List.assoc_opt "box" query) in
  let job = List.assoc_opt "job" query in
  let since =
    match List.assoc_opt "since" query with
    | None -> None
    | Some value -> (
      match float_of_string_opt (String.trim value) with
      | Some since when Float.is_finite since -> Some since
      | _ -> raise (Bad_request "since must be a finite number"))
  in
  let verdict =
    match List.assoc_opt "verdict" query with
    | None -> None
    | Some value -> (
      match value with
      | "ok" | "failed" | "timeout" | "missing" ->
        Some (Obs_db.verdict_of_string value)
      | _ -> raise (Bad_request "verdict must be ok, failed, timeout or missing"))
  in
  let limit =
    match List.assoc_opt "limit" query with
    | None -> Obs_db.default_limit
    | Some value when String.trim value = "" -> Obs_db.default_limit
    | Some value -> (
        match int_of_string_opt (String.trim value) with
        | Some limit when limit > 0 -> Obs_db.clamp_limit limit
        | _ -> raise (Bad_request "limit must be a positive integer"))
  in
  let rows =
    t.backend.Obs_db.list_cron_runs ?box ?job ?since ?verdict ~limit ()
  in
  send_json reqd 200
    (`Assoc
       [ ("ok", `Bool true);
         ("runs", `List (List.map json_of_run rows)) ])

let read_cron_jobs t reqd principal query =
  let box = confine principal (List.assoc_opt "box" query) in
  let rows = t.backend.Obs_db.list_cron_jobs ?box () in
  send_json reqd 200
    (`Assoc
       [ ("ok", `Bool true);
         ("jobs", `List (List.map json_of_job_row rows)) ])

let read_cron_summary t reqd principal query =
  let box = confine principal (List.assoc_opt "box" query) in
  let boxes = t.backend.Obs_db.cron_summary ?box ~now:(t.now ()) () in
  send_json reqd 200
    (`Assoc
       [ ("ok", `Bool true);
         ("boxes", `List (List.map json_of_box_summary boxes)) ])

let read_cron_lens t reqd principal query =
  let box = confine principal (List.assoc_opt "box" query) in
  let job = List.assoc_opt "job" query in
  let since =
    match List.assoc_opt "since" query with
    | None -> None
    | Some value -> (
      match float_of_string_opt (String.trim value) with
      | Some since when Float.is_finite since -> Some since
      | _ -> raise (Bad_request "since must be a finite number"))
  in
  let verdict =
    match List.assoc_opt "verdict" query with
    | None -> None
    | Some value -> (
      match value with
      | "ok" | "failed" | "timeout" | "missing" ->
        Some (Obs_db.verdict_of_string value)
      | _ -> raise (Bad_request "verdict must be ok, failed, timeout or missing"))
  in
  let limit =
    match List.assoc_opt "limit" query with
    | None -> Obs_db.default_limit
    | Some value when String.trim value = "" -> Obs_db.default_limit
    | Some value -> (
      match int_of_string_opt (String.trim value) with
      | Some limit when limit > 0 -> Obs_db.clamp_limit limit
      | _ -> raise (Bad_request "limit must be a positive integer"))
  in
  let space =
    match List.assoc_opt "space" query with
    | None -> Lens.default_space
    | Some raw -> (
      match Lens.validate_space raw with
      | Ok s -> s
      | Error msg -> raise (Bad_request msg))
  in
  let granularity =
    match List.assoc_opt "granularity" query with
    | None -> Lens.Run
    | Some raw -> (
      match Lens.granularity_of_string raw with
      | Ok g -> g
      | Error msg -> raise (Bad_request msg))
  in
  let rows =
    t.backend.Obs_db.list_cron_runs ?box ?job ?since ?verdict ~limit ()
  in
  let projection = Lens.project_runs ~space ~granularity rows in
  send_json reqd 200 (Lens.to_json projection)

(* ------------------------------------------------------------------ *)
(* Dispatch                                                            *)
(* ------------------------------------------------------------------ *)

let principal_or_unauthorized t headers =
  match authenticate t headers with
  | Some principal -> principal
  | None -> raise Unauthorized

let read_task_surface t reqd _principal query =
  match t.task_surface with
  | None -> raise (Unavailable "task surface is not configured")
  | Some sources ->
    let lane = Option.value (List.assoc_opt "lane" query) ~default:"all" in
    if not (List.mem lane Task_surface.all_lanes) then
      raise (Bad_request "lane must be cards, borg or all");
    let selection : Task_surface.selection =
      { lane;
        state = List.assoc_opt "state" query;
        project = List.assoc_opt "project" query }
    in
    let model =
      try Task_surface.load sources
      with Sys_error _ ->
        raise (Unavailable "task surface sources are unavailable")
    in
    send_json reqd 200 (Task_surface.render ~selection model)

let dispatch t ~clock reqd meth target headers = function
  | Health -> health t reqd
  | Logs -> write_logs t ~clock reqd (principal_or_unauthorized t headers) headers
  | Sessions ->
    write_sessions t ~clock reqd (principal_or_unauthorized t headers) headers
  | Cron_heartbeat ->
    write_cron_heartbeat t ~clock reqd (principal_or_unauthorized t headers)
      headers
  | Cron_maintenance ->
    run_maintenance t reqd (principal_or_unauthorized t headers)
  | Cron_runs ->
    let principal = principal_or_unauthorized t headers in
    if String.equal meth "GET" then
      read_cron_runs t reqd principal (query_of_target target)
    else write_cron_runs t ~clock reqd principal headers
  | Cron_jobs ->
    let principal = principal_or_unauthorized t headers in
    if String.equal meth "GET" then
      read_cron_jobs t reqd principal (query_of_target target)
    else write_cron_jobs t ~clock reqd principal headers
    | Cron_summary ->
      read_cron_summary t reqd (principal_or_unauthorized t headers)
        (query_of_target target)
    | Cron_lens ->
      read_cron_lens t reqd (principal_or_unauthorized t headers)
        (query_of_target target)
    | Task_surface ->
      read_task_surface t reqd (principal_or_unauthorized t headers)
        (query_of_target target)
    | Public_factory ->
      let body = get_public_factory_body t ~force_refresh:false in
      let ttl = t.config.Obs_config.public_factory_cache_seconds in
      let cache_control =
        if ttl > 0 then Printf.sprintf "public, max-age=%d" ttl else "no-store"
      in
      send_raw_json ~cache_control
        ~headers:[ ("Access-Control-Allow-Origin", "*") ]
        reqd 200 body

let handle t ~clock reqd =
  let request = Httpun.Reqd.request reqd in
  let meth = Httpun.Method.to_string request.Httpun.Request.meth in
  let target = request.Httpun.Request.target in
  let headers = Httpun.Headers.to_list request.Httpun.Request.headers in
  let path = path_of_target target in
  match route_of_path path with
  | None ->
    send_json ~headers:close_header reqd 404 (error_body "not found")
  | Some route ->
    let allowed = methods_of route in
    if not (List.mem meth allowed) then
      send_json
        ~headers:(("Allow", String.concat ", " allowed) :: close_header)
        reqd 405 (error_body "method not allowed")
    else
      try dispatch t ~clock reqd meth target headers route with
      | Bad_request message ->
        send_json ~headers:close_header reqd 400 (error_body message)
      | Payload_too_large ->
        send_json ~headers:close_header reqd 413 (error_body "payload too large")
      | Forbidden message ->
        send_json reqd 403 (error_body message)
      | Unauthorized ->
        send_json
          ~headers:
            (("WWW-Authenticate", "Bearer realm=\"observability\"")
             :: close_header)
          reqd 401 (error_body "unauthorized")
        | Unavailable message ->
          send_json ~headers:close_header reqd 503 (error_body message)
        | Wire.Validation_error message ->
        send_json ~headers:close_header reqd 400 (error_body message)
      | Pg_wire.Connection_error _ ->
        send_json reqd 503 (error_body "database unavailable")
      | Pg_wire.Query_error _ ->
        send_json reqd 502 (error_body "database operation failed")
      | Eio.Time.Timeout ->
        send_json ~headers:close_header reqd 408 (error_body "request timeout")
      | Eio.Cancel.Cancelled _ as exn -> raise exn
      | _ -> send_json ~headers:close_header reqd 500 (error_body "internal server error")

(* ------------------------------------------------------------------ *)
(* Serving                                                             *)
(* ------------------------------------------------------------------ *)

let listen ~net ~sw ~host ~port =
  let address =
    if host = "" || String.equal host "0.0.0.0" then
      `Tcp (Eio.Net.Ipaddr.V4.any, port)
    else
      `Tcp
        (Eio_unix.Net.Ipaddr.of_unix (Unix.inet_addr_of_string host), port)
  in
  Eio.Net.listen ~reuse_addr:true ~reuse_port:false ~backlog:128 ~sw net
    address

let bound_port socket =
  match Eio.Net.listening_addr socket with
  | `Tcp (_, port) -> port
  | _ -> invalid_arg "Server.bound_port: listening socket is not TCP"

let error_handler (_sa : Eio.Net.Sockaddr.stream) :
    Httpun.Server_connection.error_handler =
 fun ?request:_ error respond ->
  (try
     let text =
       match error with
       | `Bad_request -> "bad request"
       | `Bad_gateway -> "bad gateway"
       | `Internal_server_error -> "internal server error"
       | `Exn _ -> "internal server error"
     in
     let body = Printf.sprintf {|{"ok":false,"error":"%s"}|} text in
     let headers =
       Httpun.Headers.of_list
         [ ("Content-Type", "application/json");
           ("Content-Length", string_of_int (String.length body));
           ("Cache-Control", "no-store");
           ("Connection", "close") ]
     in
     let writer = respond headers in
     Httpun.Body.Writer.write_string writer body;
     Httpun.Body.Writer.close writer
   with _ -> ())

let serve t ~clock ~sw socket =
  let request_handler conn_sw (_sa : Eio.Net.Sockaddr.stream)
      (g : Httpun.Reqd.t Gluten.reqd) =
    Eio.Fiber.fork ~sw:conn_sw (fun () ->
        let reqd = g.Gluten.reqd in
        try handle t ~clock reqd with
        | Eio.Cancel.Cancelled _ as exn -> raise exn
        | _ ->
          send_json ~headers:close_header reqd 500
            (error_body "internal server error"))
  in
  let on_error (_ : exn) = () in
  (* A persistent accept failure (EMFILE, EADDRNOTAVAIL, a transient Eio.Net
     error) must not spin a core: log each distinct message once and back off
     briefly before retrying. Cancellation always propagates. *)
  let last_accept_error = ref None in
  while true do
    try
      Eio.Net.accept_fork socket ~sw ~on_error
        (fun client_sock client_addr ->
           Eio.Switch.run (fun conn_sw ->
               let connection_handler =
                 Httpun_eio.Server.create_connection_handler
                   ~request_handler:(request_handler conn_sw)
                   ~error_handler ~sw:conn_sw
               in
               connection_handler client_addr client_sock))
    with
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | exn ->
      let message = Printexc.to_string exn in
      if !last_accept_error <> Some message then begin
        last_accept_error := Some message;
        Printf.eprintf "pp-cron serve: accept failed: %s\n%!" message
      end;
      Eio.Time.sleep clock 0.1
  done

(* ------------------------------------------------------------------ *)
(* Background maintenance                                              *)
(* ------------------------------------------------------------------ *)

let sweep_loop t ~clock =
  let rec go () =
    (try ignore (t.backend.Obs_db.sweep_missing ~now:(t.now ()) ())
     with Eio.Cancel.Cancelled _ as exn -> raise exn | _ -> ());
    Eio.Time.sleep clock 60.;
    go ()
  in
  go ()

let rollup_loop t ~clock =
  let rec go () =
    (try
       ignore
         (t.backend.Obs_db.rollup_and_purge ~now:(t.now ())
            ~run_retention_days:t.config.Obs_config.run_retention_days
            ~heartbeat_retention_days:t.config.Obs_config.heartbeat_retention_days ())
     with Eio.Cancel.Cancelled _ as exn -> raise exn | _ -> ());
    Eio.Time.sleep clock 86400.;
    go ()
  in
  go ()

let materialize_loop t ~clock =
  let rec go () =
    (try ignore (get_public_factory_body t ~force_refresh:true)
     with Eio.Cancel.Cancelled _ as exn -> raise exn | _ -> ());
    Eio.Time.sleep clock 60.;
    go ()
  in
  go ()

let start_maintenance t ~sw ~clock =
  Eio.Fiber.fork ~sw (fun () -> sweep_loop t ~clock);
  Eio.Fiber.fork ~sw (fun () -> rollup_loop t ~clock);
  if Option.is_some t.config.Obs_config.public_factory_out then
    Eio.Fiber.fork ~sw (fun () -> materialize_loop t ~clock)

(* ------------------------------------------------------------------ *)
(* Entry point                                                         *)
(* ------------------------------------------------------------------ *)

let materialize_public_factory (config : Obs_config.t) ~out_path =
  Eio_main.run (fun env ->
      Eio.Switch.run (fun sw ->
          let params =
            match
              Pg_wire.parse_url
                ~timeout_s:(float_of_int config.Obs_config.db_timeout_seconds)
                config.Obs_config.database_url
            with
            | Ok params -> params
            | Error _ ->
              invalid_arg "pp-cron materialize-factory: invalid database url"
          in
          let pool = Pg_wire.create_pool ~env ~sw ~size:1 params in
          let backend = Obs_db.make_pg_backend pool in
          let doc = backend.Obs_db.latest_public_factory () in
          write_file_atomic out_path (Yojson.Safe.to_string doc)))

let run ?(apply_schema = false) ?task_surface (config : Obs_config.t) =
  Eio_main.run (fun env ->
      Eio.Switch.run (fun sw ->
          let net = Eio.Stdenv.net env in
          let clock = Eio.Stdenv.clock env in
          let params =
            match
              Pg_wire.parse_url
                ~timeout_s:(float_of_int config.Obs_config.db_timeout_seconds)
                config.Obs_config.database_url
            with
            | Ok params -> params
            | Error _ ->
              invalid_arg "pp-cron serve: invalid database url"
          in
          let pool = Pg_wire.create_pool ~env ~sw params in
          let backend = Obs_db.make_pg_backend pool in
          if apply_schema then backend.Obs_db.apply_schema ();
            let t = create ~config ~backend ?task_surface () in
          let socket =
            listen ~net ~sw ~host:config.Obs_config.bind_host
              ~port:config.Obs_config.bind_port
          in
          if t.maintenance then start_maintenance t ~sw ~clock;
          serve t ~clock ~sw socket))
