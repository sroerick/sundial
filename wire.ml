(* The one wire contract shared by the shipper and the receiving node.

   Field names, timestamp normalisation, and the validation laws live here so
   sender and receiver cannot drift. Logs and sessions mirror
   observability/ingest.py; the cron shapes are the handoff's section 4A. *)

exception Validation_error of string

let fail fmt = Printf.ksprintf (fun m -> raise (Validation_error m)) fmt

let max_box_length = 200
let max_id_length = 256
let max_log_events = 500
let max_sessions = 100
let max_events_per_session = 500
let max_session_events = 1000
let max_cron_runs_per_batch = 500
let max_cron_jobs_per_batch = 500

(* ------------------------------------------------------------------ *)
(* Strict JSON                                                         *)
(* ------------------------------------------------------------------ *)

(* Duplicate keys would otherwise let a last-wins parser disagree with a
   first-wins reader; non-finite numbers have no JSON representation. *)
let rec check_json = function
  | `Assoc pairs ->
    let seen = Hashtbl.create (max 8 (List.length pairs)) in
    List.iter
      (fun (key, value) ->
         if Hashtbl.mem seen key then
           fail "duplicate JSON object keys are not allowed";
         Hashtbl.add seen key ();
         check_json value)
      pairs
  | `List items -> List.iter check_json items
  | `Float f when not (Float.is_finite f) ->
    fail "non-finite JSON numbers are not allowed"
  | _ -> ()

let parse_json_strict text =
  let value =
    try Yojson.Safe.from_string text
    with Yojson.Json_error _ | Stack_overflow -> fail "body must be valid JSON"
  in
  check_json value;
  value

(* Python measures strings in code points, not bytes. *)
let utf8_length s =
  let count = ref 0 in
  String.iter (fun c -> if Char.code c land 0xC0 <> 0x80 then incr count) s;
  !count

(* ------------------------------------------------------------------ *)
(* Timestamps                                                          *)
(* ------------------------------------------------------------------ *)

(* Python's datetime range, as Unix seconds: year 1 through year 9999. *)
let min_unix = -62135596800.
let max_unix = 253402300800.

let is_digit c = c >= '0' && c <= '9'
let is_leap y = y mod 4 = 0 && (y mod 100 <> 0 || y mod 400 = 0)

let days_in_month y = function
  | 1 | 3 | 5 | 7 | 8 | 10 | 12 -> 31
  | 4 | 6 | 9 | 11 -> 30
  | 2 -> if is_leap y then 29 else 28
  | _ -> 0

(* Howard Hinnant's days_from_civil, shifted to the Unix epoch. *)
let days_from_civil y m d =
  let y = if m <= 2 then y - 1 else y in
  let era = (if y >= 0 then y else y - 399) / 400 in
  let yoe = y - (era * 400) in
  let doy = ((153 * (if m > 2 then m - 3 else m + 9)) + 2) / 5 + d - 1 in
  let doe = (yoe * 365) + (yoe / 4) - (yoe / 100) + doy in
  (era * 146097) + doe - 719468

type instant = { sec : int64; micro : int }

let float_of_instant i = Int64.to_float i.sec +. (float_of_int i.micro /. 1_000_000.)

let iso8601 i =
  let tm = Unix.gmtime (Int64.to_float i.sec) in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02d%s+00:00" (tm.Unix.tm_year + 1900)
    (tm.Unix.tm_mon + 1) tm.Unix.tm_mday tm.Unix.tm_hour tm.Unix.tm_min
    tm.Unix.tm_sec
    (if i.micro = 0 then "" else Printf.sprintf ".%06d" i.micro)

(* YYYY-MM-DD or YYYYMMDD; any single non-digit date/time separator; hour,
   hour:minute, or hour:minute:second, extended or basic; an optional
   fraction on seconds ('.' or ','); then Z, +/-HH:MM[:SS[.ffffff]],
   +/-HHMM, +/-HH, or naive UTC. This is the accepted shape of Python's
   datetime.fromisoformat, which observability/ingest.py calls. *)
let instant_of_iso8601 text =
  let n = String.length text in
  let pos = ref 0 in
  let bad = ref false in
  let take count =
    if !bad then 0
    else if !pos + count > n then begin
      bad := true;
      0
    end
    else begin
      let value = ref 0 in
      for i = !pos to !pos + count - 1 do
        let c = text.[i] in
        if is_digit c then value := (!value * 10) + Char.code c - 48
        else bad := true
      done;
      pos := !pos + count;
      !value
    end
  in
  let expect c =
    if !bad then ()
    else if !pos < n && text.[!pos] = c then incr pos
    else bad := true
  in
  let has c = !pos < n && text.[!pos] = c in
  let pow10 = [| 1; 10; 100; 1000; 10_000; 100_000; 1_000_000 |] in
  let fraction () =
    let start = !pos in
    let rec count i = if i < n && is_digit text.[i] then count (i + 1) else i - start in
    let digits = count !pos in
    if digits = 0 then begin
      bad := true;
      0
    end
    else begin
      let kept = min digits 6 in
      let value = int_of_string (String.sub text start kept) in
      pos := start + digits;
      value * pow10.(6 - kept)
    end
  in
  let extended_date = !pos + 5 <= n && text.[!pos + 4] = '-' in
  let year, month, day =
    if extended_date then begin
      let y = take 4 in
      expect '-';
      let m = take 2 in
      expect '-';
      let d = take 2 in
      (y, m, d)
    end
    else begin
      let y = take 4 in
      let m = take 2 in
      let d = take 2 in
      (y, m, d)
    end
  in
  let hour = ref 0 and minute = ref 0 and second = ref 0 and micro = ref 0 in
  let offset_s = ref 0 and offset_us = ref 0 in
  (* A date and a time are joined by exactly one non-digit character. *)
  if not !bad && !pos < n then begin
    if is_digit text.[!pos] then bad := true
    else begin
      incr pos;
      if !pos = n then bad := true
    end
  end;
  if not !bad && !pos < n then begin
    let extended_time = !pos + 3 <= n && text.[!pos + 2] = ':' in
    if extended_time then begin
      hour := take 2;
      expect ':';
      minute := take 2;
      if not !bad && has ':' then begin
        incr pos;
        second := take 2;
        if not !bad && (has '.' || has ',') then begin
          incr pos;
          micro := fraction ()
        end
      end
    end
    else begin
      hour := take 2;
      if not !bad && !pos + 2 <= n && is_digit text.[!pos] && is_digit text.[!pos + 1]
      then minute := take 2;
      if not !bad && !pos + 2 <= n && is_digit text.[!pos] && is_digit text.[!pos + 1]
      then second := take 2;
      if not !bad && (has '.' || has ',') then begin
        incr pos;
        micro := fraction ()
      end
    end;
    while not !bad && has ' ' do
      incr pos
    done;
    if not !bad && !pos < n then begin
        if has 'Z' || has 'z' then begin
        incr pos;
        if !pos <> n then bad := true
      end
      else if has '+' || has '-' then begin
        let sign = if text.[!pos] = '-' then -1 else 1 in
        incr pos;
        let oh = take 2 in
        let om =
          if !bad || !pos = n then 0
          else if has ':' then begin
            incr pos;
            take 2
          end
          else if !pos + 2 <= n then take 2
          else begin
            bad := true;
            0
          end
        in
        let os, ous =
          if !bad || !pos = n then (0, 0)
          else if has ':' then begin
            incr pos;
            let s = take 2 in
            let us =
              if not !bad && (has '.' || has ',') then begin
                incr pos;
                fraction ()
              end
              else 0
            in
            (s, us)
          end
          else (0, 0)
        in
        offset_s := sign * ((oh * 3600) + (om * 60) + os);
        offset_us := sign * ous
      end
      else bad := true
    end
  end;
  if !bad || !pos <> n then None
  else if year < 1 || year > 9999 then None
  else if month < 1 || month > 12 then None
  else if day < 1 || day > days_in_month year month then None
  else if !hour > 23 || !minute > 59 || !second > 59 then None
  else if !micro < 0 || !micro > 999_999 then None
  else if !offset_s <= -86_400 || !offset_s >= 86_400 then None
  else begin
    let days = days_from_civil year month day in
    let seconds =
      Int64.add
        (Int64.mul (Int64.of_int days) 86_400L)
        (Int64.of_int ((!hour * 3600) + (!minute * 60) + !second))
    in
    let total_us =
      Int64.sub
        (Int64.add (Int64.mul seconds 1_000_000L) (Int64.of_int !micro))
        (Int64.of_int ((!offset_s * 1_000_000) + !offset_us))
    in
    let sec = Int64.div total_us 1_000_000L in
    let rem = Int64.rem total_us 1_000_000L in
    let sec, rem =
      if Int64.compare rem 0L < 0 then (Int64.pred sec, Int64.add rem 1_000_000L)
      else (sec, rem)
    in
    if
      Int64.compare sec (Int64.of_float min_unix) < 0
      || Int64.compare sec (Int64.of_float max_unix) >= 0
    then None
    else Some { sec; micro = Int64.to_int rem }
  end

let instant_of_float ts =
  if not (Float.is_finite ts) || ts < min_unix || ts >= max_unix then None
  else begin
    let whole = Float.floor ts in
    let micro = int_of_float (Float.round ((ts -. whole) *. 1_000_000.)) in
    let sec = Int64.of_float whole in
    if micro >= 1_000_000 then Some { sec = Int64.succ sec; micro = 0 }
    else Some { sec; micro }
  end

let instant_of_json ~path value =
  let result =
    match value with
    | `Int i -> instant_of_float (float_of_int i)
    | `Intlit s -> (
      match float_of_string_opt s with
      | Some f -> instant_of_float f
      | None -> None)
    | `Float f -> instant_of_float f
    | `String s ->
      let text = String.trim s in
      if text = "" then None else instant_of_iso8601 text
    | _ -> None
  in
  match result with
  | Some i -> i
  | None -> fail "%s must be an ISO-8601 string or Unix seconds" path

let timestamp_seconds ~path value =
  float_of_instant (instant_of_json ~path value)

let normalize_timestamp ?(path = "value") = function
  | `Null -> None
  | value -> Some (iso8601 (instant_of_json ~path value))

(* ------------------------------------------------------------------ *)
(* JSON field helpers                                                  *)
(* ------------------------------------------------------------------ *)

let object_of ~path = function
  | `Assoc pairs -> pairs
  | _ -> fail "%s must be an object" path

let array_of ~path = function
  | `List items -> items
  | _ -> fail "%s must be an array" path

let member pairs key =
  match List.assoc_opt key pairs with Some value -> value | None -> `Null

(* dict.get(primary, dict.get(secondary)): presence decides, not truthiness. *)
let alias pairs primary secondary =
  match List.assoc_opt primary pairs with
  | Some value -> value
  | None -> member pairs secondary

let identifier ?(required = false) ?(path = "value") = function
  | `String s when String.trim s <> "" ->
    let limit = if path = "box" then max_box_length else max_id_length in
    if utf8_length s > limit then fail "%s is too long" path;
    Some s
  | `Null when not required -> None
  | _ -> fail "%s must be a non-empty string" path

let required_identifier ~path value =
  match identifier ~required:true ~path value with
  | Some s -> s
  | None -> assert false

(* ------------------------------------------------------------------ *)
(* Logs and sessions (observability/ingest.py parity)                  *)
(* ------------------------------------------------------------------ *)

type event = {
  event_id : string;
  card_id : string option;
  run_id : string option;
  session_id : string option;
  occurred_at : string option;
  payload_json : string;
}

type session = {
  session_id : string;
  card_id : string option;
  run_id : string option;
  started_at : string option;
  ended_at : string option;
  payload_json : string;
  events : event list;
}

let event_of_json ~path ?(session_id = None) ?(default_card_id = None)
    ?(default_run_id = None) value =
  let pairs = object_of ~path value in
  let event_id = required_identifier ~path:(path ^ ".id") (alias pairs "id" "event_id") in
  let with_default default = function Some v -> Some v | None -> default in
  let card_id =
    with_default default_card_id
      (identifier ~path:(path ^ ".card_id") (alias pairs "card_id" "card"))
  in
  let run_id =
    with_default default_run_id
      (identifier ~path:(path ^ ".run_id") (member pairs "run_id"))
  in
  let row_session_id =
    identifier ~path:(path ^ ".session_id") (member pairs "session_id")
  in
  (match (session_id, row_session_id) with
   | Some own, Some other when other <> own ->
     fail "%s.session_id does not match its session" path
   | _ -> ());
  let occurred_at =
    let rec first = function
      | [] -> None
      | key :: rest -> (
        match List.assoc_opt key pairs with
        | Some v -> normalize_timestamp ~path:(path ^ "." ^ key) v
        | None -> first rest)
    in
    first [ "occurred_at"; "timestamp"; "ts"; "finished"; "ended" ]
  in
  let session_id = match session_id with Some s -> Some s | None -> row_session_id in
  { event_id; card_id; run_id; session_id; occurred_at;
    payload_json = Yojson.Safe.to_string value }

let parse_logs value =
  let pairs = object_of ~path:"request" value in
  let box = required_identifier ~path:"box" (member pairs "box") in
  let rows = array_of ~path:"events" (member pairs "events") in
  if List.length rows > max_log_events then
    fail "events exceeds the %d item limit" max_log_events;
  let events =
    List.mapi
      (fun index row -> event_of_json ~path:(Printf.sprintf "events[%d]" index) row)
      rows
  in
  (box, events)

let parse_sessions value =
  let pairs = object_of ~path:"request" value in
  let box = required_identifier ~path:"box" (member pairs "box") in
  let rows = array_of ~path:"sessions" (member pairs "sessions") in
  if List.length rows > max_sessions then
    fail "sessions exceeds the %d item limit" max_sessions;
  let total_events = ref 0 in
  let sessions =
    List.mapi
      (fun index row ->
         let path = Printf.sprintf "sessions[%d]" index in
         let item = object_of ~path row in
         let summary_value = member item "session" in
         let summary = object_of ~path:(path ^ ".session") summary_value in
         let session_id =
           required_identifier ~path:(path ^ ".session.session_id")
             (member summary "session_id")
         in
         let event_rows = array_of ~path:(path ^ ".events") (member item "events") in
         if List.length event_rows > max_events_per_session then
           fail "%s.events exceeds the %d item limit" path max_events_per_session;
         total_events := !total_events + List.length event_rows;
         if !total_events > max_session_events then
           fail "session events exceed the %d item request limit" max_session_events;
         let card_id =
           identifier ~path:(path ^ ".session.card_id")
             (alias summary "card_id" "card")
         in
         let run_id =
           identifier ~path:(path ^ ".session.run_id") (member summary "run_id")
         in
         let events =
           List.mapi
             (fun event_index event ->
                event_of_json
                  ~path:(Printf.sprintf "%s.events[%d]" path event_index)
                  ~session_id:(Some session_id) ~default_card_id:card_id
                  ~default_run_id:run_id event)
             event_rows
         in
         let started_at =
           normalize_timestamp ~path:(path ^ ".session.started_at")
             (alias summary "started_at" "started")
         in
         let ended_at =
           normalize_timestamp ~path:(path ^ ".session.ended_at")
             (alias summary "ended_at" "ended")
         in
         { session_id; card_id; run_id; started_at; ended_at;
           payload_json = Yojson.Safe.to_string summary_value; events })
      rows
  in
  (box, sessions)

(* ------------------------------------------------------------------ *)
(* Sundial /api/cron codecs                                            *)
(* ------------------------------------------------------------------ *)

type cron_verdict = [ `Ok | `Failed | `Timeout ]

type cron_run = {
  run_id : string;
  job : string;
  occurrence : float;
  started : float;
  finished : float option;
  exit_code : int option;
  signal : int option;
  verdict : cron_verdict;
  failure_class : string option;
  attempt : int;
  log_tail : string;
  log_bytes : int64 option;
  evidence : string;
}

type cron_runs_request = { box : string; runs : cron_run list }

type cron_job = {
  job : string;
  schedule : string;
  tz : string;
  heartbeat_s : int;
  timeout_s : int;
  tags : string list;
}

type cron_jobs_request = { box : string; jobs : cron_job list }

let int_of_json ~path = function
  | `Int i -> i
  | `Intlit s -> (
    match int_of_string_opt s with
    | Some i -> i
    | None -> fail "%s must be an integer" path)
  | `Float f when Float.is_integer f && Float.abs f <= 9.007199254740992e15 ->
    int_of_float f
  | _ -> fail "%s must be an integer" path

let optional_int ~path = function
  | `Null -> None
  | value -> Some (int_of_json ~path value)

let int64_of_json ~path = function
  | `Int i -> Int64.of_int i
  | `Intlit s -> (
    match Int64.of_string_opt s with
    | Some i -> i
    | None -> fail "%s must be an integer" path)
  | `Float f when Float.is_integer f -> Int64.of_float f
  | _ -> fail "%s must be an integer" path

let optional_int64 ~path = function
  | `Null -> None
  | value -> Some (int64_of_json ~path value)

let string_of_json ~path = function
  | `String s -> s
  | _ -> fail "%s must be a string" path

let optional_string ~path = function
  | `Null -> None
  | `String s -> Some s
  | _ -> fail "%s must be a string" path

let float_of_json ~path = function
  | `Int i -> float_of_int i
  | `Intlit s -> (
    match float_of_string_opt s with
    | Some f when Float.is_finite f -> f
    | _ -> fail "%s must be a number" path)
  | `Float f when Float.is_finite f -> f
  | _ -> fail "%s must be a number" path

let cron_verdict_of_json ~path = function
  | `String "ok" -> `Ok
  | `String "failed" -> `Failed
  | `String "timeout" -> `Timeout
  | `String "missing" ->
    fail "%s: a box never sends the verdict \"missing\"" path
  | `String s -> fail "%s: unknown verdict %S" path s
  | _ -> fail "%s must be a string" path

let cron_verdict_to_string = function
  | `Ok -> "ok"
  | `Failed -> "failed"
  | `Timeout -> "timeout"

let parse_cron_run ~path value =
  let pairs = object_of ~path value in
  let field key = path ^ "." ^ key in
  let run_id = required_identifier ~path:(field "run_id") (member pairs "run_id") in
  let job = required_identifier ~path:(field "job") (member pairs "job") in
  let occurrence = timestamp_seconds ~path:(field "occurrence") (member pairs "occurrence") in
  let started = timestamp_seconds ~path:(field "started") (member pairs "started") in
  let finished =
    match member pairs "finished" with
    | `Null -> None
    | v -> Some (timestamp_seconds ~path:(field "finished") v)
  in
  let exit_code = optional_int ~path:(field "exit_code") (member pairs "exit_code") in
  let signal = optional_int ~path:(field "signal") (member pairs "signal") in
  let verdict =
    cron_verdict_of_json ~path:(field "verdict") (member pairs "verdict")
  in
  let failure_class = optional_string ~path:(field "failure_class") (member pairs "failure_class") in
  let attempt = int_of_json ~path:(field "attempt") (member pairs "attempt") in
  if attempt < 1 then fail "%s must be at least 1" (field "attempt");
  let log_tail =
    match member pairs "log_tail" with
    | `Null -> ""
    | v -> string_of_json ~path:(field "log_tail") v
  in
  let log_bytes = optional_int64 ~path:(field "log_bytes") (member pairs "log_bytes") in
  let evidence = string_of_json ~path:(field "evidence") (member pairs "evidence") in
  { run_id; job; occurrence; started; finished; exit_code; signal; verdict;
    failure_class; attempt; log_tail; log_bytes; evidence }

let parse_cron_runs_request value =
  let pairs = object_of ~path:"request" value in
  let box = required_identifier ~path:"box" (member pairs "box") in
  let rows = array_of ~path:"runs" (member pairs "runs") in
  if List.length rows > max_cron_runs_per_batch then
    fail "runs exceeds the %d item limit" max_cron_runs_per_batch;
  let runs =
    List.mapi (fun i row -> parse_cron_run ~path:(Printf.sprintf "runs[%d]" i) row) rows
  in
  { box; runs }

let parse_cron_job ~path value =
  let pairs = object_of ~path value in
  let field key = path ^ "." ^ key in
  let job = required_identifier ~path:(field "job") (member pairs "job") in
  let schedule = string_of_json ~path:(field "schedule") (member pairs "schedule") in
  (try ignore (Spec.parse_cron ~file:"request" ~line:0 schedule)
   with Spec.Refused m -> fail "%s: %s" (field "schedule") m);
  let tz = required_identifier ~path:(field "tz") (member pairs "tz") in
  let heartbeat_s = int_of_json ~path:(field "heartbeat_s") (member pairs "heartbeat_s") in
  let timeout_s = int_of_json ~path:(field "timeout_s") (member pairs "timeout_s") in
  if heartbeat_s < 0 then fail "%s must not be negative" (field "heartbeat_s");
  if timeout_s < 0 then fail "%s must not be negative" (field "timeout_s");
  let tags =
    match member pairs "tags" with
    | `Null -> []
    | `List items ->
      List.mapi
        (fun i v -> string_of_json ~path:(Printf.sprintf "%s[%d]" (field "tags") i) v)
        items
    | _ -> fail "%s must be an array" (field "tags")
  in
  { job; schedule; tz; heartbeat_s; timeout_s; tags }

let parse_cron_jobs_request value =
  let pairs = object_of ~path:"request" value in
  let box = required_identifier ~path:"box" (member pairs "box") in
  let rows = array_of ~path:"jobs" (member pairs "jobs") in
  if List.length rows > max_cron_jobs_per_batch then
    fail "jobs exceeds the %d item limit" max_cron_jobs_per_batch;
  let jobs =
    List.mapi (fun i row -> parse_cron_job ~path:(Printf.sprintf "jobs[%d]" i) row) rows
  in
  { box; jobs }

let json_of_cron_run (r : cron_run) =
  let opt_string = function Some s -> `String s | None -> `Null in
  let opt_int = function Some i -> `Int i | None -> `Null in
  let opt_int64 = function Some i -> `Intlit (Int64.to_string i) | None -> `Null in
  let opt_float = function Some f -> `Float f | None -> `Null in
  `Assoc
    [ ("run_id", `String r.run_id); ("job", `String r.job);
      ("occurrence", `Float r.occurrence); ("started", `Float r.started);
      ("finished", opt_float r.finished); ("exit_code", opt_int r.exit_code);
      ("signal", opt_int r.signal);
      ("verdict", `String (cron_verdict_to_string r.verdict));
      ("failure_class", opt_string r.failure_class); ("attempt", `Int r.attempt);
      ("log_tail", `String r.log_tail); ("log_bytes", opt_int64 r.log_bytes);
      ("evidence", `String r.evidence) ]

let encode_cron_runs_request (request : cron_runs_request) =
  `Assoc
    [ ("box", `String request.box);
      ("runs", `List (List.map json_of_cron_run request.runs)) ]

let json_of_cron_job (j : cron_job) =
  `Assoc
    [ ("job", `String j.job); ("schedule", `String j.schedule);
      ("tz", `String j.tz); ("heartbeat_s", `Int j.heartbeat_s);
      ("timeout_s", `Int j.timeout_s);
      ("tags", `List (List.map (fun t -> `String t) j.tags)) ]

let encode_cron_jobs_request (request : cron_jobs_request) =
  `Assoc
    [ ("box", `String request.box);
      ("jobs", `List (List.map json_of_cron_job request.jobs)) ]

let cron_run_of_spec ?log_bytes (r : Spec.run) =
  let verdict, failure_class =
    match r.Spec.verdict with
    | `Ok -> (`Ok, None)
    | `Timeout -> (`Timeout, None)
    | `Failed f -> (`Failed, if f = "" then None else Some f)
    | `Missing -> invalid_arg "Wire.cron_run_of_spec: missing is central-side only"
  in
  { run_id = r.run_id; job = r.job; occurrence = r.occurrence;
    started = r.started; finished = r.finished; exit_code = r.exit;
    signal = r.signal; verdict; failure_class; attempt = r.attempt;
    log_tail = r.log_tail; log_bytes; evidence = r.evidence }

let cron_job_of_spec (j : Spec.job) =
  { job = j.name; schedule = j.schedule; tz = j.tz;
    heartbeat_s = int_of_float (Float.round j.heartbeat);
    timeout_s = int_of_float (Float.round j.timeout); tags = j.tags }

let encode_cron_heartbeat_request (b : Heartbeat.beat) =
  `Assoc
    [ ("box", `String b.box); ("ts", `Float b.ts);
      ("uptime_s", `Float b.uptime_s); ("jobs_loaded", `Int b.jobs_loaded);
      ("pending_outbox", `Int b.pending_outbox); ("in_flight", `Int b.in_flight) ]

(* A box clock may run a little fast, but a beat far in the future would pin
   liveness and suppress absence synthesis for that box, so it is refused.
   Past timestamps stay accepted for backfill. *)
let max_heartbeat_ahead = 300.

let parse_cron_heartbeat_request ?now value =
  let pairs = object_of ~path:"request" value in
  let box = required_identifier ~path:"box" (member pairs "box") in
  let ts = timestamp_seconds ~path:"ts" (member pairs "ts") in
  (match now with
   | Some now when ts > now +. max_heartbeat_ahead ->
     fail "ts is more than %.0f seconds ahead of the server clock"
       max_heartbeat_ahead
   | _ -> ());
  let uptime_s = float_of_json ~path:"uptime_s" (member pairs "uptime_s") in
  let jobs_loaded = int_of_json ~path:"jobs_loaded" (member pairs "jobs_loaded") in
  let pending_outbox =
    int_of_json ~path:"pending_outbox" (member pairs "pending_outbox")
  in
  let in_flight = int_of_json ~path:"in_flight" (member pairs "in_flight") in
  { Heartbeat.box; ts; uptime_s; jobs_loaded; pending_outbox; in_flight }
