(* Read-only PP lens projection over cron_runs (sundial/pp-cron.borg#lens).

   The board wants cron run rows next to cards, so central projects cron_runs
   into PP prim envelopes (space series, own type "cron_run"). Direction is
   enforced by construction:
     - every envelope and projection declares read_only=true and
       sync_participant=false with authority="central";
     - this module has no dependency on Daemon, Exec, Outbox, or Shipper, so
       nothing in the projection can fire a job or ship a row;
     - the HTTP surface (GET /api/cron/lens) allows GET only (405 on writes). *)

let schema_version = "sundial.lens/1"
let prim_type = "cron_run"
let default_space = "sundial"
let authority = "central"

type granularity = Run | Day

let granularity_of_string s =
  match String.lowercase_ascii (String.trim s) with
  | "run" -> Ok Run
  | "day" -> Ok Day
  | other ->
    Error (Printf.sprintf "granularity must be run or day, got %S" other)

let granularity_to_string = function Run -> "run" | Day -> "day"

let is_space_char c =
  (c >= 'a' && c <= 'z')
  || (c >= 'A' && c <= 'Z')
  || (c >= '0' && c <= '9')
  || c = '_' || c = '-'

let validate_space raw : (string, string) result =
  let s = String.trim raw in
  if s = "" then Error "space must be a non-empty identifier"
  else if String.length s > 64 then Error "space must be at most 64 characters"
  else if s.[0] = '-' then Error "space must not start with '-'"
  else if not (String.for_all is_space_char s) then
    Error "space may contain only ASCII letters, digits, '_' and '-'"
  else Ok s

let safe_segment s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
       if is_space_char c then Buffer.add_char buf c
       else Buffer.add_char buf '_')
    s;
  let out = Buffer.contents buf in
  if out = "" then "empty" else out

type prim = {
  v : int;
  kind : string;
  path : string;
  space : string;
  prim_type : string;
  read_only : bool;
  sync_participant : bool;
  author : string;
  body : Yojson.Safe.t;
  hash : string;
  created_at : string;
  updated_at : string;
}

type projection = {
  schema : string;
  read_only : bool;
  sync_participant : bool;
  authority : string;
  space : string;
  prim_type : string;
  granularity : granularity;
  prims : prim list;
}

let iso8601_of_unix ts =
  match Wire.instant_of_float ts with
  | Some inst -> Wire.iso8601 inst
  | None -> "1970-01-01T00:00:00+00:00"

let day_of_unix ts =
  let tm = Unix.gmtime ts in
  Printf.sprintf "%04d-%02d-%02d" (tm.Unix.tm_year + 1900)
    (tm.Unix.tm_mon + 1) tm.Unix.tm_mday

let sha256_json (j : Yojson.Safe.t) =
  Digestif.SHA256.(to_hex (digest_string (Yojson.Safe.to_string j)))

let json_of_int_opt = function None -> `Null | Some n -> `Int n
let json_of_float_opt = function None -> `Null | Some f -> `Float f
let json_of_string_opt = function None -> `Null | Some s -> `String s
let json_of_int64_opt = function
  | None -> `Null
  | Some n -> `Intlit (Int64.to_string n)

let body_of_run_row (row : Obs_db.run_row) : Yojson.Safe.t =
  `Assoc
    [ ("box", `String row.Obs_db.box);
      ("run_id", `String row.run_id);
      ("job", `String row.job);
      ("occurrence", `Float row.occurrence);
      ("started", `Float row.started);
      ("finished", json_of_float_opt row.finished);
      ("exit_code", json_of_int_opt row.exit_code);
      ("signal", json_of_int_opt row.signal);
      ("verdict", `String (Obs_db.verdict_to_string row.verdict));
      ("failure_class", json_of_string_opt row.failure_class);
      ("attempt", `Int row.attempt);
      ("log_tail", `String row.log_tail);
      ("log_bytes", json_of_int64_opt row.log_bytes);
      ("evidence", `String row.evidence);
      ("received_at", `Float row.received_at) ]

let prim_of_run_row ~space (row : Obs_db.run_row) : prim =
  let path =
    Printf.sprintf "lens.%s.%s.%s.%s" space prim_type
      (safe_segment row.Obs_db.box) (safe_segment row.run_id)
  in
  let body = body_of_run_row row in
  { v = 1;
    kind = "datum";
    path;
    space;
    prim_type;
    read_only = true;
    sync_participant = false;
    author = authority;
    body;
    hash = sha256_json body;
    created_at = iso8601_of_unix row.occurrence;
    updated_at = iso8601_of_unix row.received_at }

type day_acc = {
  box : string;
  job : string;
  day : string;
  mutable fired : int;
  mutable ok : int;
  mutable failed : int;
  mutable timeout : int;
  mutable missing : int;
  mutable first_occurrence : float;
  mutable last_occurrence : float;
  mutable last_received_at : float;
  mutable last_verdict : Obs_db.verdict;
}

let day_prims_of_run_rows ~space (rows : Obs_db.run_row list) : prim list =
  let tbl : (string * string * string, day_acc) Hashtbl.t = Hashtbl.create 17 in
  List.iter
    (fun (row : Obs_db.run_row) ->
       let day = day_of_unix row.occurrence in
       let key = (row.box, row.job, day) in
       let acc =
         match Hashtbl.find_opt tbl key with
         | Some a -> a
         | None ->
           let a =
             { box = row.box;
               job = row.job;
               day;
               fired = 0;
               ok = 0;
               failed = 0;
               timeout = 0;
               missing = 0;
               first_occurrence = row.occurrence;
               last_occurrence = row.occurrence;
               last_received_at = row.received_at;
               last_verdict = row.verdict }
           in
           Hashtbl.add tbl key a;
           a
       in
       (match row.verdict with
        | `Ok ->
          acc.fired <- acc.fired + 1;
          acc.ok <- acc.ok + 1
        | `Failed ->
          acc.fired <- acc.fired + 1;
          acc.failed <- acc.failed + 1
        | `Timeout ->
          acc.fired <- acc.fired + 1;
          acc.timeout <- acc.timeout + 1
        | `Missing -> acc.missing <- acc.missing + 1);
       if row.occurrence < acc.first_occurrence then
         acc.first_occurrence <- row.occurrence;
       if row.occurrence >= acc.last_occurrence then begin
         acc.last_occurrence <- row.occurrence;
         acc.last_verdict <- row.verdict
       end;
       if row.received_at > acc.last_received_at then
         acc.last_received_at <- row.received_at)
    rows;
  let buckets =
    Hashtbl.fold (fun _ v acc -> v :: acc) tbl []
    |> List.sort (fun a b ->
           match String.compare b.day a.day with
           | 0 -> (
             match String.compare a.box b.box with
             | 0 -> String.compare a.job b.job
             | c -> c)
           | c -> c)
  in
  List.map
    (fun a ->
       let path =
         Printf.sprintf "lens.%s.%s.day.%s.%s.%s" space prim_type
           (safe_segment a.box) (safe_segment a.job) a.day
       in
       let body =
         `Assoc
           [ ("box", `String a.box);
             ("job", `String a.job);
             ("day", `String a.day);
             ("fired", `Int a.fired);
             ("ok", `Int a.ok);
             ("failed", `Int a.failed);
             ("timeout", `Int a.timeout);
             ("missing", `Int a.missing);
             ("first_occurrence", `Float a.first_occurrence);
             ("last_occurrence", `Float a.last_occurrence);
             ("last_verdict", `String (Obs_db.verdict_to_string a.last_verdict)) ]
       in
       { v = 1;
         kind = "datum";
         path;
         space;
         prim_type;
         read_only = true;
         sync_participant = false;
         author = authority;
         body;
         hash = sha256_json body;
         created_at = iso8601_of_unix a.first_occurrence;
         updated_at = iso8601_of_unix a.last_received_at })
    buckets

let sort_runs (rows : Obs_db.run_row list) =
  List.sort
    (fun (a : Obs_db.run_row) (b : Obs_db.run_row) ->
       match Float.compare b.occurrence a.occurrence with
       | 0 -> String.compare a.run_id b.run_id
       | c -> c)
    rows

let project_runs ?(space = default_space) ?(granularity = Run)
    (rows : Obs_db.run_row list) : projection =
  let prims =
    match granularity with
    | Run -> List.map (prim_of_run_row ~space) (sort_runs rows)
    | Day -> day_prims_of_run_rows ~space rows
  in
  { schema = schema_version;
    read_only = true;
    sync_participant = false;
    authority;
    space;
    prim_type;
    granularity;
    prims }

let prim_to_json (p : prim) : Yojson.Safe.t =
  `Assoc
    [ ("v", `Int p.v);
      ("kind", `String p.kind);
      ("path", `String p.path);
      ("space", `String p.space);
      ("type", `String p.prim_type);
      ("read_only", `Bool p.read_only);
      ("sync_participant", `Bool p.sync_participant);
      ("author", `String p.author);
      ("body", p.body);
      ("hash", `String p.hash);
      ("created_at", `String p.created_at);
      ("updated_at", `String p.updated_at) ]

let to_json (proj : projection) : Yojson.Safe.t =
  `Assoc
    [ ("ok", `Bool true);
      ("schema", `String proj.schema);
      ("read_only", `Bool proj.read_only);
      ("sync_participant", `Bool proj.sync_participant);
      ("authority", `String proj.authority);
      ("space", `String proj.space);
      ("prim_type", `String proj.prim_type);
      ("granularity", `String (granularity_to_string proj.granularity));
      ("count", `Int (List.length proj.prims));
      ("prims", `List (List.map prim_to_json proj.prims)) ]

(* ------------------------------------------------------------------ *)
(* Offline read-only store projection                                  *)
(* ------------------------------------------------------------------ *)

let run_row_of_spec (r : Spec.run) : Obs_db.run_row =
  let verdict, failure_class =
    match r.Spec.verdict with
    | `Ok -> (`Ok, None)
    | `Timeout -> (`Timeout, None)
    | `Missing -> (`Missing, None)
    | `Failed f -> (`Failed, if f = "" then None else Some f)
  in
  let received_at =
    match r.finished with Some f -> f | None -> r.started
  in
  { Obs_db.box = r.box;
    run_id = r.run_id;
    job = r.job;
    occurrence = r.occurrence;
    started = r.started;
    finished = r.finished;
    exit_code = r.exit;
    signal = r.signal;
    verdict;
    failure_class;
    attempt = r.attempt;
    log_tail = r.log_tail;
    log_bytes = None;
    evidence = r.evidence;
    received_at }

let resolve_runs_dir store_dir =
  let sub = Filename.concat store_dir "runs" in
  if Sys.file_exists sub && Sys.is_directory sub then sub else store_dir

let load_store_runs ?box ?job ?since ?verdict ?(limit = Obs_db.default_limit)
    store_dir : (Obs_db.run_row list, string list) result =
  let dir = resolve_runs_dir store_dir in
  match (try Ok (Sys.readdir dir) with Sys_error m -> Error m) with
  | Error m -> Error [ Printf.sprintf "%s: %s" dir m ]
  | Ok entries ->
    let names =
      Array.to_list entries
      |> List.filter (fun n -> Filename.check_suffix n Spec.record_suffix)
      |> List.sort String.compare
    in
    let rows = ref [] and errs = ref [] in
    List.iter
      (fun name ->
         let file = Filename.concat dir name in
         match Spec.read_record file with
         | Error m -> errs := m :: !errs
         | Ok r ->
           if not (Spec.record_matches_evidence r) then
             errs :=
               Printf.sprintf
                 "%s: run %s: evidence does not match stored fields (refused)"
                 file r.run_id
               :: !errs
           else rows := run_row_of_spec r :: !rows)
      names;
    if !errs <> [] then Error (List.rev !errs)
    else
      let filtered =
        !rows
        |> List.filter (fun (r : Obs_db.run_row) ->
               (match box with None -> true | Some b -> String.equal r.box b)
               && (match job with None -> true | Some j -> String.equal r.job j)
               && (match since with None -> true | Some s -> r.occurrence >= s)
               && (match verdict with None -> true | Some v -> r.verdict = v))
        |> sort_runs
      in
      let cap = Obs_db.clamp_limit limit in
      let rec take n acc = function
        | _ when n <= 0 -> List.rev acc
        | [] -> List.rev acc
        | x :: xs -> take (n - 1) (x :: acc) xs
      in
      Ok (take cap [] filtered)

(* ------------------------------------------------------------------ *)
(* Read-only filespun snapshot materialization (mode 0444)             *)
(* ------------------------------------------------------------------ *)

let rec mkdir_p dir =
  if dir <> "" && dir <> "/" && dir <> "." && not (Sys.file_exists dir) then begin
    mkdir_p (Filename.dirname dir);
    try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
  end

let path_to_file ~root path =
  let valid_seg s =
    s <> "" && s <> "." && s <> ".."
    && not (String.contains s '/')
    && not (String.contains s '\\')
    && String.for_all is_space_char s
  in
  let segs = String.split_on_char '.' path in
  if segs = [] || not (List.for_all valid_seg segs) then
    invalid_arg (Printf.sprintf "Lens.path_to_file: unsafe lens path %S" path);
  match List.rev segs with
  | leaf :: rev_dirs ->
    let dir = List.fold_left Filename.concat root (List.rev rev_dirs) in
    Filename.concat dir (leaf ^ ".json")
  | [] -> invalid_arg "Lens.path_to_file: empty path"

let write_readonly_file path content =
  mkdir_p (Filename.dirname path);
  let tmp = path ^ ".tmp" in
  (if Sys.file_exists tmp then
     try Unix.unlink tmp with Unix.Unix_error _ -> ());
  let oc = open_out_bin tmp in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () ->
       output_string oc content;
       output_char oc '\n');
  Unix.chmod tmp 0o444;
  Unix.rename tmp path

let materialize_readonly ~root (proj : projection) : string list =
  (match validate_space proj.space with
   | Ok _ -> ()
   | Error msg -> invalid_arg ("Lens.materialize_readonly: " ^ msg));
  mkdir_p root;
  let written =
    List.map
      (fun (p : prim) ->
         let file = path_to_file ~root p.path in
         write_readonly_file file
           (Yojson.Safe.pretty_to_string (prim_to_json p));
         file)
      proj.prims
  in
  let manifest_path = Filename.concat root "manifest.json" in
  let manifest =
    `Assoc
      [ ("schema", `String proj.schema);
        ("read_only", `Bool proj.read_only);
        ("sync_participant", `Bool proj.sync_participant);
        ("authority", `String proj.authority);
        ("space", `String proj.space);
        ("prim_type", `String proj.prim_type);
        ("granularity", `String (granularity_to_string proj.granularity));
        ("count", `Int (List.length proj.prims));
        ("paths", `List (List.map (fun p -> `String p.path) proj.prims)) ]
  in
  write_readonly_file manifest_path (Yojson.Safe.pretty_to_string manifest);
  manifest_path :: written
