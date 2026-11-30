(* Task-count snapshot for the wyo factory and the Borge corpus.

   Four units that must never be added together:

     chapters               one row in the implementation inventory
     borg_requirements      one executable leaf declared inside a .borg book
     borg_execution_records one factory Borge execution record (brg_*.json)
     cards                  one distinct card identity in the factory ledger

   The snapshot is an aggregate cube: every total is the sum of the matching
   cells of a project x state matrix. A filter therefore selects cells; it
   cannot invent a number the unfiltered snapshot did not hold. When a unit
   has no state dimension under a state filter its total is null, never 0: a
   zero would claim that the unit was counted and came out empty. *)

let schema = "sundial.task-surface/1"

type sources = {
  borg_dir : string;
  ledger : string;
  audit_dir : string;
  requirements : string;
}

type selection = {
  lane : string;              (* cards | borg | all *)
  state : string option;
  project : string option;
}

let all_lanes = [ "cards"; "borg"; "all" ]
let default_selection = { lane = "all"; state = None; project = None }

(* A matrix is project -> state -> count, both levels sorted. *)
type matrix = (string * (string * int) list) list

type model = {
  generated_at : float;
  chapters : matrix;            (* project -> verdict *)
  requirements : matrix;        (* project -> requirement status *)
  records : matrix;             (* project -> execution state *)
  cards : matrix;               (* project -> execution state *)
  sources : sources;
}

type record = {
  claim : string;
  section : string;
  state : string;
  execution_id : string;
}

(* ------------------------------------------------------------------ *)
(* Small helpers                                                       *)
(* ------------------------------------------------------------------ *)

let read_file path = In_channel.with_open_bin path In_channel.input_all

let lines_of text =
  String.split_on_char '\n' text
  |> List.map (fun line ->
         let n = String.length line in
         if n > 0 && line.[n - 1] = '\r' then String.sub line 0 (n - 1) else line)
  |> List.filter (fun line -> String.trim line <> "")

let getenv_trim name =
  match Sys.getenv_opt name with
  | Some value ->
    let value = String.trim value in
    if value = "" then None else Some value
  | None -> None

let getenv_default name default =
  match getenv_trim name with Some value -> value | None -> default

let home () = getenv_default "HOME" "."

let factory_root () =
  getenv_default "FACTORY_STATE_ROOT"
    (Filename.concat (Filename.concat (home ()) ".local/share") "factory")

(* Default source paths. Every one can be overridden, and the command line
   overrides these. *)
let sources_of_env () =
  let factory = factory_root () in
  let audit_dir =
    getenv_default "TASK_SURFACE_AUDIT_DIR"
      (Filename.concat (Filename.concat (home ()) "gregor/notes/audits") "data")
  in
  { borg_dir = getenv_default "TASK_SURFACE_BORG_DIR" (Filename.concat factory "borge");
    ledger = getenv_default "TASK_SURFACE_LEDGER" (Filename.concat factory "ledger.jsonl");
    audit_dir;
    requirements =
      getenv_default "TASK_SURFACE_REQUIREMENTS"
        (Filename.concat audit_dir "task-surface-borg-audit.json") }

(* spec.midden.borg.log -> midden; midden/borge/log.borg -> midden. *)
let project_of_claim claim =
  match String.split_on_char '.' claim with
  | _ :: project :: _ when project <> "" -> project
  | _ -> "unknown"

let project_of_path path =
  match String.index_opt path '/' with
  | Some 0 -> "unknown"
  | Some i -> String.sub path 0 i
  | None -> if path = "" then "unknown" else path

let tally pairs =
  let counts = Hashtbl.create 64 in
  List.iter
    (fun (project, state) ->
       let key = (project, state) in
       Hashtbl.replace counts key
         (1 + Option.value (Hashtbl.find_opt counts key) ~default:0))
    pairs;
  let grouped = Hashtbl.create 16 in
  Hashtbl.iter
    (fun (project, state) count ->
       let rows = Option.value (Hashtbl.find_opt grouped project) ~default:[] in
       Hashtbl.replace grouped project ((state, count) :: rows))
    counts;
  Hashtbl.fold
    (fun project rows acc ->
       (project, List.sort (fun (a, _) (b, _) -> String.compare a b) rows) :: acc)
    grouped []
  |> List.sort (fun (a, _) (b, _) -> String.compare a b)

let sum_matrix matrix =
  List.fold_left
    (fun total (_, rows) ->
       total + List.fold_left (fun n (_, count) -> n + count) 0 rows)
    0 matrix

let states_of matrix =
  let counts = Hashtbl.create 16 in
  List.iter
    (fun (_, rows) ->
       List.iter
         (fun (state, count) ->
            Hashtbl.replace counts state
              (count + Option.value (Hashtbl.find_opt counts state) ~default:0))
         rows)
    matrix;
  Hashtbl.fold (fun state count acc -> (state, count) :: acc) counts []
  |> List.sort (fun (a, _) (b, _) -> String.compare a b)

let filter_matrix ~state ~project matrix =
  let rows =
    match project with
    | None -> matrix
    | Some wanted -> (
      match List.assoc_opt wanted matrix with
      | Some rows -> [ (wanted, rows) ]
      | None -> [])
  in
  match state with
  | None -> rows
  | Some wanted ->
    List.filter_map
      (fun (project, rows) ->
         match List.assoc_opt wanted rows with
         | Some count -> Some (project, [ (wanted, count) ])
         | None -> None)
      rows

let select_matrix ~state ~project matrix =
  sum_matrix (filter_matrix ~state ~project matrix)

let project_names model =
  let names = Hashtbl.create 16 in
  List.iter (fun (name, _) -> Hashtbl.replace names name ())
    (List.concat [ model.chapters; model.requirements; model.records; model.cards ]);
  Hashtbl.fold (fun name () acc -> name :: acc) names []
  |> List.sort String.compare

(* ------------------------------------------------------------------ *)
(* Readers                                                             *)
(* ------------------------------------------------------------------ *)

let json_member key json =
  try Some (Yojson.Safe.Util.member key json) with _ -> None

let json_string key json =
  match json_member key json with
  | Some (`String value) -> Some value
  | _ -> None

let json_int key json =
  match json_member key json with Some (`Int value) -> Some value | _ -> None

let parse_json text = try Some (Yojson.Safe.from_string text) with _ -> None

let record_of_json json =
  match json_string "claim" json with
  | None -> None
  | Some claim ->
    let section = Option.value (json_string "section" json) ~default:"" in
    let state =
      Option.value (json_string "state" json) ~default:"UNKNOWN"
      |> String.uppercase_ascii
    in
    let execution_id =
      Option.value (json_string "execution_id" json) ~default:""
    in
    Some { claim; section; state; execution_id }

let read_records dir =
  let names =
    try Sys.readdir dir |> Array.to_list with Sys_error _ -> []
  in
  names
  |> List.filter (fun name ->
         String.starts_with ~prefix:"brg_" name
         && Filename.check_suffix name ".json")
  |> List.sort String.compare
  |> List.filter_map (fun name ->
         let path = Filename.concat dir name in
         match parse_json (try read_file path with Sys_error _ -> "") with
         | None -> None
         | Some json -> record_of_json json)

let read_cards ~ledger records =
  let by_execution = Hashtbl.create 64 in
  List.iter
    (fun (record : record) ->
       if record.execution_id <> "" then
         Hashtbl.replace by_execution record.execution_id record)
    records;
  let cards = Hashtbl.create 128 in
  let add id claim_hint =
    if not (Hashtbl.mem cards id) then
      match Hashtbl.find_opt by_execution id with
      | Some record ->
        Hashtbl.replace cards id
          (project_of_claim record.claim, record.state)
      | None ->
        let project =
          match claim_hint with
          | Some claim -> project_of_claim claim
          | None -> "unknown"
        in
        Hashtbl.replace cards id (project, "unknown")
  in
  (try
     In_channel.with_open_bin ledger (fun channel ->
         let rec loop () =
           match In_channel.input_line channel with
           | None -> ()
           | Some line ->
             if String.trim line <> "" then
               match parse_json line with
               | None -> ()
               | Some json ->
                 let source = json_member "source" json in
                 let id =
                   match json_string "card_id" json with
                   | Some id -> Some id
                   | None -> (
                     match source with
                     | Some source -> json_string "execution_id" source
                     | None -> None)
                 in
                 let claim =
                   match source with
                   | Some source -> json_string "claim" source
                   | None -> None
                 in
                 (match id with Some id -> add id claim | None -> ());
             loop ()
         in
         loop ())
   with Sys_error _ -> ());
  Hashtbl.fold (fun _ pair acc -> pair :: acc) cards []

let read_chapters dir =
  let rows = Filename.concat dir "all.rows.tsv" in
  let chapters = Filename.concat dir "all.chapters.tsv" in
  let path =
    if Sys.file_exists rows then Some rows
    else if Sys.file_exists chapters then Some chapters
    else None
  in
  match path with
  | None -> []
  | Some path ->
    lines_of (read_file path)
    |> List.filter_map (fun line ->
           let fields = String.split_on_char '\t' line in
           match fields with
           | [] -> None
           | path :: _ ->
             let verdict =
               if List.length fields >= 8 then List.nth fields 7
               else "unknown"
             in
             Some (project_of_path path, verdict))

let read_requirements path =
  match parse_json (read_file path) with
  | None ->
    raise
      (Sys_error
         (Printf.sprintf
            "requirement index %s is not readable JSON; regenerate it with \
             factory/borg_audit.py --json"
            path))
  | Some json ->
    (* factory/borg_audit.py is the derive the factory reads: every executable
       leaf appears in exactly one of these partitions. *)
    let partitions =
      [ "ready";
        "out_of_scope";
        "partial_executable";
        "deprecated_executable";
        "unmapped_repo";
        "missing_gate" ]
    in
    let rows =
      List.concat_map
        (fun partition ->
           match json_member partition json with
           | Some (`List rows) -> rows
           | _ -> [])
        partitions
    in
    let seen = Hashtbl.create 256 in
    List.filter_map
      (fun row ->
         match json_string "id" row with
         | None -> None
         | Some id ->
           if Hashtbl.mem seen id then None
           else begin
             Hashtbl.replace seen id ();
             let path =
               Option.value (json_string "path" row) ~default:""
             in
             let project = project_of_path path in
             let status =
               Option.value (json_string "status" row) ~default:"unknown"
             in
             Some (project, status)
           end)
      rows

(* ------------------------------------------------------------------ *)
(* Loading                                                             *)
(* ------------------------------------------------------------------ *)

let load sources =
  let records = read_records sources.borg_dir in
  let record_rows =
    List.map
      (fun (record : record) -> (project_of_claim record.claim, record.state))
      records
  in
  { generated_at = Unix.gettimeofday ();
    chapters = tally (read_chapters sources.audit_dir);
    requirements = tally (read_requirements sources.requirements);
    records = tally record_rows;
    cards = tally (read_cards ~ledger:sources.ledger records);
    sources }

(* ------------------------------------------------------------------ *)
(* Rendering and filtering                                             *)
(* ------------------------------------------------------------------ *)

let json_of_option_int = function None -> `Null | Some n -> `Int n

let json_of_matrix matrix =
  `Assoc
    (List.map
       (fun (project, rows) ->
          (project, `Assoc (List.map (fun (state, n) -> (state, `Int n)) rows)))
       matrix)

let json_of_states matrix =
  `Assoc (List.map (fun (state, n) -> (state, `Int n)) (states_of matrix))

let iso8601 at =
  let tm = Unix.gmtime at in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02dZ" (tm.Unix.tm_year + 1900)
    (tm.Unix.tm_mon + 1) tm.Unix.tm_mday tm.Unix.tm_hour tm.Unix.tm_min
    tm.Unix.tm_sec

let chapters_applicable selection =
  String.equal selection.lane "all" && selection.state = None

let requirements_applicable selection =
  (String.equal selection.lane "borg" || String.equal selection.lane "all")
  && selection.state = None

let records_applicable selection =
  String.equal selection.lane "borg" || String.equal selection.lane "all"

let cards_applicable selection =
  String.equal selection.lane "cards" || String.equal selection.lane "all"

let unit_sentences =
  [ ( "chapters",
      "audited chapters of the implementation inventory: one row per .borg \
       chapter, with its verdict" );
    ( "borg_requirements",
      "executable leaves declared inside .borg books: one execution \
       declaration with exactly one nonempty scope" );
    ( "borg_execution_records",
      "factory Borge execution records: one brg_*.json file, however many \
       attempts it records" );
    ( "cards",
      "distinct card identities in the factory ledger: one claim#section, \
       however many runs or attempts carry it" ) ]

let render ?(selection = default_selection) model =
  let state = selection.state and project = selection.project in
  let chapters =
    if chapters_applicable selection then
      Some (select_matrix ~state ~project model.chapters)
    else None
  in
  let requirements =
    if requirements_applicable selection then
      Some (select_matrix ~state ~project model.requirements)
    else None
  in
  let records =
    if records_applicable selection then
      Some (select_matrix ~state ~project model.records)
    else None
  in
  let cards =
    if cards_applicable selection then
      Some (select_matrix ~state ~project model.cards)
    else None
  in
  let project_json =
    let names =
      match project with
      | Some wanted -> [ wanted ]
      | None -> project_names model
    in
    `Assoc
      (List.map
         (fun name ->
            let select applicable matrix =
              if applicable then
                `Int (select_matrix ~state ~project:(Some name) matrix)
              else `Null
            in
            ( name,
              `Assoc
                [ ("chapters", select (chapters_applicable selection) model.chapters);
                  ( "borg_requirements",
                    select (requirements_applicable selection) model.requirements );
                  ( "borg_execution_records",
                    select (records_applicable selection) model.records );
                  ("cards", select (cards_applicable selection) model.cards) ] ))
         names)
  in
  `Assoc
    [ ("schema", `String schema);
      ("generated_at", `String (iso8601 model.generated_at));
      ("units", `Assoc (List.map (fun (name, text) -> (name, `String text)) unit_sentences));
      ( "unit_note",
        `String
          "The four totals count different things; they must not be added \
           together." );
      ( "totals",
        `Assoc
          [ ("chapters", json_of_option_int chapters);
            ("borg_requirements", json_of_option_int requirements);
            ("borg_execution_records", json_of_option_int records);
            ("cards", json_of_option_int cards) ] );
      ( "lanes",
        `Assoc
          [ ( "cards",
              if cards_applicable selection then
                `Assoc
                  [ ("unit", `String "cards");
                    ("total", json_of_option_int cards);
                    ( "by_state",
                        json_of_states (filter_matrix ~state ~project model.cards) ) ]
              else `Null );
            ( "borg",
              if records_applicable selection then
                `Assoc
                  [ ("unit", `String "borg_execution_records");
                    ("total", json_of_option_int records);
                    ( "by_state",
                        json_of_states (filter_matrix ~state ~project model.records) );
                    ( "requirements",
                      if requirements_applicable selection then
                        `Assoc
                          [ ("unit", `String "borg_requirements");
                            ("total", json_of_option_int requirements);
                            ( "by_status",
                                json_of_states
                                  (filter_matrix ~state ~project model.requirements) ) ]
                      else `Null ) ]
              else `Null );
            ( "all",
              if String.equal selection.lane "all" then
                `Assoc
                  [ ("chapters", json_of_option_int chapters);
                    ("borg_requirements", json_of_option_int requirements);
                    ("borg_execution_records", json_of_option_int records);
                    ("cards", json_of_option_int cards) ]
              else `Null ) ] );
      ( "states",
        json_of_states (filter_matrix ~state ~project model.records) );
      ("projects", project_json);
      ( "filters",
        `Assoc
          [ ("lane", `String selection.lane);
            ("state", (match state with None -> `Null | Some value -> `String value));
            ( "project",
              match project with None -> `Null | Some value -> `String value ) ] );
      ( "sources",
        `Assoc
          [ ("borg_dir", `String model.sources.borg_dir);
            ("ledger", `String model.sources.ledger);
            ("audit_dir", `String model.sources.audit_dir);
            ("requirements", `String model.sources.requirements) ] ) ]

let string_of_json ?selection model =
  render ?selection model |> Yojson.Safe.pretty_to_string

(* ------------------------------------------------------------------ *)
(* Shipping                                                            *)
(* ------------------------------------------------------------------ *)

(* Sundial already reports through the log outbox: observability-ship.py
   `logs` drains <state>/outbox.jsonl and posts each row to /api/logs on the
   central server. A snapshot rides that path as one log event; no second
   transport and no second cursor. *)

let default_state_dir () =
  getenv_default "SUNDIAL_STATE_ROOT"
    (Filename.concat (Filename.concat (home ()) ".local/share") "sundial")

let rec mkdir_p path =
  if path <> "" && path <> "/" && not (Sys.file_exists path) then begin
    mkdir_p (Filename.dirname path);
    try Unix.mkdir path 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
  end

let ship ?state_dir json =
  let state_dir = match state_dir with Some dir -> dir | None -> default_state_dir () in
  let now = Unix.gettimeofday () in
  let tm = Unix.gmtime now in
  let id =
    Printf.sprintf "task-surface-%04d%02d%02d" (tm.Unix.tm_year + 1900)
      (tm.Unix.tm_mon + 1) tm.Unix.tm_mday
  in
  let event =
    `Assoc
      [ ("id", `String id);
        ("occurred_at", `String (iso8601 now));
        ("kind", `String "task-surface");
        ("snapshot", json) ]
  in
  mkdir_p state_dir;
  let outbox = Filename.concat state_dir "outbox.jsonl" in
  let channel =
    open_out_gen [ Open_append; Open_creat; Open_binary ] 0o600 outbox
  in
  Fun.protect
    ~finally:(fun () -> close_out_noerr channel)
    (fun () ->
      output_string channel (Yojson.Safe.to_string event);
      output_char channel '\n');
  (outbox, id)
