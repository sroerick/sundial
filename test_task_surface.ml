(* Quantity and filter laws for the task-count snapshot.

   These are unit tests over small fixtures: they pin the counting and
   filtering semantics, not one day's numbers. *)

open Task_surface

let write path text =
  let channel = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr channel)
    (fun () -> output_string channel text)

let temp_dir () =
  let base = Filename.temp_file "task-surface-test" "" in
  Sys.remove base;
  Unix.mkdir base 0o755;
  base

let fixtures dir =
  let borg = Filename.concat dir "borge" in
  Unix.mkdir borg 0o755;
  write
    (Filename.concat borg "brg_a.json")
    {|{"claim":"spec.midden.log","section":"log/write","state":"MERGED","execution_id":"brg_a"}|};
  write
    (Filename.concat borg "brg_b.json")
    {|{"claim":"spec.pp.film","section":"film/edit","state":"CODE","execution_id":"brg_b"}|};
  (* Lock files and non-records in the directory must not be counted. *)
  write (Filename.concat borg "brg_b.json.lock") "x";
  let ledger = Filename.concat dir "ledger.jsonl" in
  write ledger
    (String.concat "\n"
       [ {|{"card_id":"brg_a","source":{"claim":"spec.midden.log"}}|};
         (* A second row for one card: cards count identities, not rows. *)
         {|{"card_id":"brg_a"}|};
         {|{"card_id":"brg_b","source":{"claim":"spec.pp.film"}}|};
         (* A card the ledger knows and no execution record carries. *)
         {|{"source":{"execution_id":"brg_c","claim":"spec.tuna.x"}}|};
         "" ]);
  let audit = Filename.concat dir "audit" in
  Unix.mkdir audit 0o755;
  write
    (Filename.concat audit "all.rows.tsv")
    (String.concat "\n"
       [ "midden/log.borg\tspec.midden.log\tcode\timplemented\twork\tNO WORK ROW\tevidence\timplemented\thigh\tnote";
         "pp/film.borg\tspec.pp.film\tdesign\tpartial\twork\tNO WORK ROW\tevidence\tdesign-only\tmedium\tnote";
         "tuna/x.borg\tspec.tuna.x\tdesign\tpartial\twork\tNO WORK ROW\tevidence\tblocked\tlow\tnote";
         "" ]);
  let requirements = Filename.concat dir "requirements.json" in
  write requirements
    {|{"ready":[{"id":"spec.midden.log#log/write","path":"midden/log.borg","status":"implemented"},{"id":"spec.midden.log#log/read","path":"midden/log.borg","status":"planned"},{"id":"spec.pp.film#film/edit","path":"pp/film.borg","status":"in-progress"}],"out_of_scope":[{"id":"spec.pp.film#film/edit","path":"pp/film.borg","status":"in-progress"}]}|};
  { borg_dir = borg; ledger; audit_dir = audit; requirements }

let model () = load (fixtures (temp_dir ()))

let total name json =
  match
    Yojson.Safe.Util.(json |> member "totals" |> member name) with
  | `Int n -> Some n
  | `Null -> None
  | _ -> Alcotest.failf "totals.%s is not an int or null" name

let project_total project name json =
  match
    Yojson.Safe.Util.(json |> member "projects" |> member project |> member name)
  with
  | `Int n -> n
  | `Null -> Alcotest.failf "projects.%s.%s is null" project name
  | _ -> Alcotest.failf "projects.%s.%s is not an int" project name

let snapshot selection = render ~selection (model ())

let all = { lane = "all"; state = None; project = None }

(* Four units, one snapshot, four different denominators. *)
let test_units_stay_separate () =
  let json = snapshot all in
  Alcotest.(check (option int)) "chapters" (Some 3) (total "chapters" json);
  Alcotest.(check (option int)) "requirements" (Some 3)
    (total "borg_requirements" json);
  Alcotest.(check (option int)) "records" (Some 2)
    (total "borg_execution_records" json);
  Alcotest.(check (option int)) "cards" (Some 3) (total "cards" json);
  Alcotest.(check string) "unit note names the hazard"
    "The four totals count different things; they must not be added together."
    Yojson.Safe.Util.(json |> member "unit_note" |> to_string)

(* One card per claim#section however many ledger rows carry it; state comes
   from the execution record when one exists. *)
let test_card_identity_and_state () =
  let json = snapshot all in
  let states = Yojson.Safe.Util.(json |> member "lanes" |> member "cards" |> member "by_state") in
  Alcotest.(check int) "merged cards" 1
    Yojson.Safe.Util.(states |> member "MERGED" |> to_int);
  Alcotest.(check int) "code cards" 1
    Yojson.Safe.Util.(states |> member "CODE" |> to_int);
  Alcotest.(check int) "card without a record is not dropped" 1
    Yojson.Safe.Util.(states |> member "unknown" |> to_int)

(* A lane filter selects units; it never re-labels another unit's count. *)
let test_lane_filter () =
  let cards = snapshot { all with lane = "cards" } in
  Alcotest.(check (option int)) "cards lane keeps cards" (Some 3)
    (total "cards" cards);
  Alcotest.(check (option int)) "cards lane nulls chapters" None
    (total "chapters" cards);
  Alcotest.(check (option int)) "cards lane nulls records" None
    (total "borg_execution_records" cards);
  let borg = snapshot { all with lane = "borg" } in
  Alcotest.(check (option int)) "borg lane keeps records" (Some 2)
    (total "borg_execution_records" borg);
  Alcotest.(check (option int)) "borg lane keeps requirements" (Some 3)
    (total "borg_requirements" borg);
  Alcotest.(check (option int)) "borg lane nulls cards" None
    (total "cards" borg)

(* Work state lives on cards and execution records only. A state filter must
   leave chapters and requirements null, not zero: they were not counted. *)
let test_state_filter () =
  let code = snapshot { all with state = Some "CODE" } in
  Alcotest.(check (option int)) "one record in CODE" (Some 1)
    (total "borg_execution_records" code);
  Alcotest.(check (option int)) "one card in CODE" (Some 1)
    (total "cards" code);
  Alcotest.(check (option int)) "chapters have no work state" None
    (total "chapters" code);
  Alcotest.(check (option int)) "requirements have no work state" None
    (total "borg_requirements" code)

(* The project filter narrows every unit through its own project key. *)
let test_project_filter () =
  let midden = snapshot { all with project = Some "midden" } in
  Alcotest.(check (option int)) "midden chapters" (Some 1)
    (total "chapters" midden);
  Alcotest.(check (option int)) "midden requirements" (Some 2)
    (total "borg_requirements" midden);
  Alcotest.(check (option int)) "midden records" (Some 1)
    (total "borg_execution_records" midden);
  Alcotest.(check (option int)) "midden cards" (Some 1)
    (total "cards" midden);
  Alcotest.(check int) "per-project table agrees" 2
    (project_total "midden" "borg_requirements" midden)

(* A project with no rows is a counted zero for applicable units. *)
let test_unknown_project_is_zero () =
  let nope = snapshot { all with project = Some "nowhere" } in
  Alcotest.(check (option int)) "no chapters" (Some 0)
    (total "chapters" nope);
  Alcotest.(check (option int)) "no records" (Some 0)
    (total "borg_execution_records" nope)

(* Filters compose; the echoed filter block states what was applied. *)
let test_filters_compose_and_echo () =
  let json = snapshot { lane = "borg"; state = Some "MERGED"; project = Some "midden" } in
  Alcotest.(check (option int)) "midden MERGED record" (Some 1)
    (total "borg_execution_records" json);
  Alcotest.(check (option int)) "midden requirements under state filter" None
    (total "borg_requirements" json);
  let filters = Yojson.Safe.Util.(json |> member "filters") in
  Alcotest.(check string) "lane echoed" "borg"
    Yojson.Safe.Util.(filters |> member "lane" |> to_string);
  Alcotest.(check string) "state echoed" "MERGED"
    Yojson.Safe.Util.(filters |> member "state" |> to_string)

let () =
  Alcotest.run "task-surface"
    [ ( "counting",
        [ Alcotest.test_case "units stay separate" `Quick test_units_stay_separate;
          Alcotest.test_case "card identity and state" `Quick
            test_card_identity_and_state ] );
      ( "filtering",
        [ Alcotest.test_case "lane" `Quick test_lane_filter;
          Alcotest.test_case "state" `Quick test_state_filter;
          Alcotest.test_case "project" `Quick test_project_filter;
          Alcotest.test_case "unknown project is zero" `Quick
            test_unknown_project_is_zero;
          Alcotest.test_case "compose and echo" `Quick
            test_filters_compose_and_echo ] ) ]
