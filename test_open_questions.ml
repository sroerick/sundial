(* Unit test for the law in Spec section open-questions: the recorded open
   questions stay recorded. Each one is pinned verbatim here, so closing a
   question means replacing it with its answer in the same edit - never
   deleting it. An open question in pp-cron.borg is a recorded decision, not
   an unfinished sentence. *)

let failures = ref 0
let checks = ref 0

let check name cond =
  incr checks;
  if not cond then begin
    incr failures;
    Printf.printf "FAIL %s\n" name
  end

let has_sub hay needle =
  let nl = String.length needle and hl = String.length hay in
  let rec go i =
    i + nl <= hl && (String.sub hay i nl = needle || go (i + 1))
  in
  nl = 0 || go 0

(* The questions, each a stable identifying phrase of its paragraph. *)
let questions =
  [ ("wireguard-topology",
     "WireGuard topology: which of gregor, pricklypear.club,");
    ("root-jobs",
     "Root jobs: how many exist, and whether the doas named-command");
    ("running-state-rows",
     "Running-state rows: v1 ships terminal rows only.");
    ("where-this-book-lives",
     "Where this book lives long-term: standalone pp-cron repo, or");
    ("pp-projection",
     "PP projection (subsection lens): which space, which prim type,") ]

let () =
  let spec =
    match Spec.read_file "pp-cron.borg" with
    | Ok s -> s
    | Error e -> failwith ("cannot read pp-cron.borg: " ^ e)
  in
  check "open-questions section is present"
    (has_sub spec "(section open-questions");
  check "open-questions is no longer planned"
    (has_sub spec
       "(section open-questions\n  (doc \"Recorded so the next session does not relitigate from scratch\")\n  (status implemented)");
  List.iter
    (fun (id, phrase) ->
       check ("open question is still recorded: " ^ id) (has_sub spec phrase))
    questions;
  check "the list is pinned by this test, so a deletion is a failure"
    (has_sub spec "sundial/test_open_questions.ml pins this list");
  if !failures = 0 then
    Printf.printf "pp-cron open-questions: %d checks, all questions recorded\n"
      !checks
  else begin
    Printf.printf "pp-cron open-questions: %d failure(s)\n" !failures;
    exit 1
  end
