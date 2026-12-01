(* Unit test for the law in Spec section acceptance: each falsifiable gate
   stays recorded, verbatim, with the failure it forbids. Every gate is
   pinned here, so weakening a gate into a claim a working dashboard could
   satisfy is a failing test, not an edit nobody notices. The gates
   themselves are exercised by sundial/test_spec.ml (A3, A5, A6, A7, A8,
   A9, A11) and the ship/store tests (A1, A2, A4, A10); this file pins the
   contract they answer to. *)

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

(* The gates, each a stable identifying phrase of its paragraph: the id,
   the scenario, and the failure it forbids. *)
let gates =
  [ ("A1", "A1 harbor-kill: stop tuna, run a job. Row lands locally, ships");
    ("A2", "A2 netless: no route to central, jobs still fire on schedule for an");
    ("A3", "A3 daemon-kill: SIGKILL the daemon. Central reports a heartbeat gap");
    ("A4", "A4 duplicate-post: post the same batch twice; one row, updated");
    ("A5", "A5 bad-config: corrupt one schedule file; `check` exits nonzero;");
    ("A6", "A6 timeout-orphan: job spawns a grandchild that outlives the");
    ("A7", "A7 chatty: job writes 1 GiB; no deadlock, log_bytes reports the");
    ("A8", "A8 clock-step: step the wall clock forward 2h and back 2h under a");
    ("A9", "A9 retention: prune with unsent outbox rows present; the runs");
    ("A10", "A10 confinement: gregor's token posting box=wyo is refused whole");
    ("A11", "A11 false-missing: a daily job with heartbeat 26h and one late") ]

let () =
  let spec =
    match Spec.read_file "pp-cron.borg" with
    | Ok s -> s
    | Error e -> failwith ("cannot read pp-cron.borg: " ^ e)
  in
  check "acceptance section is present" (has_sub spec "(section acceptance");
  check "acceptance is no longer planned"
    (has_sub spec
       "(section acceptance\n  (doc \"Falsifiable gates; each one kills a specific way this design could be a lie\")\n  (status implemented)");
  List.iter
    (fun (id, phrase) ->
       check ("acceptance gate is still recorded: " ^ id) (has_sub spec phrase))
    gates;
  check "each gate names the failure it forbids, not a dashboard"
    (has_sub spec "Each gate names the failure it forbids.");
  check "the gate list is pinned by this test, so a deletion is a failure"
    (has_sub spec "sundial/test_acceptance.ml pins this list");
  if !failures = 0 then
    Printf.printf "pp-cron acceptance: %d checks, all gates recorded\n" !checks
  else begin
    Printf.printf "pp-cron acceptance: %d failure(s)\n" !failures;
    exit 1
  end
