(* Unit test for the law in Spec section identity: one identity per box, the
   caller comes from the bearer token, and a payload naming another box is
   refused whole. The section is pinned together with the two code paths that
   enforce it, so weakening it back into a suggestion is a failing test rather
   than an edit nobody notices: obs_config.ml holds only DIGESTS of per-box
   tokens and refuses an admin token that doubles as one, and server.ml calls
   require_box before a single row is written. *)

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

let read_file_exn path =
  match Spec.read_file path with
  | Ok s -> s
  | Error m -> failwith ("cannot read " ^ path ^ ": " ^ m)

let () =
  let spec = read_file_exn "pp-cron.borg" in
  let server = read_file_exn "server.ml" in
  let obs_config = read_file_exn "obs_config.ml" in

  (* The section, its implemented status and its falsifiable sentences. *)
  check "identity section is present" (has_sub spec "(subsection identity");
  check "identity is no longer planned"
    (has_sub spec
       {|(subsection identity
   (doc "One tuna identity per box; caller comes from the token, and box must match it")
   (status implemented)|});
  check "ingest sets caller from the bearer"
    (has_sub spec "Ingest authenticates on the bearer and");
  check "box must equal the caller's identity name"
    (has_sub spec "must equal the caller's");
  check "a mismatch is refused whole with 403"
    (has_sub spec "refused whole (403, no partial row");
  check "a box token writes only its own box"
    (has_sub spec "a box token writes only its own box");
  check "the box token file is 0640 and fail-closed"
    (has_sub spec "at startup and fails closed if it is missing");
  check "tokens never appear in logs, schedules or the record"
    (has_sub spec "Tokens never appear");

  (* The enforcement: refusal before any write, digest-only box tokens. *)
  check "ingest refuses a foreign box before writing runs"
    (has_sub server
       "require_box principal request.Wire.box;\n  let count = \
        t.backend.Obs_db.upsert_cron_runs");
  check "ingest refuses a foreign box before writing jobs"
    (has_sub server
       "require_box principal request.Wire.box;\n  let count = \
        t.backend.Obs_db.replace_cron_jobs");
  check "reads are confined to the token's box"
    (has_sub server "let box = confine principal (List.assoc_opt \"box\" query)");
  check "the shared admin token must not double as a box token"
    (has_sub obs_config
       "OBSERVABILITY_TOKEN must not also be a box token");
  check "the config holds token digests, never tokens"
    (has_sub obs_config "hash of an empty token");

  if !failures = 0 then
    Printf.printf "pp-cron identity: %d checks, all laws hold\n" !checks
  else begin
    Printf.printf "pp-cron identity: %d failure(s)\n" !failures;
    exit 1
  end
