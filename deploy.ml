(* pp-cron deployment invariants: unprivileged execution, named-command
   OpenBSD doas.conf(5) privilege validation, filesystem layout checks,
   and store user_version forward migration / newer-schema refusal.

   Spec: sundial/pp-cron.borg#deployment. *)

let default_daemon_user = "_ppcron"
let default_jobs_dir = "/etc/pp-cron/jobs"
let default_env_dir = "/etc/pp-cron/env"
let default_state_dir = "/var/db/pp-cron"
let default_doas_conf = "/etc/doas.conf"
let default_log_file = "/var/log/pp-cron/pp-cron.log"

(* Flat-file store schema version persisted in <state_dir>/user_version.
   Start migrates older versions forward and refuses any newer version. *)
let current_store_version = 1

let user_version_path state_dir = Filename.concat state_dir "user_version"

let write_atomic ~path content =
  let tmp = path ^ ".tmp" in
  let oc = open_out_bin tmp in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () -> output_string oc content);
  Sys.rename tmp path

let read_store_version ~state_dir : (int option, string) result =
  let path = user_version_path state_dir in
  if not (Sys.file_exists path) then Ok None
  else
    match Spec.read_file path with
    | Error m -> Error (Printf.sprintf "%s: cannot read store user_version: %s" path m)
    | Ok raw -> (
      let s = String.trim raw in
      match int_of_string_opt s with
      | Some v when v >= 0 -> Ok (Some v)
      | _ ->
        Error
          (Printf.sprintf "%s: invalid store user_version %S (expected non-negative integer)"
             path s))

(* Migrate an existing or fresh store forward to [current_store_version]
   under user_version, and refuse to start if the store is from a newer
   schema than this binary knows. *)
let check_and_migrate_store ~state_dir : (int * int, string) result =
  match read_store_version ~state_dir with
  | Error m -> Error m
  | Ok None -> (
    try
      write_atomic ~path:(user_version_path state_dir)
        (Printf.sprintf "%d\n" current_store_version);
      Ok (0, current_store_version)
    with Sys_error m ->
      Error (Printf.sprintf "cannot initialize store user_version: %s" m))
  | Ok (Some v) when v = current_store_version -> Ok (v, v)
  | Ok (Some v) when v < current_store_version -> (
    try
      write_atomic ~path:(user_version_path state_dir)
        (Printf.sprintf "%d\n" current_store_version);
      Ok (v, current_store_version)
    with Sys_error m ->
      Error
        (Printf.sprintf "failed migrating store user_version %d -> %d: %s"
           v current_store_version m))
  | Ok (Some v) ->
    Error
      (Printf.sprintf
         "%s: store user_version %d is newer than supported version %d (refusing to start)"
         (user_version_path state_dir) v current_store_version)

(* ------------------------------------------------------------------ *)
(* Unprivileged daemon guard                                           *)
(* ------------------------------------------------------------------ *)

let check_unprivileged () : (unit, string) result =
  if Unix.geteuid () = 0 then
    Error
      "pp-cron daemon must run unprivileged (euid 0 refused; run as _ppcron \
       and authorize named root commands in /etc/doas.conf)"
  else Ok ()

(* ------------------------------------------------------------------ *)
(* OpenBSD doas.conf(5) parser and named-command privilege verifier    *)
(* ------------------------------------------------------------------ *)

type doas_action = [ `Permit | `Deny ]

type doas_rule = {
  line : int;
  action : doas_action;
  options : string list;
  identity : string;
  target : string option;
  cmd : string option;
  args : string list option;
}

type token = Word of string | Brace_group of string

let tokenize_doas_line ~file ~line (raw : string) : (token list, string) result =
  let n = String.length raw in
  let i = ref 0 in
  let tokens = ref [] in
  let err = ref None in
  let skip_ws () =
    while !i < n && (raw.[!i] = ' ' || raw.[!i] = '\t' || raw.[!i] = '\r') do
      incr i
    done
  in
  while !i < n && !err = None do
    skip_ws ();
    if !i >= n || raw.[!i] = '#' then i := n
    else if raw.[!i] = '{' then begin
      incr i;
      let start = !i in
      while !i < n && raw.[!i] <> '}' do
        incr i
      done;
      if !i >= n then
        err := Some (Printf.sprintf "%s:%d: unclosed '{' in doas rule" file line)
      else begin
        let inside = String.sub raw start (!i - start) in
        incr i;
        tokens := Brace_group (String.trim inside) :: !tokens
      end
    end
    else if raw.[!i] = '}' then begin
      err := Some (Printf.sprintf "%s:%d: unexpected '}' in doas rule" file line);
      incr i
    end
    else if raw.[!i] = '"' then begin
      incr i;
      let buf = Buffer.create 16 in
      let closed = ref false in
      while !i < n && not !closed do
        if raw.[!i] = '"' then begin
          incr i;
          closed := true
        end
        else if raw.[!i] = '\\' && !i + 1 < n then begin
          incr i;
          Buffer.add_char buf raw.[!i];
          incr i
        end
        else begin
          Buffer.add_char buf raw.[!i];
          incr i
        end
      done;
      if not !closed then
        err := Some (Printf.sprintf "%s:%d: unterminated string in doas rule" file line)
      else tokens := Word (Buffer.contents buf) :: !tokens
    end
    else begin
      let buf = Buffer.create 16 in
      while
        !i < n
        && raw.[!i] <> ' ' && raw.[!i] <> '\t' && raw.[!i] <> '\r'
        && raw.[!i] <> '#' && raw.[!i] <> '{' && raw.[!i] <> '}'
      do
        Buffer.add_char buf raw.[!i];
        incr i
      done;
      tokens := Word (Buffer.contents buf) :: !tokens
    end
  done;
  match !err with
  | Some m -> Error m
  | None -> Ok (List.rev !tokens)

let parse_doas_rule ~file ~line tokens : (doas_rule, string) result =
  let fail fmt = Printf.ksprintf (fun m -> Error (Printf.sprintf "%s:%d: %s" file line m)) fmt in
  match tokens with
  | [] -> fail "empty rule"
  | Word act :: rest when act = "permit" || act = "deny" ->
    let action = if act = "permit" then `Permit else `Deny in
    let rec take_options acc = function
      | Word ("nopass" | "nolog" | "persist" | "keepenv" as opt) :: tl ->
        take_options (opt :: acc) tl
      | Word "setenv" :: Brace_group grp :: tl ->
        take_options (("setenv{" ^ grp ^ "}") :: acc) tl
      | Word "setenv" :: _ -> Error (Printf.sprintf "%s:%d: setenv expects { ... }" file line)
      | remaining -> Ok (List.rev acc, remaining)
    in
    (match take_options [] rest with
     | Error m -> Error m
     | Ok (options, Word identity :: tl) ->
       let target, tl =
         match tl with
         | Word "as" :: Word tgt :: rest2 -> (Some tgt, rest2)
         | _ -> (None, tl)
       in
       let cmd, tl =
         match tl with
         | Word "cmd" :: Word c :: rest2 -> (Some c, rest2)
         | _ -> (None, tl)
       in
       let args_res =
         match tl with
         | [] -> Ok None
         | Word "args" :: arg_toks -> (
           if cmd = None then
             fail "args clause requires a preceding cmd clause"
           else
             let rec collect acc = function
               | [] -> Ok (Some (List.rev acc))
               | Word w :: rest2 -> collect (w :: acc) rest2
               | Brace_group _ :: _ -> fail "unexpected '{...}' in args clause"
             in
             collect [] arg_toks)
         | Word other :: _ -> fail "unexpected token %S in doas rule" other
         | Brace_group _ :: _ -> fail "unexpected '{...}' in doas rule"
       in
       (match args_res with
        | Error m -> Error m
        | Ok args -> Ok { line; action; options; identity; target; cmd; args })
     | Ok (_, []) -> fail "missing identity in doas rule"
     | Ok (_, Brace_group _ :: _) -> fail "expected identity, got '{...}'")
  | Word other :: _ -> fail "expected permit or deny, got %S" other
  | Brace_group _ :: _ -> fail "expected permit or deny, got '{...}'"

let parse_doas_conf ~file (src : string) : (doas_rule list, string list) result =
  let lines = String.split_on_char '\n' src in
  let rules = ref [] and errs = ref [] in
  List.iteri
    (fun idx raw ->
       let line = idx + 1 in
       match tokenize_doas_line ~file ~line raw with
       | Error m -> errs := m :: !errs
       | Ok [] -> ()
       | Ok toks -> (
         match parse_doas_rule ~file ~line toks with
         | Ok r -> rules := r :: !rules
         | Error m -> errs := m :: !errs))
    lines;
  if !errs <> [] then Error (List.rev !errs)
  else Ok (List.rev !rules)

let forbidden_general_shells =
  [ "/bin/sh"; "/bin/ksh"; "/bin/bash"; "/bin/csh"; "/bin/zsh";
    "/usr/bin/env"; "/usr/bin/doas"; "/usr/local/bin/bash"; "/usr/local/bin/zsh";
    "sh"; "ksh"; "bash"; "csh"; "zsh"; "env"; "doas" ]

let identity_matches ~daemon_user id =
  String.equal id daemon_user || String.equal id (":" ^ daemon_user)

(* Never a general doas rule for the daemon user: every permit rule for
   _ppcron must specify an explicit target (`as root`), include `nopass`
   (daemon spawns non-interactive `doas -n`), name an explicit absolute
   command path, and never permit a general shell or command wrapper. *)
let check_doas_rules ~file ~daemon_user (rules : doas_rule list) : string list =
  List.concat_map
    (fun (r : doas_rule) ->
       if r.action = `Permit && identity_matches ~daemon_user r.identity then
         let errs = ref [] in
         let add m = errs := m :: !errs in
         (match r.target with
          | None ->
            add
              (Printf.sprintf
                 "%s:%d: doas rule for %s must specify an explicit `as <target>` \
                  (omitted `as` matches every user)"
                 file r.line daemon_user)
          | Some _ -> ());
         if not (List.mem "nopass" r.options) then
           add
             (Printf.sprintf
                "%s:%d: doas rule for %s must include `nopass` for non-interactive \
                 `doas -n`"
                file r.line daemon_user);
         (match r.cmd with
          | None ->
            add
              (Printf.sprintf
                 "%s:%d: general doas rule without explicit cmd is forbidden for %s"
                 file r.line daemon_user)
          | Some c when String.length c = 0 || c.[0] <> '/' ->
            add
              (Printf.sprintf
                 "%s:%d: doas rule for %s must name an absolute command path, got %S"
                 file r.line daemon_user c)
          | Some c when List.mem c forbidden_general_shells ->
            add
              (Printf.sprintf
                 "%s:%d: doas rule for %s must not grant a general shell or wrapper (%s)"
                 file r.line daemon_user c)
          | Some _ -> ());
         List.rev !errs
       else [])
    rules

let is_doas_prog p = String.equal p "doas" || String.equal p "/usr/bin/doas"

(* Strip leading doas flags (-n, -s is refused, -u root) to recover the
   named privileged command and its arguments. *)
let unwrap_doas_argv ~job_name args : (string * string list, string) result =
  let rec go = function
    | "-n" :: rest -> go rest
    | "-u" :: "root" :: rest -> go rest
    | "-u" :: other :: _ ->
      Error
        (Printf.sprintf
           "job %S: doas target user %S is not supported (expected root)"
           job_name other)
    | "-s" :: _ ->
      Error (Printf.sprintf "job %S: doas -s (shell) is forbidden" job_name)
    | "--" :: prog :: rest -> Ok (prog, rest)
    | flag :: _ when String.length flag > 0 && flag.[0] = '-' ->
      Error
        (Printf.sprintf "job %S: unsupported doas flag %S in cmd" job_name flag)
    | prog :: rest -> Ok (prog, rest)
    | [] ->
      Error
        (Printf.sprintf "job %S: doas invocation is missing a target command"
           job_name)
  in
  match go args with
  | Error _ as e -> e
  | Ok (prog, rest) ->
    if String.length prog = 0 || prog.[0] <> '/' then
      Error
        (Printf.sprintf
           "job %S: privileged command %S must be an absolute path"
           job_name prog)
    else Ok (prog, rest)

(* Returns None if the job runs completely unprivileged, or Some (Ok (prog, args))
   if it declares privilege (as_root=true or invokes doas). *)
let privileged_command (job : Spec.job) :
    (string * string list, string) result option =
  match job.Spec.cmd with
  | prog :: rest when is_doas_prog prog ->
    Some (unwrap_doas_argv ~job_name:job.name rest)
  | prog :: rest when job.Spec.as_root ->
    if String.length prog = 0 || prog.[0] <> '/' then
      Some
        (Error
           (Printf.sprintf
              "job %S: as-root command %S must be an absolute path"
              job.name prog))
    else Some (Ok (prog, rest))
  | [] when job.Spec.as_root ->
    Some (Error (Printf.sprintf "job %S: as-root job has empty cmd" job.name))
  | _ -> None

(* Effective argv to spawn: if the job declares (as-root true) without
   already prepending doas, invoke non-interactive /usr/bin/doas -n. *)
let effective_cmd (job : Spec.job) : string list =
  match job.Spec.cmd with
  | prog :: _ when job.Spec.as_root && not (is_doas_prog prog) ->
    "/usr/bin/doas" :: "-n" :: job.Spec.cmd
  | cmd -> cmd

let rule_matches ~daemon_user ~target ~cmd ~args (r : doas_rule) =
  identity_matches ~daemon_user r.identity
  && (match r.target with None -> true | Some t -> String.equal t target)
  && (match r.cmd with None -> true | Some c -> String.equal c cmd)
  && (match r.args with None -> true | Some expected -> expected = args)

(* OpenBSD doas.conf(5) evaluates rules top-to-bottom; the last matching rule wins.
   A matching permit rule only authorizes non-interactive `doas -n` when it
   explicitly carries `nopass` and an explicit target. *)
let is_permitted ~daemon_user ~target ~cmd ~args (rules : doas_rule list) : bool =
  let last_rule =
    List.fold_left
      (fun acc r ->
         if rule_matches ~daemon_user ~target ~cmd ~args r then Some r
         else acc)
      None rules
  in
  match last_rule with
  | Some { action = `Permit; options; target = Some _; _ } ->
    List.mem "nopass" options
  | Some _ | None -> false

let verify_jobs_against_doas ?(daemon_user = default_daemon_user)
    ?(doas_conf = default_doas_conf) ?(require_file = false)
    (jobs : Spec.job list) : (unit, string list) result =
  let priv_jobs =
    List.filter_map
      (fun job ->
         match privileged_command job with
         | None -> None
         | Some res -> Some (job, res))
      jobs
  in
  if priv_jobs = [] && not require_file then Ok ()
  else
    match Spec.read_file doas_conf with
    | Error m ->
      Error
        [ Printf.sprintf
            "cannot read doas config %s (%s); privileged job check fails closed"
            doas_conf m ]
    | Ok src -> (
      match parse_doas_conf ~file:doas_conf src with
      | Error errs -> Error errs
      | Ok rules ->
        let rule_errs = check_doas_rules ~file:doas_conf ~daemon_user rules in
        let job_errs =
          List.filter_map
            (fun (job, res) ->
               match res with
               | Error m -> Some m
               | Ok (cmd, args) ->
                 if is_permitted ~daemon_user ~target:"root" ~cmd ~args rules
                 then None
                 else
                   Some
                     (Printf.sprintf
                        "job %S: privileged command %S%s is not permitted for %s as root in %s"
                        job.Spec.name cmd
                        (if args = [] then ""
                         else " " ^ String.concat " " args)
                        daemon_user doas_conf))
            priv_jobs
        in
        let all_errs = rule_errs @ job_errs in
        if all_errs = [] then Ok () else Error all_errs)

(* ------------------------------------------------------------------ *)
(* Filesystem layout and permission checks                             *)
(* ------------------------------------------------------------------ *)

let check_dir_mode ~label ~expected_mode ~allow_tighter path : string list =
  match Unix.stat path with
  | exception Unix.Unix_error (e, _, _) ->
    [ Printf.sprintf "%s (%s): %s" label path (Unix.error_message e) ]
  | st ->
    let errs = ref [] in
    if st.Unix.st_kind <> Unix.S_DIR then
      errs := Printf.sprintf "%s (%s): expected a directory" label path :: !errs;
    let mode = st.Unix.st_perm land 0o777 in
    let ok =
      if allow_tighter then
        (mode land lnot expected_mode) = 0 && (mode land 0o700) = 0o700
      else mode = expected_mode
    in
    if not ok then
      errs :=
        Printf.sprintf "%s (%s): mode %04o, expected %04o" label path mode
          expected_mode
        :: !errs;
    List.rev !errs

let check_token_mode ~path : string list =
  match Unix.stat path with
  | exception Unix.Unix_error (e, _, _) ->
    [ Printf.sprintf "token file (%s): %s" path (Unix.error_message e) ]
  | st ->
    let errs = ref [] in
    if st.Unix.st_kind <> Unix.S_REG then
      errs := Printf.sprintf "token file (%s): expected a regular file" path :: !errs;
    let mode = st.Unix.st_perm land 0o777 in
    if mode <> 0o640 && mode <> 0o600 then
      errs :=
        Printf.sprintf
          "token file (%s): mode %04o, expected 0640 or 0600 (never world-readable)"
          path mode
        :: !errs;
    List.rev !errs

let check_layout ?(daemon_user = default_daemon_user) ?jobs_dir ?env_dir
    ?token_file ?state_dir ?doas_conf () : (unit, string list) result =
  let errs = ref [] in
  let add xs = errs := List.rev_append xs !errs in
  let loaded_jobs =
    match jobs_dir with
    | None -> []
    | Some dir ->
      add (check_dir_mode ~label:"jobs directory" ~expected_mode:0o755
             ~allow_tighter:false dir);
      (match Spec.check_dir dir with
       | Ok jobs -> jobs
       | Error e ->
         add e;
         [])
  in
  (match env_dir with
   | None -> ()
   | Some dir ->
     add (check_dir_mode ~label:"env directory" ~expected_mode:0o700
            ~allow_tighter:false dir));
  (match token_file with
   | None -> ()
   | Some path -> add (check_token_mode ~path));
  (match state_dir with
   | None -> ()
   | Some dir ->
     add (check_dir_mode ~label:"state directory" ~expected_mode:0o755
            ~allow_tighter:true dir);
     let spool = Filename.concat dir "spool" in
     if Sys.file_exists spool then
       add (check_dir_mode ~label:"spool directory" ~expected_mode:0o755
              ~allow_tighter:true spool);
     (match read_store_version ~state_dir:dir with
      | Error m -> add [ m ]
      | Ok None -> ()
      | Ok (Some v) when v > current_store_version ->
        add
          [ Printf.sprintf
              "%s: store user_version %d is newer than supported version %d"
              (user_version_path dir) v current_store_version ]
      | Ok (Some _) -> ()));
  (match doas_conf with
   | Some path -> (
     match verify_jobs_against_doas ~daemon_user ~doas_conf:path
             ~require_file:true loaded_jobs
     with
     | Ok () -> ()
     | Error e -> add e)
   | None -> (
     match verify_jobs_against_doas ~daemon_user ~require_file:false loaded_jobs
     with
     | Ok () -> ()
     | Error e -> add e));
  match List.rev !errs with [] -> Ok () | es -> Error es
