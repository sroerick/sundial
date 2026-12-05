(* Tests for sundial/pp-cron.borg#deployment:
   - OpenBSD doas.conf(5) parsing and named-command privilege checks
   - Refusal of wildcard / shell doas rules for _ppcron
   - Store user_version forward migration and newer-schema refusal
   - Filesystem layout permission checks (jobs 0755, env 0700, token 0640)
   - Live SIGUSR1 log reopen on pp-cron.exe run
   - Shipped deploy artifacts and borg section pin. *)

let rec rm_rf path =
  if Sys.file_exists path then
    match (Unix.lstat path).Unix.st_kind with
    | Unix.S_DIR ->
      Array.iter (fun n -> rm_rf (Filename.concat path n)) (Sys.readdir path);
      Unix.rmdir path
    | _ ->
      (try Unix.chmod path 0o600 with _ -> ());
      Unix.unlink path

let with_temp_dir prefix f =
  let dir =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "%s-%d-%d" prefix (Unix.getpid ()) (Random.bits ()))
  in
  Unix.mkdir dir 0o755;
  Fun.protect ~finally:(fun () -> rm_rf dir) (fun () -> f dir)

let write_file ?(perm = 0o644) path content =
  let oc = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () -> output_string oc content);
  Unix.chmod path perm

let read_file path =
  match Spec.read_file path with
  | Ok s -> s
  | Error m -> Alcotest.failf "cannot read %s: %s" path m

let has_sub hay needle =
  let nl = String.length needle and hl = String.length hay in
  let rec go i =
    i + nl <= hl && (String.sub hay i nl = needle || go (i + 1))
  in
  nl = 0 || go 0

let job_sexp ?(as_root = false) ?(cmd = {|"/bin/true"|}) name =
  let root_line = if as_root then "\n  (as-root true)" else "" in
  Printf.sprintf
    {|(job %S
  (schedule "*/5 * * * *")
  (tz "UTC")
  (cmd %s)
  (timeout 60)
  (heartbeat 600)%s)
|}
    name cmd root_line

(* ------------------------------------------------------------------ *)
(* doas.conf parsing and named-command privilege verification          *)
(* ------------------------------------------------------------------ *)

let test_doas_named_command_ok () =
  with_temp_dir "sundial-doas-ok" (fun dir ->
      let jobs_dir = Filename.concat dir "jobs" in
      Unix.mkdir jobs_dir 0o755;
      write_file (Filename.concat jobs_dir "acme.sexp")
        (job_sexp ~as_root:true
           ~cmd:{|"/usr/local/bin/acme-client" "-n" "pricklypear.club"|}
           "acme-renew");
      write_file (Filename.concat jobs_dir "plain.sexp")
        (job_sexp "plain-job");
      let doas_conf = Filename.concat dir "doas.conf" in
      write_file doas_conf
        "# Reviewed rules\n\
         permit nopass _ppcron as root cmd /usr/local/bin/acme-client args -n pricklypear.club\n";
      match Spec.check_dir jobs_dir with
      | Error errs -> Alcotest.failf "unexpected spec errors: %s" (String.concat "; " errs)
      | Ok jobs -> (
        (match Deploy.verify_jobs_against_doas ~doas_conf ~require_file:true jobs with
         | Ok () -> ()
         | Error errs ->
           Alcotest.failf "expected named doas rule to pass, got: %s"
             (String.concat "; " errs));
        let acme = List.find (fun (j : Spec.job) -> j.name = "acme-renew") jobs in
        Alcotest.(check (list string)) "effective_cmd wraps as-root with doas -n"
          [ "/usr/bin/doas"; "-n"; "/usr/local/bin/acme-client"; "-n";
            "pricklypear.club" ]
          (Deploy.effective_cmd acme)))

let test_doas_refuses_wildcard_and_shells () =
  with_temp_dir "sundial-doas-bad" (fun dir ->
      let jobs_dir = Filename.concat dir "jobs" in
      Unix.mkdir jobs_dir 0o755;
      write_file (Filename.concat jobs_dir "plain.sexp") (job_sexp "plain");
      let jobs = Result.get_ok (Spec.check_dir jobs_dir) in
      let wildcard = Filename.concat dir "wildcard.conf" in
      write_file wildcard "permit nopass _ppcron as root\n";
      (match Deploy.verify_jobs_against_doas ~doas_conf:wildcard ~require_file:true jobs with
       | Ok () -> Alcotest.fail "wildcard doas rule for _ppcron must be refused"
       | Error errs ->
         Alcotest.(check bool) "names general rule refusal" true
           (List.exists (fun e -> has_sub e "general doas rule") errs));
      let shell = Filename.concat dir "shell.conf" in
      write_file shell "permit nopass _ppcron as root cmd /bin/sh\n";
      (match Deploy.verify_jobs_against_doas ~doas_conf:shell ~require_file:true jobs with
       | Ok () -> Alcotest.fail "shell doas rule for _ppcron must be refused"
       | Error errs ->
         Alcotest.(check bool) "names shell refusal" true
           (List.exists (fun e -> has_sub e "general shell") errs)))

let test_doas_refuses_unpermitted_and_denied () =
  with_temp_dir "sundial-doas-deny" (fun dir ->
      let jobs_dir = Filename.concat dir "jobs" in
      Unix.mkdir jobs_dir 0o755;
      write_file (Filename.concat jobs_dir "acme.sexp")
        (job_sexp ~as_root:true
           ~cmd:{|"/usr/local/bin/acme-client" "-n" "other.example"|}
           "acme-other");
      write_file (Filename.concat jobs_dir "direct.sexp")
        (job_sexp ~as_root:false
           ~cmd:{|"/usr/bin/doas" "-n" "/usr/sbin/rcctl" "restart" "httpd"|}
           "direct-doas");
      let jobs = Result.get_ok (Spec.check_dir jobs_dir) in
      (* Wrong args for acme-other, and rcctl denied by later last-match-wins rule *)
      let doas_conf = Filename.concat dir "doas.conf" in
      write_file doas_conf
        "permit nopass _ppcron as root cmd /usr/local/bin/acme-client args -n pricklypear.club\n\
         permit nopass _ppcron as root cmd /usr/sbin/rcctl args restart httpd\n\
         deny _ppcron as root cmd /usr/sbin/rcctl args restart httpd\n";
      match Deploy.verify_jobs_against_doas ~doas_conf ~require_file:true jobs with
      | Ok () -> Alcotest.fail "unpermitted args and denied rule must both be refused"
      | Error errs ->
        Alcotest.(check int) "two privileged jobs refused" 2 (List.length errs))

let test_doas_stray_brace_and_omitted_as_and_nopass () =
  (* Regression 1: stray '}' in doas.conf must return Error and never loop forever *)
  (match Deploy.parse_doas_conf ~file:"stray.conf" "permit nopass _ppcron } as root\n" with
   | Ok _ -> Alcotest.fail "stray '}' must fail parsing"
   | Error errs ->
     Alcotest.(check bool) "reports unexpected '}'" true
       (List.exists (fun e -> has_sub e "unexpected '}'") errs));

  with_temp_dir "sundial-doas-target" (fun dir ->
      let jobs_dir = Filename.concat dir "jobs" in
      Unix.mkdir jobs_dir 0o755;
      write_file (Filename.concat jobs_dir "acme.sexp")
        (job_sexp ~as_root:true
           ~cmd:{|"/usr/local/bin/acme-client" "-n" "pricklypear.club"|}
           "acme-renew");
      let jobs = Result.get_ok (Spec.check_dir jobs_dir) in

      (* Regression 2a: permit without explicit `as <target>` is refused *)
      let no_as = Filename.concat dir "no-as.conf" in
      write_file no_as
        "permit nopass _ppcron cmd /usr/local/bin/acme-client args -n pricklypear.club\n";
      (match Deploy.verify_jobs_against_doas ~doas_conf:no_as ~require_file:true jobs with
       | Ok () -> Alcotest.fail "permit without explicit `as` must be refused"
       | Error errs ->
         Alcotest.(check bool) "mentions explicit as <target>" true
           (List.exists (fun e -> has_sub e "explicit `as <target>`") errs));

      (* Regression 2b: permit without `nopass` is refused for non-interactive doas -n *)
      let no_nopass = Filename.concat dir "no-nopass.conf" in
      write_file no_nopass
        "permit _ppcron as root cmd /usr/local/bin/acme-client args -n pricklypear.club\n";
      (match Deploy.verify_jobs_against_doas ~doas_conf:no_nopass ~require_file:true jobs with
       | Ok () -> Alcotest.fail "permit without nopass must be refused"
       | Error errs ->
         Alcotest.(check bool) "mentions nopass" true
           (List.exists (fun e -> has_sub e "nopass") errs));

      (* Regression 2c: `deny _ppcron` with omitted `as` matches all targets and denies *)
      let deny_all = Filename.concat dir "deny-all.conf" in
      write_file deny_all
        "permit nopass _ppcron as root cmd /usr/local/bin/acme-client args -n pricklypear.club\n\
         deny _ppcron\n";
      match Deploy.verify_jobs_against_doas ~doas_conf:deny_all ~require_file:true jobs with
      | Ok () -> Alcotest.fail "`deny _ppcron` without `as` must match and deny"
      | Error errs ->
        Alcotest.(check bool) "acme-renew denied by blanket deny" true
          (List.exists (fun e -> has_sub e "acme-renew") errs))

let test_as_root_spec_validation () =
  with_temp_dir "sundial-as-root-spec" (fun dir ->
      let rel = Filename.concat dir "rel.sexp" in
      write_file rel (job_sexp ~as_root:true ~cmd:{|"acme-client"|} "rel-root");
      (match Spec.job_of_file rel with
       | Ok _ -> Alcotest.fail "relative cmd on as-root job must be refused"
       | Error m ->
         Alcotest.(check bool) "refuses relative path" true
           (has_sub m "absolute path"));
      let bad = Filename.concat dir "bad.sexp" in
      write_file bad
        {|(job "bad-root"
  (schedule "*/5 * * * *")
  (tz "UTC")
  (cmd "/bin/true")
  (timeout 60)
  (heartbeat 600)
  (as-root maybe))
|};
      match Spec.job_of_file bad with
      | Ok _ -> Alcotest.fail "invalid as-root value must be refused"
      | Error m ->
        Alcotest.(check bool) "names expected true | false" true
          (has_sub m "expected true | false"))

(* ------------------------------------------------------------------ *)
(* Store user_version forward migration and newer-schema refusal       *)
(* ------------------------------------------------------------------ *)

let test_store_user_version () =
  with_temp_dir "sundial-user-ver" (fun dir ->
      let state = Filename.concat dir "state" in
      Unix.mkdir state 0o750;
      (* Missing user_version migrates 0 -> current *)
      (match Deploy.check_and_migrate_store ~state_dir:state with
       | Ok (0, v) ->
         Alcotest.(check int) "migrated to current_store_version"
           Deploy.current_store_version v
       | Ok (a, b) -> Alcotest.failf "expected (0, current), got (%d, %d)" a b
       | Error m -> Alcotest.failf "unexpected migration error: %s" m);
      (* Second call sees matching version *)
      (match Deploy.check_and_migrate_store ~state_dir:state with
       | Ok (v1, v2) ->
         Alcotest.(check int) "stable version" Deploy.current_store_version v1;
         Alcotest.(check int) "no change" Deploy.current_store_version v2
       | Error m -> Alcotest.failf "unexpected error: %s" m);
      (* Newer version is refused both by Deploy and by Daemon.run_daemon *)
      let vpath = Deploy.user_version_path state in
      write_file vpath (Printf.sprintf "%d\n" (Deploy.current_store_version + 5));
      (match Deploy.check_and_migrate_store ~state_dir:state with
       | Ok _ -> Alcotest.fail "newer store user_version must be refused"
       | Error m ->
         Alcotest.(check bool) "mentions newer version" true
           (has_sub m "newer than supported"));
      let jobs_dir = Filename.concat dir "jobs" in
      Unix.mkdir jobs_dir 0o755;
      write_file (Filename.concat jobs_dir "ok.sexp") (job_sexp "ok");
      let cfg : Daemon.config =
        { Daemon.jobs_dir;
          state_dir = state;
          box = "box-ver";
          fire_now = [];
          max_ticks = Some 1;
          central = None;
          token_file = None;
          retention_days = 30;
          log_file = None;
          doas_conf = None;
          daemon_user = Deploy.default_daemon_user;
          require_unprivileged = false }
      in
      let rc = Daemon.run_daemon cfg in
      Alcotest.(check int) "daemon refuses to start on newer user_version" 1 rc;
      (* Corrupt version refused *)
      write_file vpath "not-a-number\n";
      match Deploy.check_and_migrate_store ~state_dir:state with
      | Ok _ -> Alcotest.fail "corrupt user_version must be refused"
      | Error _ -> ())

(* ------------------------------------------------------------------ *)
(* Filesystem layout permission checks                                 *)
(* ------------------------------------------------------------------ *)

let test_layout_permissions () =
  with_temp_dir "sundial-layout" (fun dir ->
      let jobs_dir = Filename.concat dir "jobs" in
      let env_dir = Filename.concat dir "env" in
      let state_dir = Filename.concat dir "state" in
      let spool_dir = Filename.concat state_dir "spool" in
      let token_file = Filename.concat env_dir "token" in
      let doas_conf = Filename.concat dir "doas.conf" in
      Unix.mkdir jobs_dir 0o755;
      Unix.chmod jobs_dir 0o755;
      Unix.mkdir env_dir 0o700;
      Unix.chmod env_dir 0o700;
      Unix.mkdir state_dir 0o750;
      Unix.chmod state_dir 0o750;
      Unix.mkdir spool_dir 0o750;
      Unix.chmod spool_dir 0o750;
      write_file (Filename.concat jobs_dir "a.sexp") (job_sexp "a");
      write_file ~perm:0o640 token_file "secret-box-token\n";
      write_file doas_conf
        "permit nopass _ppcron as root cmd /usr/local/bin/acme-client args -n pricklypear.club\n";
      (match
         Deploy.check_layout ~jobs_dir ~env_dir ~token_file ~state_dir
           ~doas_conf ()
       with
       | Ok () -> ()
       | Error errs ->
         Alcotest.failf "expected valid layout, got: %s"
           (String.concat "; " errs));
      (* World-readable token must fail *)
      Unix.chmod token_file 0o644;
      (match Deploy.check_layout ~token_file () with
       | Ok () -> Alcotest.fail "0644 token file must be refused"
       | Error errs ->
         Alcotest.(check bool) "mentions 0640" true
           (List.exists (fun e -> has_sub e "0640") errs));
      Unix.chmod token_file 0o640;
      (* Too-open env dir must fail *)
      Unix.chmod env_dir 0o755;
      (match Deploy.check_layout ~env_dir () with
       | Ok () -> Alcotest.fail "0755 env dir must be refused"
       | Error errs ->
         Alcotest.(check bool) "mentions 0700" true
           (List.exists (fun e -> has_sub e "0700") errs)))

(* ------------------------------------------------------------------ *)
(* Live SIGUSR1 log reopen test                                        *)
(* ------------------------------------------------------------------ *)

let wait_until ~timeout_s pred =
  let deadline = Unix.gettimeofday () +. timeout_s in
  let rec go () =
    if pred () then true
    else if Unix.gettimeofday () >= deadline then false
    else (
      Unix.sleepf 0.05;
      go ())
  in
  go ()

let test_sigusr1_log_reopen () =
  with_temp_dir "sundial-sigusr1" (fun dir ->
      let jobs_dir = Filename.concat dir "jobs" in
      let state_dir = Filename.concat dir "state" in
      let log_file = Filename.concat dir "pp-cron.log" in
      let rotated = Filename.concat dir "pp-cron.log.0" in
      Unix.mkdir jobs_dir 0o755;
      Unix.mkdir state_dir 0o750;
      write_file (Filename.concat jobs_dir "a.sexp") (job_sexp "a");
      let bin = "./pp_cron.exe" in
      let argv =
        [| bin; "run"; "--jobs"; jobs_dir; "--state"; state_dir;
           "--box"; "box-usr1"; "--log-file"; log_file |]
      in
      let pid = Unix.create_process bin argv Unix.stdin Unix.stdout Unix.stderr in
      Fun.protect
        ~finally:(fun () ->
          (try Unix.kill pid Sys.sigterm with Unix.Unix_error _ -> ());
          let rec reap n =
            match Unix.waitpid [ Unix.WNOHANG ] pid with
            | exception Unix.Unix_error (Unix.ECHILD, _, _) -> ()
            | 0, _ when n > 0 ->
              Unix.sleepf 0.05;
              reap (n - 1)
            | 0, _ ->
              (try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ());
              (try ignore (Unix.waitpid [] pid) with Unix.Unix_error _ -> ())
            | _ -> ()
          in
          reap 60)
        (fun () ->
          let started =
            wait_until ~timeout_s:5.0 (fun () ->
                Sys.file_exists log_file
                && has_sub (read_file log_file) "started box=box-usr1")
          in
          Alcotest.(check bool) "daemon started and wrote initial log" true started;
          (* Simulate newsyslog rotation: rename active log, send SIGUSR1 *)
          Sys.rename log_file rotated;
          Unix.kill pid Sys.sigusr1;
          let reopened =
            wait_until ~timeout_s:5.0 (fun () ->
                Sys.file_exists log_file
                && has_sub (read_file log_file) "reopened log file")
          in
          Alcotest.(check bool) "daemon recreated log on SIGUSR1" true reopened;
          Alcotest.(check bool) "rotated file preserved initial start line" true
            (has_sub (read_file rotated) "started box=box-usr1");
          Unix.kill pid Sys.sigterm;
          let exited =
            wait_until ~timeout_s:5.0 (fun () ->
                match Unix.waitpid [ Unix.WNOHANG ] pid with
                | p, Unix.WEXITED 0 when p = pid -> true
                | _ -> false)
          in
          Alcotest.(check bool) "daemon exited cleanly on SIGTERM" true exited))

(* ------------------------------------------------------------------ *)
(* Shipped deploy artifacts and borg spec pin                          *)
(* ------------------------------------------------------------------ *)

let test_deploy_artifacts_and_spec () =
  let rc = read_file "deploy/rc.d/ppcron" in
  Alcotest.(check bool) "rc.d uses OpenBSD ksh" true (has_sub rc "#!/bin/ksh");
  Alcotest.(check bool) "rc.d uses _ppcron" true (has_sub rc {|daemon_user="_ppcron"|});
  Alcotest.(check bool) "rc.d does not manually set daemon_class=" false
    (has_sub rc "daemon_class=");
  Alcotest.(check bool) "rc.d uses OpenBSD rc.subr" true (has_sub rc ". /etc/rc.d/rc.subr");
  Alcotest.(check bool) "rc.d uses rc_cmd" true (has_sub rc "rc_cmd $1");
  Alcotest.(check bool) "rc.d rc_pre guards install -d" true
    (has_sub rc "install -d -o \"${daemon_user}\" -g \"${daemon_user}\" -m 0750 /var/db/pp-cron /var/db/pp-cron/spool /var/log/pp-cron || return 1");
  Alcotest.(check bool) "rc.d runs pp-cron check" true (has_sub rc "check /etc/pp-cron/jobs");
  Alcotest.(check bool) "rc.d enforces --require-unprivileged" true
    (has_sub rc "--require-unprivileged");

  let newsyslog = read_file "deploy/newsyslog.conf" in
  Alcotest.(check bool) "newsyslog keeps 7 rotations" true (has_sub newsyslog " 7 ");
  Alcotest.(check bool) "newsyslog signals SIGUSR1" true (has_sub newsyslog "SIGUSR1");
  Alcotest.(check bool) "newsyslog uses /var/db/pp-cron/pid" true
    (has_sub newsyslog "/var/db/pp-cron/pid");

  let doas_ex = read_file "deploy/doas.conf.example" in
  (match Deploy.parse_doas_conf ~file:"deploy/doas.conf.example" doas_ex with
   | Error errs ->
     Alcotest.failf "deploy/doas.conf.example failed parse: %s"
       (String.concat "; " errs)
   | Ok rules ->
     let errs =
       Deploy.check_doas_rules ~file:"deploy/doas.conf.example"
         ~daemon_user:Deploy.default_daemon_user rules
     in
     Alcotest.(check (list string)) "example doas.conf passes rule audit" [] errs);

  let login = read_file "deploy/login.conf.example" in
  Alcotest.(check bool) "login.conf defines ppcron class" true (has_sub login "ppcron:\\");

  let svc = read_file "deploy/pp-cron.service" in
  Alcotest.(check bool) "systemd unit runs as _ppcron" true (has_sub svc "User=_ppcron");
  Alcotest.(check bool) "systemd unit runs check pre-start" true
    (has_sub svc "ExecStartPre=/usr/local/bin/pp-cron.exe check /etc/pp-cron/jobs");

  let inst = read_file "deploy/install-openbsd.sh" in
  Alcotest.(check bool) "install script creates /sbin/nologin user" true
    (has_sub inst "/sbin/nologin");
  Alcotest.(check bool) "install script dry-run matches live (no -L ppcron)" false
    (has_sub inst "-L ppcron");
  Alcotest.(check bool) "install script sets 0755/0700/0640" true
    (has_sub inst "0755" && has_sub inst "0700" && has_sub inst "0640");

  let spec = read_file "pp-cron.borg" in
  Alcotest.(check bool) "deployment section is implemented in pp-cron.borg" true
    (has_sub spec
       "(section deployment\n  (doc \"rc.d, unprivileged by default, named-command privilege escalation\")\n  (status implemented)")

let () =
  Random.self_init ();
  Alcotest.run "deployment"
    [ ( "doas",
        [ Alcotest.test_case "named command permitted" `Quick
            test_doas_named_command_ok;
          Alcotest.test_case "refuses wildcard and shells" `Quick
            test_doas_refuses_wildcard_and_shells;
          Alcotest.test_case "refuses unpermitted and denied" `Quick
            test_doas_refuses_unpermitted_and_denied;
          Alcotest.test_case "stray brace, omitted as, nopass, blanket deny" `Quick
            test_doas_stray_brace_and_omitted_as_and_nopass;
          Alcotest.test_case "as-root spec validation" `Quick
            test_as_root_spec_validation ] );
      ( "store",
        [ Alcotest.test_case "user_version migration and newer refusal" `Quick
            test_store_user_version ] );
      ( "layout",
        [ Alcotest.test_case "directory and token permissions" `Quick
            test_layout_permissions ] );
      ( "signals",
        [ Alcotest.test_case "SIGUSR1 reopens log file" `Quick
            test_sigusr1_log_reopen ] );
      ( "artifacts",
        [ Alcotest.test_case "deploy artifacts and spec pin" `Quick
            test_deploy_artifacts_and_spec ] ) ]
