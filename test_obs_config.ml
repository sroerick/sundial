(* Tests for Obs_config: env-file literalness, every box-token rejection,
   the from_env laws, and constant-time principal resolution.

   Fixture tokens and digests are obviously fake; no real credential,
   env file or /etc/wyo-observability content appears here. *)

let contains hay needle =
  let nl = String.length needle and hl = String.length hay in
  let rec go i =
    i + nl <= hl && (String.sub hay i nl = needle || go (i + 1))
  in
  nl = 0 || go 0

let failf fmt = Printf.ksprintf (fun msg -> Alcotest.fail msg) fmt

let with_temp contents f =
  let path = Filename.temp_file "obs-config-test" ".txt" in
  let oc = open_out_bin path in
  output_string oc contents;
  close_out oc;
  Fun.protect
    ~finally:(fun () -> try Sys.remove path with Sys_error _ -> ())
    (fun () -> f path)

let expect_error name needle = function
  | Ok _ -> failf "%s: expected an error containing %S" name needle
  | Error msg ->
    Alcotest.(check bool)
      (Printf.sprintf "%s (%s)" name msg)
      true (contains msg needle)

let last_assoc key env =
  List.fold_left
    (fun found (k, v) -> if String.equal k key then Some v else found)
    None env

let fake_admin_token = "fake-admin-token-not-real"
let fake_box_token_one = "fake-box-token-one-not-real"
let fake_box_token_two = "fake-box-token-two-not-real"

(* Obvious filler digests: 64 lowercase hex characters, never a real hash. *)
let fake_digest = String.make 64 'a'
let other_fake_digest = String.make 64 'b'

let database_url = "postgres://localhost/fake_db"

(* ------------------------------------------------------------------ *)
(* env file                                                            *)
(* ------------------------------------------------------------------ *)

let env_literal = fun () ->
  let contents =
    "# service configuration; not real\n\
     export EXPORTED=one\n\
     PLAIN=two\n\
     \  SPACED_KEY  =  spaced value  \n\
     QUOTED=\"two words\"\n\
     SINGLE='literal'\n\
     LITERAL=$HOME/$(id)/`date`\n\
     EMPTY=\n"
  in
  with_temp contents (fun path ->
      match Obs_config.read_env_file ~environ:[] path with
      | Error msg -> failf "unexpected error: %s" msg
      | Ok env ->
        Alcotest.(check (option string))
          "export prefix" (Some "one") (last_assoc "EXPORTED" env);
        Alcotest.(check (option string))
          "plain value" (Some "two") (last_assoc "PLAIN" env);
        Alcotest.(check (option string))
          "key and value trimmed" (Some "spaced value")
          (last_assoc "SPACED_KEY" env);
        Alcotest.(check (option string))
          "double quotes stay literal" (Some "\"two words\"")
          (last_assoc "QUOTED" env);
        Alcotest.(check (option string))
          "single quotes stay literal" (Some "'literal'")
          (last_assoc "SINGLE" env);
        Alcotest.(check (option string))
          "no shell expansion" (Some "$HOME/$(id)/`date`")
          (last_assoc "LITERAL" env);
        Alcotest.(check (option string))
          "empty value" (Some "") (last_assoc "EMPTY" env))

let env_override = fun () ->
  with_temp "DUP=file\nHELLO=world\n" (fun path ->
      match
        Obs_config.read_env_file
          ~environ:[ ("DUP", "base"); ("KEEP", "yes") ] path
      with
      | Error msg -> failf "unexpected error: %s" msg
      | Ok env ->
        Alcotest.(check (option string))
          "file overrides base" (Some "file") (last_assoc "DUP" env);
        Alcotest.(check (option string))
          "base keys kept" (Some "yes") (last_assoc "KEEP" env);
        Alcotest.(check (option string))
          "file-only key" (Some "world") (last_assoc "HELLO" env))

let env_malformed = fun () ->
  with_temp "NOEQUALS\n" (fun path ->
      expect_error "missing equals" "expected KEY=VALUE"
        (Obs_config.read_env_file ~environ:[] path));
  with_temp "=value\n" (fun path ->
      expect_error "empty key" "expected KEY=VALUE"
        (Obs_config.read_env_file ~environ:[] path));
  with_temp "BAD KEY=1\n" (fun path ->
      expect_error "space in key" "expected KEY=VALUE"
        (Obs_config.read_env_file ~environ:[] path));
  with_temp "# comment\nBAD\n" (fun path ->
      expect_error "bad line reports its number" ":2: expected KEY=VALUE"
        (Obs_config.read_env_file ~environ:[] path))

let env_tests = [
  ("literal values", `Quick, env_literal);
  ("overrides base environment", `Quick, env_override);
  ("malformed lines", `Quick, env_malformed);
]

(* ------------------------------------------------------------------ *)
(* box token file                                                      *)
(* ------------------------------------------------------------------ *)

let box_tokens_accept = fun () ->
  let contents =
    Printf.sprintf "# hashes only, never tokens\n\nchereb %s\nGREGOR %s\n"
      (String.uppercase_ascii other_fake_digest) fake_digest
  in
  with_temp contents (fun path ->
      match Obs_config.read_box_tokens_file path with
      | Error msg -> failf "unexpected error: %s" msg
      | Ok entries ->
        Alcotest.(check (list (pair string string)))
          "entries in file order, digest lowercased"
          [ ("chereb", other_fake_digest); ("GREGOR", fake_digest) ]
          entries)

let box_tokens_reject = fun () ->
  with_temp "" (fun path ->
      expect_error "empty file" "no box tokens"
        (Obs_config.read_box_tokens_file path));
  with_temp "# only a comment\n\n" (fun path ->
      expect_error "comment-only file" "no box tokens"
        (Obs_config.read_box_tokens_file path));
  with_temp "chereb\n" (fun path ->
      expect_error "one field" "expected BOX SHA256HEX"
        (Obs_config.read_box_tokens_file path));
  with_temp (Printf.sprintf "chereb %s extra\n" fake_digest) (fun path ->
      expect_error "three fields" "expected BOX SHA256HEX"
        (Obs_config.read_box_tokens_file path));
  with_temp
    (Printf.sprintf "%s %s\n" (String.make 201 'x') fake_digest)
    (fun path ->
       expect_error "box name over 200" "box name longer than 200 characters"
         (Obs_config.read_box_tokens_file path));
  with_temp (Printf.sprintf "%s %s\n" (String.make 200 'x') fake_digest)
    (fun path ->
       match Obs_config.read_box_tokens_file path with
       | Ok _ -> ()
       | Error msg -> failf "200-character box name refused: %s" msg);
  with_temp (Printf.sprintf "chereb %s\n" (String.make 63 'a')) (fun path ->
      expect_error "short digest" "64-character sha256 hex digest"
        (Obs_config.read_box_tokens_file path));
  with_temp (Printf.sprintf "chereb %s\n" (String.make 64 'z')) (fun path ->
      expect_error "non-hex digest" "64-character sha256 hex digest"
        (Obs_config.read_box_tokens_file path));
  with_temp (Printf.sprintf "chereb %s\n" (String.make 65 'a')) (fun path ->
      expect_error "over-long digest" "64-character sha256 hex digest"
        (Obs_config.read_box_tokens_file path));
  with_temp
    (Printf.sprintf "chereb %s\n" (Obs_config.sha256_hex ""))
    (fun path ->
       expect_error "digest of an empty token" "hash of an empty token"
         (Obs_config.read_box_tokens_file path));
  with_temp
    (Printf.sprintf "chereb %s\nchereb %s\n" fake_digest other_fake_digest)
    (fun path ->
       expect_error "duplicate box" "duplicate box 'chereb'"
         (Obs_config.read_box_tokens_file path));
  with_temp
    (Printf.sprintf "chereb %s\ngregor %s\n" fake_digest fake_digest)
    (fun path ->
       expect_error "duplicate digest" "duplicate token hash"
         (Obs_config.read_box_tokens_file path))

let box_token_tests = [
  ("accept", `Quick, box_tokens_accept);
  ("reject", `Quick, box_tokens_reject);
]

(* ------------------------------------------------------------------ *)
(* from_env                                                            *)
(* ------------------------------------------------------------------ *)

let env_with ?token ?tokens_file ?(extra = []) () =
  [ ("OBSERVABILITY_DATABASE_URL", database_url) ]
  @ (match token with
     | Some value -> [ ("OBSERVABILITY_TOKEN", value) ]
     | None -> [])
  @ (match tokens_file with
     | Some value -> [ ("OBSERVABILITY_BOX_TOKENS_FILE", value) ]
     | None -> [])
  @ extra

let from_env_defaults = fun () ->
  match Obs_config.from_env ~environ:(env_with ~token:fake_admin_token ()) () with
  | Error msg -> failf "unexpected error: %s" msg
  | Ok config ->
    Alcotest.(check string) "bind host" "127.0.0.1" config.Obs_config.bind_host;
    Alcotest.(check int) "bind port" 8787 config.Obs_config.bind_port;
    Alcotest.(check int)
      "db timeout" 5 config.Obs_config.db_timeout_seconds;
    Alcotest.(check int)
      "run retention" 90 config.Obs_config.run_retention_days;
    Alcotest.(check int)
      "heartbeat retention" 14 config.Obs_config.heartbeat_retention_days;
    Alcotest.(check (option string))
      "no public factory out" None config.Obs_config.public_factory_out;
    Alcotest.(check int)
      "public factory cache" 15 config.Obs_config.public_factory_cache_seconds;
    Alcotest.(check (list (pair string string)))
      "no box tokens" [] config.Obs_config.box_token_hashes

let from_env_unknown_keys_ignored = fun () ->
  let extra =
    [ ("OBSERVABILITY_UNKNOWN", "ignored");
      ("OBSERVABILITY_BIND_PORT_EXTRA", "9");
      ("TZ", "UTC");
      ("HOME", "/nonexistent") ]
  in
  match
    Obs_config.from_env
      ~environ:(env_with ~token:fake_admin_token ~extra ()) ()
  with
  | Error msg -> failf "unexpected error: %s" msg
  | Ok config ->
    Alcotest.(check int) "port unchanged" 8787 config.Obs_config.bind_port;
    Alcotest.(check string)
      "host unchanged" "127.0.0.1" config.Obs_config.bind_host

let from_env_missing_database = fun () ->
  expect_error "missing database url" "OBSERVABILITY_DATABASE_URL is required"
    (Obs_config.from_env
       ~environ:[ ("OBSERVABILITY_TOKEN", fake_admin_token) ] ())

let from_env_missing_credentials = fun () ->
  expect_error "neither token nor file"
    "OBSERVABILITY_TOKEN or OBSERVABILITY_BOX_TOKENS_FILE is required"
    (Obs_config.from_env
       ~environ:[ ("OBSERVABILITY_DATABASE_URL", database_url) ] ())

let from_env_empty_host = fun () ->
  expect_error "empty bind host" "OBSERVABILITY_BIND_HOST must not be empty"
    (Obs_config.from_env
       ~environ:(env_with ~token:fake_admin_token
                   ~extra:[ ("OBSERVABILITY_BIND_HOST", "") ] ())
       ())

let from_env_integers = fun () ->
  let with_extra key value =
    Obs_config.from_env
      ~environ:(env_with ~token:fake_admin_token ~extra:[ (key, value) ] ())
      ()
  in
  expect_error "port not an integer"
    "OBSERVABILITY_BIND_PORT must be an integer"
    (with_extra "OBSERVABILITY_BIND_PORT" "http");
  expect_error "port zero" "OBSERVABILITY_BIND_PORT must be between 1 and 65535"
    (with_extra "OBSERVABILITY_BIND_PORT" "0");
  expect_error "port too large"
    "OBSERVABILITY_BIND_PORT must be between 1 and 65535"
    (with_extra "OBSERVABILITY_BIND_PORT" "65536");
  expect_error "timeout too large"
    "OBSERVABILITY_DB_TIMEOUT_SECONDS must be between 1 and 300"
    (with_extra "OBSERVABILITY_DB_TIMEOUT_SECONDS" "301");
  expect_error "run retention zero"
    "OBSERVABILITY_RUN_RETENTION_DAYS must be between 1 and 3650"
    (with_extra "OBSERVABILITY_RUN_RETENTION_DAYS" "0");
  match
    with_extra "OBSERVABILITY_HEARTBEAT_RETENTION_DAYS" "7"
  with
  | Error msg -> failf "heartbeat retention: %s" msg
  | Ok config ->
    Alcotest.(check int)
      "heartbeat retention" 7 config.Obs_config.heartbeat_retention_days

let from_env_retention = fun () ->
  let environ =
    env_with ~token:fake_admin_token
      ~extra:[ ("OBSERVABILITY_RUN_RETENTION_DAYS", "30");
               ("OBSERVABILITY_HEARTBEAT_RETENTION_DAYS", "7");
               ("OBSERVABILITY_PUBLIC_FACTORY_OUT", "/var/www/htdocs/wyo.town/data/factory-live.json");
               ("OBSERVABILITY_PUBLIC_FACTORY_CACHE_SECONDS", "30") ]
      ()
  in
  match Obs_config.from_env ~environ () with
  | Error msg -> failf "unexpected error: %s" msg
  | Ok config ->
    Alcotest.(check int)
      "run retention" 30 config.Obs_config.run_retention_days;
    Alcotest.(check int)
      "heartbeat retention" 7 config.Obs_config.heartbeat_retention_days;
    Alcotest.(check (option string))
      "public factory out"
      (Some "/var/www/htdocs/wyo.town/data/factory-live.json")
      config.Obs_config.public_factory_out;
    Alcotest.(check int)
      "public factory cache" 30 config.Obs_config.public_factory_cache_seconds

let from_env_box_only = fun () ->
  with_temp (Printf.sprintf "chereb %s\n" fake_digest) (fun path ->
      match
        Obs_config.from_env
          ~environ:(env_with ~tokens_file:path ()) ()
      with
      | Error msg -> failf "unexpected error: %s" msg
      | Ok config ->
        Alcotest.(check string)
          "admin token empty" "" config.Obs_config.token;
        Alcotest.(check (list (pair string string)))
          "box hash loaded" [ ("chereb", fake_digest) ]
          config.Obs_config.box_token_hashes)

let from_env_digest_collision = fun () ->
  with_temp
    (Printf.sprintf "chereb %s\n" (Obs_config.sha256_hex fake_box_token_one))
    (fun path ->
       expect_error "admin token doubling as a box token"
         "OBSERVABILITY_TOKEN must not also be a box token"
         (Obs_config.from_env
            ~environ:(env_with ~token:fake_box_token_one ~tokens_file:path ())
            ()))

let from_env_tests = [
  ("defaults", `Quick, from_env_defaults);
  ("unknown keys ignored", `Quick, from_env_unknown_keys_ignored);
  ("missing database url", `Quick, from_env_missing_database);
  ("missing credentials", `Quick, from_env_missing_credentials);
  ("empty bind host", `Quick, from_env_empty_host);
  ("integer bounds", `Quick, from_env_integers);
  ("retention values", `Quick, from_env_retention);
  ("box tokens only", `Quick, from_env_box_only);
  ("admin/box digest collision", `Quick, from_env_digest_collision);
]

(* ------------------------------------------------------------------ *)
(* authentication                                                      *)
(* ------------------------------------------------------------------ *)

let with_config f =
  let contents =
    Printf.sprintf "chereb %s\ngregor %s\n"
      (Obs_config.sha256_hex fake_box_token_one)
      (Obs_config.sha256_hex fake_box_token_two)
  in
  with_temp contents (fun path ->
      match
        Obs_config.from_env
          ~environ:(env_with ~token:fake_admin_token ~tokens_file:path ())
          ()
      with
      | Error msg -> failf "config: %s" msg
      | Ok config -> f config)

let expect_principal name expected actual =
  let same =
    match (expected, actual) with
    | Obs_config.Admin, Some Obs_config.Admin -> true
    | Obs_config.Box want, Some (Obs_config.Box got) -> String.equal want got
    | _ -> false
  in
  Alcotest.(check bool) name true same

let auth_principals = fun () ->
  with_config (fun config ->
      expect_principal "admin token" Obs_config.Admin
        (Obs_config.authenticate config fake_admin_token);
      expect_principal "first box token" (Obs_config.Box "chereb")
        (Obs_config.authenticate config fake_box_token_one);
      expect_principal "later box token" (Obs_config.Box "gregor")
        (Obs_config.authenticate config fake_box_token_two);
      Alcotest.(check bool)
        "wrong bearer" true
        (Obs_config.authenticate config "not-a-configured-token" = None);
      Alcotest.(check bool)
        "empty bearer" true
        (Obs_config.authenticate config "" = None))

let auth_box_only = fun () ->
  with_temp
    (Printf.sprintf "chereb %s\n" (Obs_config.sha256_hex fake_box_token_one))
    (fun path ->
       match Obs_config.from_env ~environ:(env_with ~tokens_file:path ()) () with
       | Error msg -> failf "config: %s" msg
       | Ok config ->
         Alcotest.(check bool)
           "empty bearer with no admin token" true
           (Obs_config.authenticate config "" = None);
         expect_principal "box token" (Obs_config.Box "chereb")
           (Obs_config.authenticate config fake_box_token_one);
         Alcotest.(check bool)
           "unknown bearer" true
           (Obs_config.authenticate config fake_box_token_two = None))

let auth_tests = [
  ("admin and box principals", `Quick, auth_principals);
  ("box-only config", `Quick, auth_box_only);
]

let () =
  Alcotest.run "obs_config"
    [ ("env file", env_tests);
      ("box tokens", box_token_tests);
      ("from_env", from_env_tests);
      ("auth", auth_tests) ]
