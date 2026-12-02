(* pp-cron serve: environment configuration and bearer authentication.

   Parity with observability/config.py. The service env file is literal
   KEY=VALUE (never shell-evaluated), the box token file carries SHA-256
   digests of box tokens and never the tokens, and authentication compares
   digests in constant time across every configured entry. *)

let max_box_length = 200

type principal = Admin | Box of string

type t = {
  database_url : string;
  token : string;                (* shared admin bearer; unconfined *)
  bind_host : string;
  bind_port : int;
  db_timeout_seconds : int;
  run_retention_days : int;
  heartbeat_retention_days : int;
  box_token_hashes : (string * string) list;  (* box, sha256 hex *)
  public_factory_out : string option;
  public_factory_cache_seconds : int;
}

type env = (string * string) list

(* SHA-256 of a token in the only form the config and auth compare: lowercase
   hex. Tokens themselves are never stored in the box token file. *)
let sha256_hex value = Digestif.SHA256.(to_hex (digest_string value))

let is_space c =
  c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\011' || c = '\012'

(* str.split() semantics: runs of ASCII whitespace, no empty fields. *)
let split_whitespace s =
  let fields = ref [] and buf = Buffer.create 16 in
  String.iter
    (fun c ->
      if is_space c then begin
        if Buffer.length buf > 0 then begin
          fields := Buffer.contents buf :: !fields;
          Buffer.clear buf
        end
      end else Buffer.add_char buf c)
    s;
  if Buffer.length buf > 0 then fields := Buffer.contents buf :: !fields;
  List.rev !fields

(* str.splitlines() line breaks: \n, \r\n and a lone \r. *)
let lines s =
  let n = String.length s in
  let out = ref [] and start = ref 0 and i = ref 0 in
  while !i < n do
    if s.[!i] = '\n' then begin
      out := String.sub s !start (!i - !start) :: !out;
      incr i;
      start := !i
    end else if s.[!i] = '\r' then begin
      out := String.sub s !start (!i - !start) :: !out;
      if !i + 1 < n && s.[!i + 1] = '\n' then i := !i + 2 else incr i;
      start := !i
    end else incr i
  done;
  out := String.sub s !start (n - !start) :: !out;
  List.rev !out

let read_text path =
  try Ok (In_channel.with_open_bin path In_channel.input_all)
  with Sys_error msg -> Error msg

let env_of_array entries =
  Array.to_list entries
  |> List.map (fun entry ->
         match String.index_opt entry '=' with
         | None -> (entry, "")
         | Some i ->
           ( String.sub entry 0 i,
             String.sub entry (i + 1) (String.length entry - i - 1) ))

(* Later bindings win, matching dict(os.environ) followed by file overrides. *)
let lookup env name =
  List.fold_left
    (fun found (key, value) -> if String.equal key name then Some value else found)
    None env

let lookup_default env name default =
  match lookup env name with Some value -> value | None -> default

(* A Python repr for the one user-facing occurrence: duplicate box names. *)
let py_repr s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '\'';
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string b "\\\\"
      | '\'' -> Buffer.add_string b "\\'"
      | '\n' -> Buffer.add_string b "\\n"
      | '\r' -> Buffer.add_string b "\\r"
      | '\t' -> Buffer.add_string b "\\t"
      | c when Char.code c < 32 || Char.code c = 127 ->
        Buffer.add_string b (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '\'';
  Buffer.contents b

(* key.replace("_", "a").isalnum(): ASCII letters, digits and underscore. *)
let is_key key =
  key <> ""
  && String.for_all
       (fun c ->
         (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')
         || (c >= '0' && c <= '9') || c = '_')
       key

(* Literal KEY=VALUE lines, optional "export " prefix, comments and blank
   lines skipped. Values are bytes after the first '=': no expansion, no
   unquoting. The result is [environ] with the file's keys appended, so a
   later key wins. *)
let read_env_file ?environ path =
  match read_text path with
  | Error msg -> Error msg
  | Ok src ->
    let base =
      match environ with
      | Some env -> env
      | None -> env_of_array (Unix.environment ())
    in
    let rec go number acc = function
      | [] -> Ok (base @ List.rev acc)
      | raw :: rest ->
        let line = String.trim raw in
        if line = "" || line.[0] = '#' then go (number + 1) acc rest
        else (
          match String.index_opt line '=' with
          | None ->
            Error (Printf.sprintf "%s:%d: expected KEY=VALUE" path number)
          | Some i ->
            let key = String.trim (String.sub line 0 i) in
            let key =
              if String.length key > 7 && String.sub key 0 7 = "export " then
                String.trim (String.sub key 7 (String.length key - 7))
              else key
            in
            let value =
              String.trim (String.sub line (i + 1) (String.length line - i - 1))
            in
            if not (is_key key) then
              Error (Printf.sprintf "%s:%d: expected KEY=VALUE" path number)
            else go (number + 1) ((key, value) :: acc) rest)
    in
    go 1 [] (lines src)

let is_sha256_hex s =
  String.length s = 64
  && String.for_all
       (fun c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f'))
       s

(* "BOX SHA256HEX" lines; comments and blank lines skipped. Every line is
   checked in file order, and any bad line refuses the whole file. *)
let read_box_tokens_file path =
  match read_text path with
  | Error msg -> Error msg
  | Ok src ->
    let entries = ref [] in
    let boxes = Hashtbl.create 8 and hashes = Hashtbl.create 8 in
    let empty_digest = lazy (sha256_hex "") in
    let rec go number = function
      | [] ->
        if !entries = [] then Error (Printf.sprintf "%s: no box tokens" path)
        else Ok (List.rev !entries)
      | raw :: rest ->
        let line = String.trim raw in
        if line = "" || line.[0] = '#' then go (number + 1) rest
        else (
          match split_whitespace line with
          | [ box; digest0 ] ->
            let digest = String.lowercase_ascii digest0 in
            if String.length box > max_box_length then
              Error
                (Printf.sprintf "%s:%d: box name longer than %d characters"
                   path number max_box_length)
            else if not (is_sha256_hex digest) then
              Error
                (Printf.sprintf
                   "%s:%d: expected a 64-character sha256 hex digest" path
                   number)
            else if String.equal digest (Lazy.force empty_digest) then
              Error (Printf.sprintf "%s:%d: hash of an empty token" path number)
            else if Hashtbl.mem boxes box then
              Error
                (Printf.sprintf "%s:%d: duplicate box %s" path number
                   (py_repr box))
            else if Hashtbl.mem hashes digest then
              Error
                (Printf.sprintf "%s:%d: duplicate token hash" path number)
            else begin
              Hashtbl.add boxes box ();
              Hashtbl.add hashes digest ();
              entries := (box, digest) :: !entries;
              go (number + 1) rest
            end
          | _ ->
            Error (Printf.sprintf "%s:%d: expected BOX SHA256HEX" path number))
    in
    go 1 (lines src)

(* int(value) for the values config.py accepts in practice: optional sign and
   ASCII decimal digits, surrounding whitespace ignored. Saturating in Int64
   keeps every oversized value a range error, as Python's unbounded int is. *)
let parse_decimal s =
  let s = String.trim s in
  let n = String.length s in
  if n = 0 then None
  else
    let sign, start =
      match s.[0] with
      | '+' -> (1L, 1)
      | '-' -> (-1L, 1)
      | _ -> (1L, 0)
    in
    if start = n then None
    else
      let rec go i acc =
        if i = n then Some (Int64.mul sign acc)
        else
          let c = s.[i] in
          if c < '0' || c > '9' then None
          else
            let acc = Int64.add (Int64.mul acc 10L) (Int64.of_int (Char.code c - 48)) in
            go (i + 1) (if Int64.compare acc 1_000_000_000_000_000L > 0 then 1_000_000_000_000_000L else acc)
      in
      go start 0L

let integer env name default minimum maximum =
  match lookup env name with
  | None -> Ok default
  | Some value -> (
    match parse_decimal value with
    | None -> Error (Printf.sprintf "%s must be an integer" name)
    | Some parsed ->
      if
        Int64.compare parsed (Int64.of_int minimum) < 0
        || Int64.compare parsed (Int64.of_int maximum) > 0
      then
        Error
          (Printf.sprintf "%s must be between %d and %d" name minimum maximum)
      else Ok (Int64.to_int parsed))

let from_env ?environ () =
  let env =
    match environ with
    | Some env -> env
    | None -> env_of_array (Unix.environment ())
  in
  let database_url = lookup_default env "OBSERVABILITY_DATABASE_URL" "" in
  if database_url = "" then Error "OBSERVABILITY_DATABASE_URL is required"
  else
    let token = lookup_default env "OBSERVABILITY_TOKEN" "" in
    let tokens_file = lookup_default env "OBSERVABILITY_BOX_TOKENS_FILE" "" in
    match if tokens_file = "" then Ok [] else read_box_tokens_file tokens_file with
    | Error msg -> Error msg
    | Ok box_token_hashes ->
      if token = "" && box_token_hashes = [] then
        Error "OBSERVABILITY_TOKEN or OBSERVABILITY_BOX_TOKENS_FILE is required"
      else
        let admin_digest = if token = "" then None else Some (sha256_hex token) in
        let collision =
          match admin_digest with
          | None -> false
          | Some digest ->
            List.exists (fun (_, box_digest) -> Eqaf.equal digest box_digest)
              box_token_hashes
        in
        if collision then Error "OBSERVABILITY_TOKEN must not also be a box token"
        else
          let host = lookup_default env "OBSERVABILITY_BIND_HOST" "127.0.0.1" in
          if host = "" then Error "OBSERVABILITY_BIND_HOST must not be empty"
          else
            match integer env "OBSERVABILITY_BIND_PORT" 8787 1 65535 with
            | Error msg -> Error msg
            | Ok bind_port -> (
              match integer env "OBSERVABILITY_DB_TIMEOUT_SECONDS" 5 1 300 with
              | Error msg -> Error msg
              | Ok db_timeout_seconds -> (
                match integer env "OBSERVABILITY_RUN_RETENTION_DAYS" 90 1 3650 with
                | Error msg -> Error msg
                | Ok run_retention_days -> (
                  match
                    integer env "OBSERVABILITY_HEARTBEAT_RETENTION_DAYS" 14 1 3650
                  with
                  | Error msg -> Error msg
                  | Ok heartbeat_retention_days -> (
                    match
                      integer env "OBSERVABILITY_PUBLIC_FACTORY_CACHE_SECONDS" 15 0 3600
                    with
                    | Error msg -> Error msg
                    | Ok public_factory_cache_seconds ->
                      let public_factory_out =
                        let raw =
                          String.trim
                            (lookup_default env "OBSERVABILITY_PUBLIC_FACTORY_OUT" "")
                        in
                        if raw = "" then None else Some raw
                      in
                      Ok
                        { database_url;
                          token;
                          bind_host = host;
                          bind_port;
                          db_timeout_seconds;
                          run_retention_days;
                          heartbeat_retention_days;
                          box_token_hashes;
                          public_factory_out;
                          public_factory_cache_seconds }))))

(* The admin token, when set, wins as it is unconfined in config.py. Every box
   entry is compared even after a match, and an empty bearer is refused before
   any hashing (sha256 "" is never a valid box digest). *)
let authenticate config bearer =
  if bearer = "" then None
  else begin
    let digest = sha256_hex bearer in
    let is_admin =
      config.token <> "" && Eqaf.equal digest (sha256_hex config.token)
    in
    let box =
      List.fold_left
        (fun found (name, box_digest) ->
          let matches = Eqaf.equal digest box_digest in
          match found with
          | Some _ -> found
          | None -> if matches then Some name else None)
        None config.box_token_hashes
    in
    if is_admin then Some Admin else Option.map (fun name -> Box name) box
  end
