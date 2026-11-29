(* Pure-OCaml PostgreSQL v3 wire client over Eio.Net.
   Supports trust, cleartext, MD5, and SCRAM-SHA-256 (RFC 5802 / 7677). *)

let () = Mirage_crypto_rng_unix.use_default ()

exception Connection_error of string
exception Query_error of string

type conn_params = {
  host : string;
  port : int;
  user : string;
  password : string;
  database : string;
  timeout_s : float;
}

type flow =
  [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t

type t = {
  flow : flow;
  reader : Eio.Buf_read.t;
  mutable closed : bool;
}

let strip_prefix ~prefix s =
  let plen = String.length prefix in
  if String.length s >= plen && String.sub s 0 plen = prefix then
    Some (String.sub s plen (String.length s - plen))
  else None

let split_once sep s =
  match String.index_opt s sep with
  | None -> None
  | Some i ->
    Some
      ( String.sub s 0 i,
        String.sub s (i + 1) (String.length s - i - 1) )

let parse_url ?(timeout_s = 5.0) url =
  let uri = Uri.of_string (String.trim url) in
  match Uri.scheme uri with
  | Some ("postgresql" | "postgres") -> (
    let query_host = Uri.get_query_param uri "host" in
    let host =
      match query_host with
      | Some h when String.trim h <> "" -> String.trim h
      | _ -> (
        match Uri.host uri with
        | Some h when String.trim h <> "" -> String.trim h
        | _ -> "127.0.0.1")
    in
    let port =
      match Uri.get_query_param uri "port" |> Fun.flip Option.bind int_of_string_opt with
      | Some p -> p
      | None -> Option.value (Uri.port uri) ~default:5432
    in
    let user =
      match Uri.user uri with
      | Some u when u <> "" -> Uri.pct_decode u
      | _ -> "postgres"
    in
    let password =
      match Uri.password uri with
      | Some p -> Uri.pct_decode p
      | None -> ""
    in
    let path = Uri.path uri in
    let database =
      if String.length path > 1 && path.[0] = '/' then
        Uri.pct_decode (String.sub path 1 (String.length path - 1))
      else user
    in
    if port < 1 || port > 65535 then
      Error (Printf.sprintf "invalid port in database url: %d" port)
    else Ok { host; port; user; password; database; timeout_s })
  | _ -> Error "database url must use postgresql:// or postgres:// scheme"

let be16_encode n =
  let b = Bytes.create 2 in
  Bytes.set_uint16_be b 0 n;
  Bytes.unsafe_to_string b

let be32_encode n =
  let b = Bytes.create 4 in
  Bytes.set_int32_be b 0 (Int32.of_int n);
  Bytes.unsafe_to_string b

let be32_int32 n =
  let b = Bytes.create 4 in
  Bytes.set_int32_be b 0 n;
  Bytes.unsafe_to_string b

let be32_decode s off =
  Int32.to_int (Bytes.get_int32_be (Bytes.unsafe_of_string s) off)

let be16_decode s off =
  Bytes.get_int16_be (Bytes.unsafe_of_string s) off

let send_frame conn ?tag body =
  let len = String.length body + 4 in
  let buf = Buffer.create (len + 1) in
  (match tag with Some c -> Buffer.add_char buf c | None -> ());
  Buffer.add_string buf (be32_encode len);
  Buffer.add_string buf body;
  Eio.Flow.copy_string (Buffer.contents buf) conn.flow

let read_frame conn =
  let tag_s = Eio.Buf_read.take 1 conn.reader in
  let len_s = Eio.Buf_read.take 4 conn.reader in
  let len = be32_decode len_s 0 in
  if len < 4 || len > 64 * 1024 * 1024 then
    raise (Connection_error (Printf.sprintf "invalid postgres frame length %d" len));
  let body = Eio.Buf_read.take (len - 4) conn.reader in
  (tag_s.[0], body)

let read_cstr s off =
  match String.index_from_opt s off '\000' with
  | None -> (String.sub s off (String.length s - off), String.length s)
  | Some idx -> (String.sub s off (idx - off), idx + 1)

let parse_error_fields body =
  let len = String.length body in
  let rec go off fields =
    if off >= len || body.[off] = '\000' then List.rev fields
    else
      let code = body.[off] in
      let value, next = read_cstr body (off + 1) in
      go next ((code, value) :: fields)
  in
  let fields = go 0 [] in
  let severity = Option.value (List.assoc_opt 'S' fields) ~default:"ERROR" in
  let msg = Option.value (List.assoc_opt 'M' fields) ~default:"postgres error" in
  Printf.sprintf "%s: %s" severity msg

let xor_strings a b =
  let n = String.length a in
  if String.length b <> n then invalid_arg "xor_strings: length mismatch";
  String.init n (fun i -> Char.chr (Char.code a.[i] lxor Char.code b.[i]))

let hmac_sha256 ~key data =
  Digestif.SHA256.(hmac_string ~key data |> to_raw_string)

let sha256_raw s =
  Digestif.SHA256.(digest_string s |> to_raw_string)

let pbkdf2_hmac_sha256 ~password ~salt ~iterations =
  let u1 = hmac_sha256 ~key:password (salt ^ "\000\000\000\001") in
  let acc = Bytes.of_string u1 in
  let prev = ref u1 in
  for _ = 2 to iterations do
    let u = hmac_sha256 ~key:password !prev in
    for j = 0 to Bytes.length acc - 1 do
      Bytes.set acc j
        (Char.chr (Char.code (Bytes.get acc j) lxor Char.code u.[j]))
    done;
    prev := u
  done;
  Bytes.unsafe_to_string acc

let parse_kv_csv s =
  String.split_on_char ',' s
  |> List.filter_map (fun part -> split_once '=' part)

let perform_scram conn ~password =
  if password = "" then
    raise (Connection_error "SCRAM-SHA-256 requires a password");
  let c_nonce = Base64.encode_string (Mirage_crypto_rng.generate 18) in
  let client_first_bare = "n=,r=" ^ c_nonce in
  let client_first = "n,," ^ client_first_bare in
  let init_body =
    "SCRAM-SHA-256\000"
    ^ be32_encode (String.length client_first)
    ^ client_first
  in
  send_frame conn ~tag:'p' init_body;
  let rec next_auth () =
    match read_frame conn with
    | 'E', body -> raise (Connection_error (parse_error_fields body))
    | 'N', _ -> next_auth ()
    | 'R', body ->
      if String.length body < 4 then
        raise (Connection_error "truncated SCRAM auth frame");
      let code = be32_decode body 0 in
      (code, String.sub body 4 (String.length body - 4))
    | tag, _ ->
      raise (Connection_error (Printf.sprintf "unexpected postgres frame %C during SCRAM" tag))
  in
  match next_auth () with
  | 11, server_first -> (
    let attrs = parse_kv_csv server_first in
    let s_nonce =
      match List.assoc_opt "r" attrs with
      | Some v -> v
      | None -> raise (Connection_error "SCRAM server-first missing r=")
    in
    if strip_prefix ~prefix:c_nonce s_nonce = None then
      raise (Connection_error "SCRAM server nonce does not extend client nonce");
    let salt =
      match List.assoc_opt "s" attrs with
      | Some b64 -> (
        match Base64.decode b64 with
        | Ok raw -> raw
        | Error _ -> raise (Connection_error "SCRAM invalid base64 salt"))
      | None -> raise (Connection_error "SCRAM server-first missing s=")
    in
    let iterations =
      match List.assoc_opt "i" attrs |> Fun.flip Option.bind int_of_string_opt with
      | Some i when i >= 1 && i <= 1_000_000 -> i
      | _ -> raise (Connection_error "SCRAM server-first invalid i=")
    in
    let salted_password = pbkdf2_hmac_sha256 ~password ~salt ~iterations in
    let client_key = hmac_sha256 ~key:salted_password "Client Key" in
    let stored_key = sha256_raw client_key in
    let channel_binding = "c=biws" in
    let client_final_no_proof = channel_binding ^ ",r=" ^ s_nonce in
    let auth_message =
      client_first_bare ^ "," ^ server_first ^ "," ^ client_final_no_proof
    in
    let client_signature = hmac_sha256 ~key:stored_key auth_message in
    let client_proof = Base64.encode_string (xor_strings client_key client_signature) in
    let client_final = client_final_no_proof ^ ",p=" ^ client_proof in
    send_frame conn ~tag:'p' client_final;
    match next_auth () with
    | 12, server_final -> (
      let final_attrs = parse_kv_csv server_final in
      match List.assoc_opt "e" final_attrs with
      | Some err -> raise (Connection_error ("SCRAM failed: " ^ err))
      | None -> (
        let verifier =
          match List.assoc_opt "v" final_attrs with
          | Some b64 -> (
            match Base64.decode b64 with
            | Ok raw -> raw
            | Error _ -> raise (Connection_error "SCRAM invalid base64 verifier"))
          | None -> raise (Connection_error "SCRAM server-final missing v=")
        in
        let server_key = hmac_sha256 ~key:salted_password "Server Key" in
        let expected = hmac_sha256 ~key:server_key auth_message in
        if not (Eqaf.equal verifier expected) then
          raise (Connection_error "SCRAM server signature mismatch");
        match next_auth () with
        | 0, _ -> ()
        | code, _ ->
          raise (Connection_error (Printf.sprintf "unexpected auth code %d after SCRAM" code))))
    | code, _ ->
      raise (Connection_error (Printf.sprintf "expected SCRAM-final (12), got %d" code)))
  | code, _ ->
    raise (Connection_error (Printf.sprintf "expected SCRAM-continue (11), got %d" code))

let read_mechanisms body =
  let len = String.length body in
  let rec go off acc =
    if off >= len then List.rev acc
    else
      let m, next = read_cstr body off in
      if m = "" then List.rev acc else go next (m :: acc)
  in
  go 0 []

let wait_ready_after_auth conn =
  let rec go () =
    match read_frame conn with
    | 'Z', _ -> ()
    | ('S' | 'K' | 'N'), _ -> go ()
    | 'E', body -> raise (Connection_error (parse_error_fields body))
    | tag, _ ->
      raise (Connection_error (Printf.sprintf "unexpected startup frame %C" tag))
  in
  go ()

let authenticate conn params =
  let rec go () =
    match read_frame conn with
    | 'R', body -> (
      if String.length body < 4 then
        raise (Connection_error "truncated auth frame");
      let code = be32_decode body 0 in
      let rest = String.sub body 4 (String.length body - 4) in
      match code with
      | 0 -> wait_ready_after_auth conn
      | 3 ->
        send_frame conn ~tag:'p' (params.password ^ "\000");
        go ()
      | 5 ->
        if String.length rest < 4 then
          raise (Connection_error "truncated MD5 salt");
        let salt = String.sub rest 0 4 in
        let inner = Digestif.MD5.(digest_string (params.password ^ params.user) |> to_hex) in
        let outer = Digestif.MD5.(digest_string (inner ^ salt) |> to_hex) in
        send_frame conn ~tag:'p' ("md5" ^ outer ^ "\000");
        go ()
      | 10 ->
        let mechs = read_mechanisms rest in
        if not (List.mem "SCRAM-SHA-256" mechs) then
          raise (Connection_error "server does not offer SCRAM-SHA-256");
        perform_scram conn ~password:params.password;
        wait_ready_after_auth conn
      | other ->
        raise (Connection_error (Printf.sprintf "unsupported postgres auth code %d" other)))
    | 'E', body -> raise (Connection_error (parse_error_fields body))
    | ('S' | 'N'), _ -> go ()
    | tag, _ ->
      raise (Connection_error (Printf.sprintf "unexpected auth frame %C" tag))
  in
  go ()

let open_socket ~sw ~net params =
  if String.length params.host > 0 && params.host.[0] = '/' then
    let sock_path = Printf.sprintf "%s/.s.PGSQL.%d" params.host params.port in
    (Eio.Net.connect ~sw net (`Unix sock_path) :> flow)
  else
    let service = string_of_int params.port in
    match Eio.Net.getaddrinfo_stream net params.host ~service with
    | [] -> raise (Connection_error ("cannot resolve postgres host: " ^ params.host))
    | addr :: _ ->
      let flow = (Eio.Net.connect ~sw net addr :> flow) in
      (match Eio_unix.Resource.fd_opt flow with
       | Some fd ->
         Eio_unix.Fd.use_exn "pg_wire_nodelay" fd (fun ufd ->
           try Unix.setsockopt ufd Unix.TCP_NODELAY true with _ -> ())
       | None -> ());
      flow

let connect ~env ~sw params =
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let raw_connect () =
    let flow = open_socket ~sw ~net params in
    let reader = Eio.Buf_read.of_flow ~max_size:(32 * 1024 * 1024) flow in
    let conn = { flow; reader; closed = false } in
    (try
       let ms = max 1000 (int_of_float (params.timeout_s *. 1000.0)) in
       let opts =
         Printf.sprintf
           "-c statement_timeout=%d -c idle_in_transaction_session_timeout=%d"
           ms ms
       in
       let startup = Buffer.create 128 in
       Buffer.add_string startup (be32_encode 196608);
       Buffer.add_string startup "user\000";
       Buffer.add_string startup params.user;
       Buffer.add_char startup '\000';
       Buffer.add_string startup "database\000";
       Buffer.add_string startup params.database;
       Buffer.add_char startup '\000';
       Buffer.add_string startup "options\000";
       Buffer.add_string startup opts;
       Buffer.add_char startup '\000';
       Buffer.add_char startup '\000';
       send_frame conn (Buffer.contents startup);
       authenticate conn params;
       conn
     with exn ->
       conn.closed <- true;
       (try Eio.Flow.close flow with _ -> ());
       raise exn)
  in
  try
    Eio.Time.with_timeout_exn clock params.timeout_s raw_connect
  with
  | Connection_error _ as e -> raise e
  | Eio.Time.Timeout -> raise (Connection_error "postgres connection timed out")
  | exn -> raise (Connection_error (Printexc.to_string exn))

let close conn =
  if not conn.closed then begin
    conn.closed <- true;
    (try send_frame conn ~tag:'X' "" with _ -> ());
    try Eio.Flow.close conn.flow with _ -> ()
  end

let parse_row_count tag =
  let clean =
    match String.index_opt tag '\000' with
    | Some i -> String.sub tag 0 i
    | None -> tag
  in
  let parts = String.split_on_char ' ' (String.trim clean) in
  match List.rev parts with
  | last :: _ -> Option.value (int_of_string_opt last) ~default:0
  | [] -> 0

let decode_data_row body =
  let ncols = be16_decode body 0 in
  let rec go i off acc =
    if i >= ncols then List.rev acc
    else
      let flen = be32_decode body off in
      let off = off + 4 in
      if flen = -1 then go (i + 1) off (None :: acc)
      else
        let s = String.sub body off flen in
        go (i + 1) (off + flen) (Some s :: acc)
  in
  go 0 2 []

let drain_until_ready conn =
  let rows = ref [] in
  let affected = ref 0 in
  let err = ref None in
  let rec go () =
    match read_frame conn with
    | 'Z', _ -> ()
    | 'D', body ->
      rows := decode_data_row body :: !rows;
      go ()
    | 'C', body ->
      affected := parse_row_count body;
      go ()
    | 'E', body ->
      if !err = None then err := Some (parse_error_fields body);
      go ()
    | ('1' | '2' | '3' | 'T' | 't' | 'n' | 'S' | 'N' | 'I'), _ -> go ()
    | _ -> go ()
  in
  go ();
  match !err with
  | Some msg -> raise (Query_error msg)
  | None -> (List.rev !rows, !affected)

let simple_exec conn sql =
  if conn.closed then raise (Connection_error "connection closed");
  send_frame conn ~tag:'Q' (sql ^ "\000");
  ignore (drain_until_ready conn)

let query conn sql (params : string option list) =
  if conn.closed then raise (Connection_error "connection closed");
  let buf = Buffer.create 256 in
  let add_msg tag body =
    Buffer.add_char buf tag;
    Buffer.add_string buf (be32_encode (String.length body + 4));
    Buffer.add_string buf body
  in
  (* Parse (unnamed) *)
  add_msg 'P' ("\000" ^ sql ^ "\000" ^ be16_encode 0);
  (* Bind (unnamed -> unnamed) *)
  let bind = Buffer.create 128 in
  Buffer.add_string bind "\000\000";
  Buffer.add_string bind (be16_encode 0);
  Buffer.add_string bind (be16_encode (List.length params));
  List.iter
    (function
      | None -> Buffer.add_string bind (be32_int32 (-1l))
      | Some v ->
        Buffer.add_string bind (be32_encode (String.length v));
        Buffer.add_string bind v)
    params;
  Buffer.add_string bind (be16_encode 0);
  add_msg 'B' (Buffer.contents bind);
  (* Describe portal *)
  add_msg 'D' "P\000";
  (* Execute unlimited *)
  add_msg 'E' ("\000" ^ be32_int32 0l);
  (* Sync *)
  add_msg 'S' "";
  Eio.Flow.copy_string (Buffer.contents buf) conn.flow;
  drain_until_ready conn

let with_tx conn f =
  simple_exec conn "BEGIN";
  match f conn with
  | res ->
    simple_exec conn "COMMIT";
    res
  | exception exn ->
    (try simple_exec conn "ROLLBACK" with _ -> ());
    raise exn

type pool = {
  env : Eio_unix.Stdenv.base;
  sw : Eio.Switch.t;
  params : conn_params;
  size : int;
  mutable free : t list;
  mutable created : int;
  mutex : Eio.Mutex.t;
  cond : Eio.Condition.t;
}

let create_pool ~env ~sw ?(size = 8) params =
  {
    env;
    sw;
    params;
    size = max 1 size;
    free = [];
    created = 0;
    mutex = Eio.Mutex.create ();
    cond = Eio.Condition.create ();
  }

let take_conn pool =
  let rec go () =
    Eio.Mutex.lock pool.mutex;
    match pool.free with
    | c :: rest ->
      pool.free <- rest;
      Eio.Mutex.unlock pool.mutex;
      (c, true)
    | [] ->
      if pool.created < pool.size then begin
        pool.created <- pool.created + 1;
        Eio.Mutex.unlock pool.mutex;
        match connect ~env:pool.env ~sw:pool.sw pool.params with
        | c -> (c, false)
        | exception exn ->
          Eio.Mutex.lock pool.mutex;
          pool.created <- pool.created - 1;
          Eio.Condition.broadcast pool.cond;
          Eio.Mutex.unlock pool.mutex;
          raise exn
      end else begin
        match Eio.Condition.await pool.cond pool.mutex with
        | () ->
          Eio.Mutex.unlock pool.mutex;
          go ()
        | exception exn ->
          Eio.Mutex.unlock pool.mutex;
          raise exn
      end
  in
  go ()

let release_conn pool c ~healthy =
  if not healthy then close c;
  Eio.Mutex.lock pool.mutex;
  if healthy && not c.closed then
    pool.free <- c :: pool.free
  else
    pool.created <- max 0 (pool.created - 1);
  Eio.Condition.broadcast pool.cond;
  Eio.Mutex.unlock pool.mutex

let with_conn pool f =
  let run_with conn =
    let healthy = ref true in
    Fun.protect
      ~finally:(fun () -> release_conn pool conn ~healthy:!healthy)
      (fun () ->
        try f conn
        with
        | Query_error _ as e -> raise e
        | exn ->
          healthy := false;
          raise exn)
  in
  let conn, was_cached = take_conn pool in
  try run_with conn
  with
  | Query_error _ | Connection_error _ as e when not was_cached -> raise e
  | exn when was_cached -> (
    match exn with
    | Query_error _ -> raise exn
    | _ ->
      let fresh, _ = take_conn pool in
      try run_with fresh
      with
      | (Connection_error _ | Query_error _) as e -> raise e
      | ex2 -> raise (Connection_error (Printexc.to_string ex2)))
  | exn -> raise (Connection_error (Printexc.to_string exn))
