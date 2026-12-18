(* Non-console OAuth method executors + command methods, mirroring
   opencode (read as plain text only):
   - packages/core/src/plugin/provider/{github-copilot,xai,gitlab,
     chatgpt,openai,google-ai-plan,poe,snowflake-cortex,litellm,
     digitalocean}.ts authorize/callback/refresh/revoke
   - packages/core/src/oauth/{loopback,redirect,page,dpop}.ts
   - packages/core/src/integration.ts oauth/command attempt lifecycle
     (10 minute attempt lifetime, settle -> credential create,
     command: spawn argv, stderr is the pending message, stdout
     trimmed is the key credential)
   - packages/core/src/wellknown/plugin.ts command registration
   Transport, clock, sleep, storage and credential persistence are
   injected; the loopback listener and command spawn are real.
   No login happens until a caller drives connect/status/complete. *)

(* --- injected environment --- *)

type http_request = {
  meth : string;
  url : string;
  headers : (string * string) list;
  body : string;
}

type http_response = {
  status : int;
  headers : (string * string) list;
  body : string;
}

type env = {
  transport : http_request -> (http_response, string) result;
  user_agent : string;
  now_ms : unit -> int;
  sleep_ms : int -> unit;
  getenv : string -> string option;
  (* Persist a settled credential (Integration settle). *)
  save :
    integration_id:string ->
    label:string option ->
    Credential.value ->
    (unit, string) result;
  (* Plugin storage (chatgpt host id / expired clients, google
     reconsent flag). *)
  storage_get : string -> Json.t option;
  storage_set : string -> Json.t -> unit;
  (* Active stored credential, for chatgpt reconnect detection. *)
  active_credential : string -> Credential.value option;
  (* Command argv for a command method, from the integration list. *)
  command_of : integration_id:string -> method_id:string -> string list option;
  (* Configured LiteLLM baseURL (settings), if any. *)
  litellm_base_url : string option;
}

let attempt_lifetime_ms = 10 * 60 * 1000
let polling_safety_margin_ms = 3000

let ( let* ) = Result.bind

(* --- small helpers --- *)

let trim = String.trim

let starts_with ~prefix s =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let ends_with ~suffix s =
  String.length s >= String.length suffix
  && String.sub s (String.length s - String.length suffix)
       (String.length suffix)
     = suffix

let strip_trailing_slashes s =
  let n = ref (String.length s) in
  while !n > 0 && s.[!n - 1] = '/' do
    decr n
  done;
  String.sub s 0 !n

let contains ~needle haystack =
  let ln = String.length needle and lh = String.length haystack in
  let rec go i = i + ln <= lh && (String.sub haystack i ln = needle || go (i + 1)) in
  ln = 0 || go 0

(* URLSearchParams encoding: application/x-www-form-urlencoded. *)
let url_encode s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '*' | '-' | '.' | '_' ->
          Buffer.add_char buf c
      | ' ' -> Buffer.add_char buf '+'
      | c -> Printf.bprintf buf "%%%02X" (Char.code c))
    s;
  Buffer.contents buf

let url_decode s =
  let buf = Buffer.create (String.length s) in
  let hex c =
    match c with
    | '0' .. '9' -> Char.code c - Char.code '0'
    | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
    | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
    | _ -> -1
  in
  let rec loop i =
    if i < String.length s then
      match s.[i] with
      | '+' ->
          Buffer.add_char buf ' ';
          loop (i + 1)
      | '%' when i + 2 < String.length s && hex s.[i + 1] >= 0 && hex s.[i + 2] >= 0 ->
          Buffer.add_char buf (Char.chr ((hex s.[i + 1] * 16) + hex s.[i + 2]));
          loop (i + 3)
      | c ->
          Buffer.add_char buf c;
          loop (i + 1)
  in
  loop 0;
  Buffer.contents buf

let form_encode fields =
  fields
  |> List.map (fun (k, v) -> url_encode k ^ "=" ^ url_encode v)
  |> String.concat "&"

let query_params url =
  let query =
    match String.index_opt url '?' with
    | Some i ->
        let rest = String.sub url (i + 1) (String.length url - i - 1) in
        (match String.index_opt rest '#' with
         | Some j -> String.sub rest 0 j
         | None -> rest)
    | None -> (
        (* Implicit-flow fragments carry the token (digitalocean). *)
        match String.index_opt url '#' with
        | Some i -> String.sub url (i + 1) (String.length url - i - 1)
        | None -> "")
  in
  if query = "" then []
  else
    query |> String.split_on_char '&'
    |> List.filter_map (fun pair ->
           match String.index_opt pair '=' with
           | Some i ->
               Some
                 ( url_decode (String.sub pair 0 i),
                   url_decode
                     (String.sub pair (i + 1) (String.length pair - i - 1)) )
           | None -> Some (url_decode pair, ""))

let param params key = List.assoc_opt key params

let origin_of url =
  match String.index_opt url '/' with
  | _ -> (
      let scheme_end =
        if starts_with ~prefix:"https://" url then 8
        else if starts_with ~prefix:"http://" url then 7
        else 0
      in
      if scheme_end = 0 then None
      else
        let rest = String.sub url scheme_end (String.length url - scheme_end) in
        let host =
          match String.index_opt rest '/' with
          | Some i -> String.sub rest 0 i
          | None -> rest
        in
        if host = "" then None
        else Some (String.sub url 0 scheme_end ^ host))

let host_of url =
  match origin_of url with
  | None -> None
  | Some origin ->
      let scheme_end = if starts_with ~prefix:"https://" origin then 8 else 7 in
      Some (String.sub origin scheme_end (String.length origin - scheme_end))

(* --- JSON field access --- *)

let json_of_body body =
  match Json.parse body with Ok json -> Some json | Error _ -> None

let jstring json key = Option.bind (Json.find key json) Json.as_string
let jint json key = Option.bind (Json.find key json) Json.as_int

let jfloat json key =
  match Json.find key json with
  | Some value -> Json.as_float value
  | None -> None

let header response name =
  List.find_map
    (fun (key, value) ->
      if String.lowercase_ascii key = String.lowercase_ascii name then
        Some value
      else None)
    response.headers

(* --- base64url decode (JWT claims) --- *)

let base64url_decode s =
  let value c =
    match c with
    | 'A' .. 'Z' -> Char.code c - Char.code 'A'
    | 'a' .. 'z' -> Char.code c - Char.code 'a' + 26
    | '0' .. '9' -> Char.code c - Char.code '0' + 52
    | '-' | '+' -> 62
    | '_' | '/' -> 63
    | _ -> -1
  in
  let buf = Buffer.create (String.length s * 3 / 4) in
  let acc = ref 0 and bits = ref 0 in
  String.iter
    (fun c ->
      let v = value c in
      if v >= 0 then begin
        acc := ((!acc lsl 6) lor v) land 0xffffff;
        bits := !bits + 6;
        if !bits >= 8 then begin
          bits := !bits - 8;
          Buffer.add_char buf (Char.chr ((!acc lsr !bits) land 0xff))
        end
      end)
    s;
  Buffer.contents buf

let jwt_claims token =
  match String.split_on_char '.' token with
  | _ :: payload :: _ -> json_of_body (base64url_decode payload)
  | _ -> None

let base64_encode s =
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let buf = Buffer.create ((String.length s + 2) / 3 * 4) in
  let n = String.length s in
  let rec loop i =
    if i < n then begin
      let a = Char.code s.[i] in
      let b = if i + 1 < n then Char.code s.[i + 1] else 0 in
      let c = if i + 2 < n then Char.code s.[i + 2] else 0 in
      Buffer.add_char buf alphabet.[a lsr 2];
      Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      Buffer.add_char buf
        (if i + 1 < n then alphabet.[((b land 15) lsl 2) lor (c lsr 6)]
         else '=');
      Buffer.add_char buf (if i + 2 < n then alphabet.[c land 63] else '=');
      loop (i + 3)
    end
  in
  loop 0;
  Buffer.contents buf

(* --- callback pages (oauth/page.ts, lib/oauth_page.ml) --- *)

let page_success provider = Oauth_page.success ?provider ()

let page_error provider detail = Oauth_page.error ?provider detail

let page_cancelled provider = Oauth_page.cancelled ?provider ()

(* digitalocean bootstrap: moves the implicit-flow fragment into a
   POST to tokenPath (oauth/page.ts bootstrap). *)
let page_bootstrap ~token_path ~provider =
  Oauth_page.bootstrap ~token_path ~provider ()

(* --- loopback listener (oauth/loopback.ts) --- *)

type loopback = {
  sock : Unix.file_descr;
  port : int;
  mutable closed : bool;
}

let listen_loopback ~host ~port ~in_use =
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.set_close_on_exec sock;
  Unix.setsockopt sock Unix.SO_REUSEADDR true;
  let addr =
    if host = "localhost" || host = "127.0.0.1" then Unix.inet_addr_loopback
    else Unix.inet_addr_of_string host
  in
  match Unix.bind sock (Unix.ADDR_INET (addr, port)) with
  | exception Unix.Unix_error (Unix.EADDRINUSE, _, _) ->
      Unix.close sock;
      Error
        (match in_use with
         | Some message -> message port
         | None -> Printf.sprintf "Address already in use: %d" port)
  | exception Unix.Unix_error (error, _, _) ->
      Unix.close sock;
      Error (Unix.error_message error)
  | () ->
      Unix.listen sock 8;
      Unix.set_nonblock sock;
      let actual =
        match Unix.getsockname sock with
        | Unix.ADDR_INET (_, actual) -> actual
        | _ -> port
      in
      Ok { sock; port = actual; closed = false }

let close_loopback server =
  if not server.closed then begin
    server.closed <- true;
    try Unix.close server.sock with _ -> ()
  end

type callback_request = {
  meth : string;
  path : string;
  params : (string * string) list;
  body : string;
  respond : int -> string -> string -> unit;
}

(* One non-blocking accept+read; None when nothing is waiting. The
   handler answers through [respond status content_type body]; a
   held-open response (codeFlow) is just a delayed respond call. *)
let poll_loopback server =
  match Unix.select [ server.sock ] [] [] 0.0 with
  | [], _, _ -> None
  | _ -> (
      match Unix.accept ~cloexec:true server.sock with
      | exception _ -> None
      | client, _ ->
          let buf = Buffer.create 4096 in
          let chunk = Bytes.create 4096 in
          let deadline = Unix.gettimeofday () +. 2.0 in
          let rec read_more () =
            let text = Buffer.contents buf in
            let header_end =
              let rec find i =
                if i + 3 < String.length text
                   && String.sub text i 4 = "\r\n\r\n"
                then Some (i + 4)
                else if i < String.length text then find (i + 1)
                else None
              in
              find 0
            in
            let complete =
              match header_end with
              | None -> false
              | Some offset ->
                  let headers = String.sub text 0 offset in
                  let length =
                    headers |> String.split_on_char '\n'
                    |> List.find_map (fun line ->
                           let line = trim line in
                           if
                             String.length line > 15
                             && String.lowercase_ascii
                                  (String.sub line 0 15)
                                = "content-length:"
                           then
                             int_of_string_opt
                               (trim
                                  (String.sub line 15
                                     (String.length line - 15)))
                           else None)
                    |> Option.value ~default:0
                  in
                  String.length text - offset >= length
            in
            if complete || Unix.gettimeofday () > deadline then text
            else
              match Unix.select [ client ] [] [] 0.5 with
              | [], _, _ -> Buffer.contents buf
              | _ -> (
                  match Unix.read client chunk 0 (Bytes.length chunk) with
                  | 0 -> Buffer.contents buf
                  | n ->
                      Buffer.add_subbytes buf chunk 0 n;
                      read_more ()
                  | exception _ -> Buffer.contents buf)
          in
          let raw = read_more () in
          let lines = String.split_on_char '\n' raw in
          let request_line = match lines with [] -> "" | line :: _ -> trim line in
          let meth, target =
            match String.split_on_char ' ' request_line with
            | meth :: target :: _ -> (meth, target)
            | _ -> ("GET", "/")
          in
          let path =
            match String.index_opt target '?' with
            | Some i -> String.sub target 0 i
            | None -> target
          in
          let body =
            let rec find i =
              if i + 3 < String.length raw && String.sub raw i 4 = "\r\n\r\n"
              then String.sub raw (i + 4) (String.length raw - i - 4)
              else if i < String.length raw then find (i + 1)
              else ""
            in
            find 0
          in
          let responded = ref false in
          Some
            {
              meth;
              path;
              params = query_params target;
              body;
              respond =
                (fun status content_type text ->
                  if not !responded then begin
                    responded := true;
                    let reason =
                      match status with
                      | 200 -> "OK"
                      | 400 -> "Bad Request"
                      | 404 -> "Not Found"
                      | 409 -> "Conflict"
                      | _ -> "Status"
                    in
                    let response =
                      Printf.sprintf
                        "HTTP/1.1 %d %s\r\nContent-Type: %s\r\nContent-Length: \
                         %d\r\nConnection: close\r\n\r\n%s"
                        status reason content_type (String.length text) text
                    in
                    (try
                       ignore
                         (Unix.write client (Bytes.of_string response) 0
                            (String.length response))
                     with _ -> ());
                    try Unix.close client with _ -> ()
                  end);
            })

(* --- attempt lifecycle (integration.ts) --- *)

type outcome =
  | Settled of string option * Credential.value (* label, value *)
  | Failed of string

type pending = {
  integration_id : string;
  method_id : string;
  label : string option;
  expires_ms : int;
  mutable outcome : outcome option;
  mutable settled : bool;
  mutable completing : bool;
  (* One poll step; returns Some outcome when settled. *)
  poll : unit -> outcome option;
  (* Paste-redirect submit (oauth/redirect.ts); Error rejects only
     this paste, Ok settles through poll. *)
  submit : (string -> (unit, string) result) option;
  cancel : unit -> unit;
}

type command_pending = {
  command_integration_id : string;
  command_label : string option;
  command_expires_ms : int;
  mutable command_outcome : outcome option;
  mutable command_message : string;
  command_poll : unit -> unit;
  command_cancel : unit -> unit;
}

type executor = {
  oauth_connect :
    integration_id:string ->
    method_id:string ->
    answer:Auth_login.answer option ->
    label:string option ->
    (Auth_login.attempt, string) result;
  oauth_status :
    integration_id:string ->
    attempt_id:string ->
    (Auth_login.attempt_status, string) result;
  oauth_complete :
    integration_id:string ->
    attempt_id:string ->
    code:string ->
    (unit, string) result;
  oauth_cancel : integration_id:string -> attempt_id:string -> unit;
  command_connect :
    integration_id:string ->
    method_id:string ->
    (Auth_login.command_attempt, string) result;
  command_status :
    integration_id:string ->
    attempt_id:string ->
    (Auth_login.command_status, string) result;
  command_cancel : integration_id:string -> attempt_id:string -> unit;
}

let answer_string answer key =
  match answer with
  | Some fields -> (
      match List.assoc_opt key fields with
      | Some (Json.String value) -> Some value
      | _ -> None)
  | None -> None

let oauth_credential ~method_id ~refresh ~access ~expires ~metadata =
  Credential.OAuth { method_id; refresh; access; expires; metadata }

let metadata_of fields = match fields with [] -> None | _ -> Some fields

(* oauth/redirect.ts pasted: state must match; a provider error in a
   valid redirect settles the sign-in, other failures reject only
   the paste. *)
let pasted ~state text =
  let text = trim text in
  if not (contains ~needle:"://" text) then
    Error "Paste the full URL from the browser's address bar"
  else
    (* oauth/redirect.ts reads searchParams only: fragment params
       (implicit flow) do not count for a pasted redirect. *)
    let params =
      let text =
        match String.index_opt text '#' with
        | Some i -> String.sub text 0 i
        | None -> text
      in
      query_params text
    in
    if param params "state" <> Some state then
      Error "This URL belongs to a different sign-in"
    else
      match
        (match param params "error_description" with
         | Some error when error <> "" -> Some error
         | _ -> (
             match param params "error" with
             | Some error when error <> "" -> Some error
             | _ -> None))
      with
      | Some error -> Ok (`Provider_error (params, error))
      | None -> (
          match param params "code" with
          | Some code when code <> "" -> Ok (`Code (params, code))
          | _ -> Error "The URL does not contain an authorization code")

(* --- subprocess helpers (openssl for DPoP / RS256 verify) --- *)

let run_capture argv stdin_text =
  let stdin_read, stdin_write = Unix.pipe ~cloexec:true () in
  let stdout_read, stdout_write = Unix.pipe ~cloexec:true () in
  match Unix.fork () with
  | 0 ->
      Unix.dup2 stdin_read Unix.stdin;
      Unix.dup2 stdout_write Unix.stdout;
      let devnull = Unix.openfile "/dev/null" [ Unix.O_CLOEXEC; Unix.O_WRONLY ] 0 in
      Unix.dup2 devnull Unix.stderr;
      List.iter Unix.close
        [ stdin_read; stdin_write; stdout_read; stdout_write; devnull ];
      (try Unix.execvp (List.hd argv) (Array.of_list argv) with _ -> ());
      exit 127
  | pid ->
      Unix.close stdin_read;
      Unix.close stdout_write;
      let writer =
        Thread.create
          (fun () ->
            (try
               let rec loop pos =
                 if pos < String.length stdin_text then
                   loop
                     (pos
                     + Unix.write_substring stdin_write stdin_text pos
                         (String.length stdin_text - pos))
               in
               loop 0
             with Unix.Unix_error _ -> ());
            try Unix.close stdin_write with Unix.Unix_error _ -> ())
          ()
      in
      let buf = Buffer.create 4096 in
      let chunk = Bytes.create 4096 in
      let rec read_all () =
        match Unix.read stdout_read chunk 0 (Bytes.length chunk) with
        | 0 -> ()
        | n ->
            Buffer.add_subbytes buf chunk 0 n;
            read_all ()
        | exception _ -> ()
      in
      read_all ();
      Thread.join writer;
      Unix.close stdout_read;
      let _, status = Unix.waitpid [] pid in
      (status, Buffer.contents buf)

let with_temp_file contents f =
  let path = Filename.temp_file "opencode-oauth-" ".pem" in
  Unix.chmod path 0o600;
  let oc = open_out_bin path in
  output_string oc contents;
  close_out oc;
  let result = try f path with exn -> Error (Printexc.to_string exn) in
  (try Sys.remove path with _ -> ());
  result

(* DPoP device key as JWK (oauth/dpop.ts Key), via openssl. *)
type dpop_key = { x : string; y : string; d : string }

let dpop_key_of_json json =
  match (jstring json "x", jstring json "y", jstring json "d") with
  | Some x, Some y, Some d -> Some { x; y; d }
  | _ -> None

let dpop_key_to_json key =
  Json.Object
    [
      ("kty", Json.String "EC");
      ("crv", Json.String "P-256");
      ("x", Json.String key.x);
      ("y", Json.String key.y);
      ("d", Json.String key.d);
    ]

(* SEC1 ECPrivateKey DER for P-256 from JWK coordinates. *)
let der_length n =
  if n < 128 then String.make 1 (Char.chr n)
  else if n < 256 then String.of_seq (List.to_seq [ '\x81'; Char.chr n ])
  else
    String.of_seq
      (List.to_seq [ '\x82'; Char.chr (n / 256); Char.chr (n mod 256) ])

let der_tlv tag body =
  String.make 1 (Char.chr tag) ^ der_length (String.length body) ^ body

let pad32 bytes =
  let bytes =
    if String.length bytes > 32 then
      String.sub bytes (String.length bytes - 32) 32
    else bytes
  in
  String.make (32 - String.length bytes) '\000' ^ bytes

let ec_private_der key =
  let d = pad32 (base64url_decode key.d) in
  let point =
    "\x04" ^ pad32 (base64url_decode key.x) ^ pad32 (base64url_decode key.y)
  in
  let body =
    der_tlv 0x02 "\x01"
    ^ der_tlv 0x04 d
    ^ der_tlv 0xa0 (der_tlv 0x06 "\x2a\x86\x48\xce\x3d\x03\x01\x07")
    ^ der_tlv 0xa1 (der_tlv 0x03 ("\x00" ^ point))
  in
  der_tlv 0x30 body

let pem_of_der label der =
  let encoded = base64_encode der in
  let buf = Buffer.create (String.length encoded + 64) in
  Buffer.add_string buf ("-----BEGIN " ^ label ^ "-----\n");
  let rec lines i =
    if i < String.length encoded then begin
      let take = min 64 (String.length encoded - i) in
      Buffer.add_substring buf encoded i take;
      Buffer.add_char buf '\n';
      lines (i + take)
    end
  in
  lines 0;
  Buffer.add_string buf ("-----END " ^ label ^ "-----\n");
  Buffer.contents buf

let dpop_generate () =
  match
    run_capture
      [ "openssl"; "ecparam"; "-genkey"; "-name"; "prime256v1"; "-noout" ]
      ""
  with
  | Unix.WEXITED 0, pem -> (
      (* Parse the SEC1 DER back into coordinates. *)
      let der =
        pem |> String.split_on_char '\n'
        |> List.filter (fun line ->
               line <> "" && not (starts_with ~prefix:"-----" line))
        |> String.concat "" |> base64url_decode
      in
      (* private key OCTET STRING then [1] BIT STRING point *)
      let find_octet () =
        let rec scan i =
          if i + 34 <= String.length der && der.[i] = '\x04' && der.[i + 1] = '\x20'
          then Some (String.sub der (i + 2) 32)
          else if i < String.length der then scan (i + 1)
          else None
        in
        scan 0
      in
      let point =
        (* [1] BIT STRING: 03 42 00 04 <65-byte point> *)
        let rec scan i =
          if
            i + 68 <= String.length der
            && der.[i] = '\x03' && der.[i + 1] = '\x42'
            && der.[i + 2] = '\x00' && der.[i + 3] = '\x04'
          then Some (String.sub der (i + 3) 65)
          else if i < String.length der then scan (i + 1)
          else None
        in
        scan 0
      in
      match (find_octet (), point) with
      | Some d, Some point ->
          Ok
            {
              d = Mcp_remote.base64url d;
              x = Mcp_remote.base64url (String.sub point 1 32);
              y = Mcp_remote.base64url (String.sub point 33 32);
            }
      | _ -> Error "Couldn't create a device key")
  | _ -> Error "Couldn't create a device key"

let der_to_raw_signature der =
  (* SEQUENCE of two INTEGERs -> r || s, 32 bytes each. *)
  let read_int i =
    if i + 1 >= String.length der then None
    else
      let length = Char.code der.[i + 1] in
      if i + 2 + length > String.length der then None
      else Some (String.sub der (i + 2) length, i + 2 + length)
  in
  if String.length der < 2 || der.[0] <> '\x30' then None
  else
    let offset = if Char.code der.[1] >= 128 then 3 else 2 in
    match read_int offset with
    | Some (r, next) -> (
        match read_int next with
        | Some (s, _) -> Some (pad32 r ^ pad32 s)
        | None -> None)
    | None -> None

let dpop_proof ~key ~url ~jti ~iat ~nonce =
  let jwk =
    Json.Object
      [
        ("kty", Json.String "EC");
        ("crv", Json.String "P-256");
        ("x", Json.String key.x);
        ("y", Json.String key.y);
      ]
  in
  let header =
    Json.Object
      [ ("typ", Json.String "dpop+jwt"); ("alg", Json.String "ES256"); ("jwk", jwk) ]
  in
  let htu =
    match origin_of url with
    | Some origin ->
        let path =
          String.sub url (String.length origin)
            (String.length url - String.length origin)
        in
        let path =
          match String.index_opt path '?' with
          | Some i -> String.sub path 0 i
          | None -> path
        in
        origin ^ path
    | None -> url
  in
  let claims =
    Json.Object
      ([
         ("jti", Json.String jti);
         ("htm", Json.String "POST");
         ("htu", Json.String htu);
         ("iat", Json.Number (string_of_int iat));
       ]
      @ match nonce with
        | Some nonce -> [ ("nonce", Json.String nonce) ]
        | None -> [])
  in
  let signing =
    Mcp_remote.base64url (Json.to_string header)
    ^ "."
    ^ Mcp_remote.base64url (Json.to_string claims)
  in
  let pem = pem_of_der "EC PRIVATE KEY" (ec_private_der key) in
  with_temp_file pem (fun path ->
      match
        run_capture
          [ "openssl"; "dgst"; "-sha256"; "-sign"; path; "-binary" ]
          signing
      with
      | Unix.WEXITED 0, der -> (
          match der_to_raw_signature der with
          | Some raw -> Ok (signing ^ "." ^ Mcp_remote.base64url raw)
          | None -> Error "Couldn't sign the device proof")
      | _ -> Error "Couldn't sign the device proof")

(* RS256 verify against a JWKS document (chatgpt verifyIDToken). *)
let rsa_public_pem ~n ~e =
  let integer bytes =
    let bytes =
      let rec strip i =
        if i < String.length bytes - 1 && bytes.[i] = '\x00' then strip (i + 1)
        else String.sub bytes i (String.length bytes - i)
      in
      strip 0
    in
    let bytes =
      if bytes <> "" && Char.code bytes.[0] >= 128 then "\x00" ^ bytes
      else bytes
    in
    der_tlv 0x02 bytes
  in
  let rsa = der_tlv 0x30 (integer n ^ integer e) in
  let algorithm =
    der_tlv 0x30 (der_tlv 0x06 "\x2a\x86\x48\x86\xf7\x0d\x01\x01\x01" ^ der_tlv 0x05 "")
  in
  pem_of_der "PUBLIC KEY" (der_tlv 0x30 (algorithm ^ der_tlv 0x03 ("\x00" ^ rsa)))

let verify_rs256 ~jwks ~token =
  match String.split_on_char '.' token with
  | [ header; payload; signature ] -> (
      let header_json = json_of_body (base64url_decode header) in
      let alg = Option.bind header_json (fun json -> jstring json "alg") in
      if alg <> Some "RS256" then Error "alg"
      else
      let kid = Option.bind header_json (fun json -> jstring json "kid") in
      let keys =
        match Json.find "keys" jwks with
        | Some (Json.Array keys) -> keys
        | _ -> []
      in
      let key =
        List.find_opt
          (fun key ->
            (match jstring key "kty" with
             | None | Some "RSA" -> true
             | Some _ -> false)
            && (match jstring key "use" with
                | None | Some "sig" -> true
                | Some _ -> false)
            && (match jstring key "alg" with
                | None | Some "RS256" -> true
                | Some _ -> false)
            &&
            match kid with
            | None -> List.length keys = 1
            | Some kid -> jstring key "kid" = Some kid)
          keys
      in
      match key with
      | Some key -> (
          match (jstring key "n", jstring key "e") with
          | Some n, Some e ->
              let pem =
                rsa_public_pem ~n:(base64url_decode n) ~e:(base64url_decode e)
              in
              with_temp_file pem (fun pub_path ->
                  with_temp_file (base64url_decode signature) (fun sig_path ->
                      match
                        run_capture
                          [
                            "openssl"; "dgst"; "-sha256"; "-verify"; pub_path;
                            "-signature"; sig_path;
                          ]
                          (header ^ "." ^ payload)
                      with
                      | Unix.WEXITED 0, _ -> Ok ()
                      | _ -> Error "signature"))
          | _ -> Error "key")
      | None -> Error "key")
  | _ -> Error "token"

(* --- shared request shapes --- *)

let form_headers env =
  [
    ("Content-Type", "application/x-www-form-urlencoded");
    ("Accept", "application/json");
    ("User-Agent", env.user_agent);
  ]

let json_headers env =
  [ ("Content-Type", "application/json"); ("User-Agent", env.user_agent) ]

let post_form env ~url ~headers fields =
  env.transport { meth = "POST"; url; headers; body = form_encode fields }

let post_json env ~url ~headers json =
  env.transport { meth = "POST"; url; headers; body = Json.to_string json }

let get env ~url ~headers =
  env.transport { meth = "GET"; url; headers; body = "" }

let oauth_error_fields body =
  match json_of_body body with
  | Some json ->
      ( jstring json "error",
        match jstring json "error_description" with
        | Some detail when detail <> "" -> Some detail
        | _ -> (
            match jstring json "error" with
            | Some error when error <> "" -> Some error
            | _ -> jstring json "detail") )
  | None -> (None, None)

type authorization = {
  url : string;
  instructions : string;
  notice : string option;
  paste : bool;
  expires_at : int option;
  poll : unit -> outcome option;
  submit : (string -> (unit, string) result) option;
  cancel : unit -> unit;
}

let authorization ?notice ?(paste = false) ?expires_at ~url ~instructions
    ~poll ?submit ?(cancel = fun () -> ()) () =
  { url; instructions; notice; paste; expires_at; poll; submit; cancel }

(* --- github-copilot device (github-copilot.ts) --- *)

let copilot_authorize env answer =
  let enterprise = answer_string answer "deploymentType" = Some "enterprise" in
  let enterprise_url = answer_string answer "enterpriseUrl" in
  if enterprise && (enterprise_url = None || enterprise_url = Some "") then
    Error "Enterprise URL is required"
  else
    let domain =
      if enterprise then
        Provider_plugins.Copilot.normalize_domain
          (Option.value enterprise_url ~default:"")
      else "github.com"
    in
    let headers =
      [
        ("Accept", "application/json");
        ("Content-Type", "application/json");
        ("User-Agent", env.user_agent);
      ]
    in
    match
      post_json env
        ~url:(Provider_plugins.Copilot.device_url domain)
        ~headers
        (Json.Object
           [
             ("client_id", Json.String Provider_plugins.Copilot.client_id);
             ("scope", Json.String "read:user");
           ])
    with
    | Error _ as error -> error
    | Ok response when response.status < 200 || response.status >= 300 ->
        Error (Printf.sprintf "Request failed: %d" response.status)
    | Ok response -> (
        match json_of_body response.body with
        | Some json -> (
            match
              ( jstring json "verification_uri",
                jstring json "user_code",
                jstring json "device_code" )
            with
            | Some verification_uri, Some user_code, Some device_code ->
                let interval =
                  ref
                    (match jfloat json "interval" with
                     | Some seconds -> max (int_of_float (seconds *. 1000.)) 1
                     | None -> 5000)
                in
                let first_poll = ref true in
                let poll () =
                  (* github-copilot.ts polls immediately; only
                     pending/slow_down waits interval+3s. *)
                  if !first_poll then first_poll := false
                  else env.sleep_ms (!interval + polling_safety_margin_ms);
                  match
                    post_json env
                      ~url:(Provider_plugins.Copilot.token_url domain)
                      ~headers
                      (Json.Object
                         [
                           ( "client_id",
                             Json.String Provider_plugins.Copilot.client_id );
                           ("device_code", Json.String device_code);
                           ( "grant_type",
                             Json.String
                               "urn:ietf:params:oauth:grant-type:device_code"
                           );
                         ])
                  with
                  | Error message -> Some (Failed message)
                  | Ok response
                    when response.status < 200 || response.status >= 300 ->
                      (* request() throws on non-2xx before decoding;
                         pending/slow_down arrive as 200 bodies. *)
                      Some
                        (Failed
                           (Printf.sprintf "Request failed: %d"
                              response.status))
                  | Ok response -> (
                      match json_of_body response.body with
                      | None -> Some (Failed "Device authorization failed")
                      | Some json -> (
                          match jstring json "access_token" with
                          | Some access when access <> "" ->
                              let user =
                                match
                                  get env
                                    ~url:
                                      (Provider_plugins.Copilot.user_url
                                         (if enterprise then Some domain
                                          else None))
                                    ~headers:
                                      [
                                        ("Accept", "application/json");
                                        ( "Authorization",
                                          "Bearer " ^ access );
                                        ("User-Agent", env.user_agent);
                                        ( "X-GitHub-Api-Version",
                                          Provider_plugins.Copilot
                                          .user_api_version );
                                      ]
                                with
                                | Ok response
                                  when response.status >= 200
                                       && response.status < 300 ->
                                    json_of_body response.body
                                | _ -> None
                              in
                              let denied =
                                match user with
                                | Some user ->
                                    Provider_plugins.Copilot.entitlement_error
                                      ~chat_enabled:
                                        (Option.value
                                           (Option.bind
                                              (Json.find "chat_enabled" user)
                                              Json.as_bool)
                                           ~default:true)
                                      ~can_signup_for_limited:
                                        (Option.value
                                           (Option.bind
                                              (Json.find
                                                 "can_signup_for_limited" user)
                                              Json.as_bool)
                                           ~default:false)
                                | None -> None
                              in
                              (match denied with
                               | Some message -> Some (Failed message)
                               | None ->
                                   let api_endpoint =
                                     match user with
                                     | Some user -> (
                                         match Json.find "endpoints" user with
                                         | Some endpoints ->
                                             (match jstring endpoints "api" with
                                              | Some endpoint
                                                when endpoint <> "" ->
                                                  Some
                                                    (strip_trailing_slashes
                                                       endpoint)
                                              | _ -> None)
                                         | None -> None)
                                     | None -> None
                                   in
                                   let metadata =
                                     (if enterprise then
                                        [ ("enterpriseUrl", Json.String domain) ]
                                      else [])
                                     @
                                     match api_endpoint with
                                     | Some endpoint ->
                                         [ ("apiEndpoint", Json.String endpoint) ]
                                     | None -> []
                                   in
                                   Some
                                     (Settled
                                        ( None,
                                          oauth_credential ~method_id:"device"
                                            ~refresh:access ~access ~expires:0
                                            ~metadata:(metadata_of metadata) )))
                          | _ -> (
                              match jstring json "error" with
                              | Some "authorization_pending" -> None
                              | Some "slow_down" ->
                                  interval :=
                                    (match jfloat json "interval" with
                                     | Some seconds when seconds > 0. ->
                                         int_of_float (seconds *. 1000.)
                                     | _ -> !interval + 5000);
                                  None
                              | error ->
                                  Some
                                    (Failed
                                       ("Device authorization failed"
                                       ^
                                       match error with
                                       | Some error -> ": " ^ error
                                       | None -> "")))))
                in
                Ok
                  (authorization ~url:verification_uri
                     ~instructions:("Enter code: " ^ user_code)
                     ~poll ())
            | _ -> Error "Device authorization failed")
        | None -> Error "Device authorization failed")

(* --- xai device (xai.ts) --- *)

let xai_credential env ~method_id json ~current_refresh ~metadata =
  match jstring json "access_token" with
  | None -> Error "xAI token response is missing access_token"
  | Some access -> (
      let refresh =
        match jstring json "refresh_token" with
        | Some refresh when refresh <> "" -> Some refresh
        | Some _ -> None
        | None -> current_refresh
      in
      match refresh with
      | None -> Error "xAI token response is missing refresh_token"
      | Some refresh ->
          (* xai.ts positiveSeconds: expires_in <= 0 or absent
             falls back to 3600s (no JWT exp read). *)
          let expires =
            match jfloat json "expires_in" with
            | Some seconds when seconds > 0. ->
                env.now_ms () + int_of_float (seconds *. 1000.)
            | _ -> env.now_ms () + 3600_000
          in
          Ok
            (oauth_credential ~method_id ~refresh ~access ~expires ~metadata))

let xai_authorize env =
  match
    post_form env
      ~url:(Provider_plugins.Xai.issuer ^ "/device/code")
      ~headers:(form_headers env)
      [
        ("client_id", Provider_plugins.Xai.client_id);
        ("scope", Provider_plugins.Xai.scope);
        ("referrer", "opencode");
      ]
  with
  | Error _ as error -> error
  | Ok response ->
      if response.status < 200 || response.status >= 300 then
        Error
          (Printf.sprintf "xAI request failed (%d)%s" response.status
             (if response.body = "" then "" else ": " ^ response.body))
      else
        match json_of_body response.body with
        | Some json -> (
            match
              ( jstring json "device_code",
                jstring json "user_code",
                jstring json "verification_uri" )
            with
            | Some device_code, Some user_code, Some verification_uri ->
                let interval =
                  ref
                    (max
                       ((match jint json "interval" with
                         | Some seconds when seconds > 0 -> seconds
                         | _ -> 5)
                       * 1000)
                       1000)
                in
                let expires_at =
                  match jint json "expires_in" with
                  | Some seconds when seconds > 0 ->
                      Some (env.now_ms () + (seconds * 1000))
                  | _ -> None
                in
                let deadline =
                  env.now_ms ()
                  + ((match jint json "expires_in" with
                      | Some seconds when seconds > 0 -> seconds
                      | _ -> 300)
                     * 1000)
                in
                let poll () =
                  if env.now_ms () >= deadline then
                    Some (Failed "xAI device authorization timed out")
                  else
                    match
                      post_form env
                        ~url:(Provider_plugins.Xai.issuer ^ "/token")
                        ~headers:(form_headers env)
                        [
                          ("grant_type", Provider_plugins.Xai.device_grant);
                          ("client_id", Provider_plugins.Xai.client_id);
                          ("device_code", device_code);
                        ]
                    with
                    | Error message -> Some (Failed message)
                    | Ok response ->
                        if response.status >= 200 && response.status < 300 then
                          match json_of_body response.body with
                          | Some json -> (
                              match
                                xai_credential env ~method_id:"device" json
                                  ~current_refresh:None ~metadata:None
                              with
                              | Ok value -> Some (Settled (None, value))
                              | Error message -> Some (Failed message))
                          | None ->
                              Some (Failed "xAI device token exchange failed")
                        else
                          let error, detail = oauth_error_fields response.body in
                          (match error with
                           | Some "authorization_pending" ->
                               env.sleep_ms
                                 (!interval + polling_safety_margin_ms);
                               None
                           | Some "slow_down" ->
                               interval := !interval + 5000;
                               env.sleep_ms
                                 (!interval + polling_safety_margin_ms);
                               None
                           | Some ("access_denied" | "authorization_denied") ->
                               Some
                                 (Failed "xAI device authorization was denied")
                           | Some "expired_token" ->
                               Some
                                 (Failed
                                    "xAI device code expired - please re-run \
                                     login")
                           | _ ->
                               let detail =
                                 match detail with
                                 | Some _ as detail -> detail
                                 | None -> error
                               in
                               Some
                                 (Failed
                                    (Printf.sprintf
                                       "xAI device token exchange failed \
                                        (%d)%s"
                                       response.status
                                       (match detail with
                                        | Some detail -> ": " ^ detail
                                        | None -> ""))))
                in
                Ok
                  (authorization ?expires_at
                     ~url:
                       (Option.value
                          (jstring json "verification_uri_complete")
                          ~default:verification_uri)
                     ~instructions:
                       (Printf.sprintf
                          "Open %s on any device and enter code: %s"
                          verification_uri user_code)
                     ~poll ())
            | _ -> Error "xAI request failed")
        | None -> Error "xAI request failed"

(* --- openai codex headless device (openai.ts) --- *)

let openai_client_id = "app_EMoamEEZ73f0CkXaXp7hrann"
let openai_issuer = "https://auth.openai.com"

let openai_account_id json =
  let claim token =
    match jwt_claims token with
    | None -> None
    | Some claims -> (
        match jstring claims "chatgpt_account_id" with
        | Some _ as id -> id
        | None -> (
            match Json.find "https://api.openai.com/auth" claims with
            | Some auth -> (
                match jstring auth "chatgpt_account_id" with
                | Some _ as id -> id
                | None -> (
                    match Json.find "organizations" claims with
                    | Some (Json.Array (first :: _)) -> jstring first "id"
                    | _ -> None))
            | None -> (
                match Json.find "organizations" claims with
                | Some (Json.Array (first :: _)) -> jstring first "id"
                | _ -> None)))
  in
  match jstring json "id_token" with
  | Some token -> (
      match claim token with
      | Some _ as id -> id
      | None -> Option.bind (jstring json "access_token") claim)
  | None -> Option.bind (jstring json "access_token") claim

let openai_credential env ~method_id json =
  match (jstring json "access_token", jstring json "refresh_token") with
  | Some access, Some refresh when access <> "" && refresh <> "" ->
      let expires =
        env.now_ms ()
        + int_of_float
            (Option.value (jfloat json "expires_in") ~default:3600. *. 1000.)
      in
      let metadata =
        match openai_account_id json with
        | Some account_id -> Some [ ("accountID", Json.String account_id) ]
        | None -> None
      in
      Ok (oauth_credential ~method_id ~refresh ~access ~expires ~metadata)
  | _ -> Error "Request failed"

let openai_exchange env ~code ~redirect ~verifier ~method_id =
  match
    post_form env ~url:(openai_issuer ^ "/oauth/token")
      ~headers:
        [
          ("Content-Type", "application/x-www-form-urlencoded");
          ("User-Agent", env.user_agent);
        ]
      [
        ("grant_type", "authorization_code");
        ("code", code);
        ("redirect_uri", redirect);
        ("client_id", openai_client_id);
        ("code_verifier", verifier);
      ]
  with
  | Error _ as error -> error
  | Ok response ->
      if response.status < 200 || response.status >= 300 then
        Error (Printf.sprintf "Request failed: %d" response.status)
      else
        match json_of_body response.body with
        | Some json -> openai_credential env ~method_id json
        | None -> Error (Printf.sprintf "Request failed: %d" response.status)

let openai_headless_authorize env =
  match
    post_json env
      ~url:(openai_issuer ^ "/api/accounts/deviceauth/usercode")
      ~headers:(json_headers env)
      (Json.Object [ ("client_id", Json.String openai_client_id) ])
  with
  | Error _ as error -> error
  | Ok response ->
      if response.status < 200 || response.status >= 300 then
        Error (Printf.sprintf "Request failed: %d" response.status)
      else
        match json_of_body response.body with
        | Some json -> (
            match (jstring json "device_auth_id", jstring json "user_code") with
            | Some device_auth_id, Some user_code ->
                let interval =
                  max
                    (Option.value
                       (Option.bind (jstring json "interval") int_of_string_opt)
                       ~default:5)
                    1
                  * 1000
                in
                let poll () =
                  match
                    post_json env
                      ~url:(openai_issuer ^ "/api/accounts/deviceauth/token")
                      ~headers:(json_headers env)
                      (Json.Object
                         [
                           ("device_auth_id", Json.String device_auth_id);
                           ("user_code", Json.String user_code);
                         ])
                  with
                  | Error message -> Some (Failed message)
                  | Ok response ->
                      if response.status >= 200 && response.status < 300 then
                        match json_of_body response.body with
                        | Some json -> (
                            match
                              ( jstring json "authorization_code",
                                jstring json "code_verifier" )
                            with
                            | Some code, Some verifier -> (
                                match
                                  openai_exchange env ~code
                                    ~redirect:
                                      (openai_issuer ^ "/deviceauth/callback")
                                    ~verifier ~method_id:"chatgpt-headless"
                                with
                                | Ok value -> Some (Settled (None, value))
                                | Error message -> Some (Failed message))
                            | _ ->
                                Some
                                  (Failed
                                     (Printf.sprintf
                                        "Device authorization failed: %d"
                                        response.status)))
                        | None ->
                            Some
                              (Failed
                                 (Printf.sprintf
                                    "Device authorization failed: %d"
                                    response.status))
                      else if response.status = 403 || response.status = 404
                      then begin
                        env.sleep_ms (interval + polling_safety_margin_ms);
                        None
                      end
                      else
                        Some
                          (Failed
                             (Printf.sprintf "Device authorization failed: %d"
                                response.status))
                in
                Ok
                  (authorization ~url:(openai_issuer ^ "/codex/device")
                     ~instructions:("Enter code: " ^ user_code)
                     ~poll ())
            | _ -> Error (Printf.sprintf "Request failed: %d" response.status))
        | None -> Error (Printf.sprintf "Request failed: %d" response.status)

(* --- loopback code flow (oauth/loopback.ts codeFlow) --- *)

type code_flow = {
  verifier : string;
  challenge : string;
  state : string;
  redirect : string;
  server : loopback;
  mutable received : (string * (string * string) list, string) result option;
  mutable held : (int -> string -> string -> unit) option;
  provider : string;
}

let default_callback_error params state =
  if param params "state" <> Some state then Some "Invalid OAuth state"
  else if List.mem_assoc "error" params then
    Some
      (match param params "error_description" with
       | Some detail when detail <> "" -> detail
       | _ -> (
           match param params "error" with
           | Some error when error <> "" -> error
           | _ -> "Authorization denied"))
  else
    match param params "code" with
    | Some code when trim code <> "" -> None
    | _ -> Some "Missing authorization code"

let start_code_flow ~provider ~host ~port ~path ~in_use ~ignore_state_mismatch
    ~check_error ~is_cancelled =
  let verifier = Mcp_remote.new_code_verifier () in
  let challenge = Mcp_remote.code_challenge verifier in
  let state = Mcp_remote.new_state () in
  match listen_loopback ~host ~port ~in_use with
  | Error _ as error -> error
  | Ok server ->
      let flow =
        {
          verifier;
          challenge;
          state;
          redirect = Printf.sprintf "http://%s:%d%s" host server.port path;
          server;
          received = None;
          held = None;
          provider;
        }
      in
      let handle request =
        if request.meth <> "GET" || request.path <> path then
          request.respond 404 "text/plain" ""
        else if
          ignore_state_mismatch && param request.params "state" <> Some state
        then request.respond 400 "text/plain" "Invalid OAuth state"
        else
          match check_error request.params state with
          | Some error ->
              request.respond 400 "text/html"
                (if is_cancelled request.params state then
                   page_cancelled (Some provider)
                 else page_error (Some provider) error);
              if flow.received = None then flow.received <- Some (Error error)
          | None ->
              if flow.received <> None then
                request.respond 409 "text/plain"
                  "OAuth callback already received"
              else begin
                flow.held <- Some request.respond;
                flow.received <-
                  Some
                    (Ok
                       ( Option.value (param request.params "code")
                           ~default:"",
                         request.params ))
              end
      in
      Ok (flow, handle)

(* Poll the listener briefly; settle through [exchange] once the
   callback (or a pasted redirect) lands. *)
let code_flow_poll flow handle exchange =
  let rec drain () =
    match poll_loopback flow.server with
    | Some request ->
        handle request;
        drain ()
    | None -> ()
  in
  drain ();
  match flow.received with
  | None -> None
  | Some (Error message) -> Some (Failed message)
  | Some (Ok (code, params)) -> (
      let respond error =
        match flow.held with
        | Some respond ->
            flow.held <- None;
            respond
              (match error with None -> 200 | Some _ -> 400)
              "text/html"
              (match error with
               | None -> page_success (Some flow.provider)
               | Some message -> page_error (Some flow.provider) message)
        | None -> ()
      in
      match exchange code params with
      | Ok (label, value) ->
          respond None;
          close_loopback flow.server;
          Some (Settled (label, value))
      | Error message ->
          respond (Some message);
          close_loopback flow.server;
          Some (Failed message))

let code_flow_submit flow ~check_error text =
  match pasted ~state:flow.state text with
  | Error _ as error -> error
  | Ok (`Provider_error (params, error)) ->
      let message =
        Option.value (check_error params flow.state) ~default:error
      in
      if flow.received = None then flow.received <- Some (Error message);
      Ok ()
  | Ok (`Code (params, code)) -> (
      match check_error params flow.state with
      | Some message ->
          if flow.received = None then flow.received <- Some (Error message);
          Ok ()
      | None ->
          if flow.received = None then
            flow.received <- Some (Ok (code, params));
          Ok ())

let code_flow_authorization flow handle ~url ~instructions ?notice ~exchange
    ~check_error () =
  authorization ?notice ~paste:true ~url ~instructions
    ~poll:(fun () -> code_flow_poll flow handle exchange)
    ~submit:(code_flow_submit flow ~check_error)
    ~cancel:(fun () -> close_loopback flow.server)
    ()

let default_cancelled params state =
  param params "state" = Some state && param params "error" = Some "access_denied"

(* --- gitlab pkce (gitlab.ts) --- *)

let gitlab_exchange env ~instance_url ~client_id ~describe fields =
  match
    post_form env ~url:(instance_url ^ "/oauth/token")
      ~headers:
        [
          ("Content-Type", "application/x-www-form-urlencoded");
          ("Accept", "application/json");
        ]
      (fields @ [ ("client_id", client_id) ])
  with
  | Error _ -> Error "GitLab token exchange request failed"
  | Ok response ->
      if response.status < 200 || response.status >= 300 then
        let error, detail = oauth_error_fields response.body in
        let detail =
          match detail with
          | Some detail -> detail
          | None -> (
              match error with
              | Some error -> error
              | None -> Printf.sprintf "HTTP %d" response.status)
        in
        Error
          (if error = Some "invalid_grant" || error = Some "invalid_client"
           then describe detail client_id
           else detail)
      else
        match json_of_body response.body with
        | Some json -> (
            match (jstring json "access_token", jstring json "refresh_token") with
            | Some access, Some refresh ->
                let expires =
                  env.now_ms ()
                  + ((Option.value (jint json "expires_in") ~default:7200)
                     * 1000)
                in
                Ok
                  ( Some (Option.value (host_of instance_url) ~default:""),
                    oauth_credential ~method_id:"pkce" ~refresh ~access
                      ~expires
                      ~metadata:
                        (Some
                           [
                             ("instanceUrl", Json.String instance_url);
                             ("clientID", Json.String client_id);
                           ]) )
            | _ -> Error "Invalid GitLab token response")
        | None -> Error "Invalid GitLab token response"

let gitlab_describe_client client_id =
  let source =
    if client_id = Provider_plugins.Gitlab.bundled_client_id then
      "bundled default"
    else if client_id = Provider_plugins.Gitlab.legacy_client_id then
      "opencode-gitlab-auth application"
    else "from GITLAB_OAUTH_CLIENT_ID"
  in
  Printf.sprintf "client_id used: %s... (%s)"
    (String.sub client_id 0 (min 12 (String.length client_id)))
    source

let gitlab_grant_failure detail client_id =
  let hints =
    [
      "the authorization code was already used, or came from an older login \
       attempt. Codes are single-use and bound to one PKCE verifier, so a \
       stale browser tab or a reloaded callback page fails here. Start a \
       completely fresh login.";
      Printf.sprintf
        "redirect_uri sent: %s \xe2\x80\x94 the application must register \
         this exactly"
        Provider_plugins.Gitlab.redirect_uri;
      gitlab_describe_client client_id;
    ]
    @
    if client_id <> Provider_plugins.Gitlab.bundled_client_id then
      [
        "confirm that application registers the redirect URI above, grants \
         the `api` scope, and is NOT marked \"Confidential\" (PKCE requires \
         a public client). Unset GITLAB_OAUTH_CLIENT_ID to fall back to the \
         bundled application.";
      ]
    else []
  in
  detail ^ "\n\nLikely causes:\n- " ^ String.concat "\n- " hints

let gitlab_authorize env answer =
  let override =
    match env.getenv "GITLAB_OAUTH_CLIENT_ID" with
    | Some value when trim value <> "" -> Some (trim value)
    | _ -> None
  in
  let client_id =
    Option.value override ~default:Provider_plugins.Gitlab.bundled_client_id
  in
  let raw =
    match answer_string answer "instanceUrl" with
    | Some value when trim value <> "" -> trim value
    | _ ->
        Option.value (env.getenv "GITLAB_INSTANCE_URL")
          ~default:"https://gitlab.com"
  in
  match origin_of raw with
  | None -> Error (Printf.sprintf "Invalid URL: %s" raw)
  | Some origin ->
      let path =
        strip_trailing_slashes
          (String.sub raw (String.length origin)
             (String.length raw - String.length origin))
      in
      let instance_url = origin ^ path in
      let host = Option.value (host_of raw) ~default:"" in
      if override = None && host <> Provider_plugins.Gitlab.gitlab_com_host
      then
        Error
          (Printf.sprintf
             "The bundled GitLab OAuth application only exists on %s. To \
              sign in to %s, register an OAuth application there with \
              redirect URI %s and the `%s` scope (not marked \
              \"Confidential\"), then set GITLAB_OAUTH_CLIENT_ID to its \
              application ID."
             Provider_plugins.Gitlab.gitlab_com_host host
             Provider_plugins.Gitlab.redirect_uri
             Provider_plugins.Gitlab.oauth_scope)
      else
        match
          start_code_flow ~provider:"GitLab" ~host:"127.0.0.1" ~port:8080
            ~path:"/callback"
            ~in_use:
              (Some
                 (fun port ->
                   Printf.sprintf
                     "GitLab login needs local port %d, but it is already in \
                      use. Stop the process using that port and try again."
                     port))
            ~ignore_state_mismatch:false
            ~check_error:default_callback_error
            ~is_cancelled:default_cancelled
        with
        | Error _ as error -> error
        | Ok (flow, handle) ->
            let url =
              instance_url ^ "/oauth/authorize?"
              ^ form_encode
                  [
                    ("client_id", client_id);
                    ("redirect_uri", Provider_plugins.Gitlab.redirect_uri);
                    ("response_type", "code");
                    ("state", flow.state);
                    ("scope", Provider_plugins.Gitlab.oauth_scope);
                    ("code_challenge", flow.challenge);
                    ("code_challenge_method", "S256");
                  ]
            in
            Ok
              (code_flow_authorization flow handle ~url
                 ~instructions:
                   "Complete authorization in your browser. This window \
                    will close automatically."
                 ~exchange:(fun code _params ->
                   gitlab_exchange env ~instance_url ~client_id
                     ~describe:gitlab_grant_failure
                     [
                       ("grant_type", "authorization_code");
                       ("code", code);
                       ("redirect_uri", Provider_plugins.Gitlab.redirect_uri);
                       ("code_verifier", flow.verifier);
                     ])
                 ~check_error:default_callback_error ())

(* --- poe browser (poe.ts) --- *)

let poe_callback_error params state =
  Provider_plugins.Poe.callback_error ~state ~param:(param params)

let poe_authorize env =
  match
    start_code_flow ~provider:"Poe" ~host:"127.0.0.1" ~port:0 ~path:"/callback"
      ~in_use:None ~ignore_state_mismatch:false
      ~check_error:poe_callback_error
      ~is_cancelled:(fun params state ->
        Provider_plugins.Poe.cancelled ~state ~param:(param params))
  with
  | Error _ as error -> error
  | Ok (flow, handle) ->
      let url =
        Provider_plugins.Poe.authorize_url ~redirect_uri:flow.redirect
          ~challenge:flow.challenge ~state:flow.state
      in
      Ok
        (code_flow_authorization flow handle ~url
           ~instructions:
             "Complete authorization in your browser. This window will \
              close automatically."
           ~exchange:(fun code _params ->
             match
               post_form env ~url:Provider_plugins.Poe.token_url
                 ~headers:
                   [ ("Content-Type", "application/x-www-form-urlencoded") ]
                 [
                   ("grant_type", "authorization_code");
                   ("client_id", Provider_plugins.Poe.client_id);
                   ("code", code);
                   ("redirect_uri", flow.redirect);
                   ("code_verifier", flow.verifier);
                 ]
             with
             | Error _ -> Error "Poe token exchange request failed"
             | Ok response ->
                 if response.status < 200 || response.status >= 300 then
                   let _error, detail = oauth_error_fields response.body in
                   Error
                     (match detail with
                      | Some detail
                        when not (contains ~needle:code detail)
                             && not (contains ~needle:flow.verifier detail) ->
                          "Poe token exchange failed: " ^ detail
                      | _ ->
                          Printf.sprintf "Poe token exchange failed (%d)"
                            response.status)
                 else
                   match json_of_body response.body with
                   | Some json -> (
                       match jstring json "api_key" with
                       | Some access
                         when trim access <> ""
                              && not
                                   (String.exists
                                      (fun c -> c = ' ' || c = '\t' || c = '\n')
                                      access) -> (
                           let expires_in =
                             match Json.find "api_key_expires_in" json with
                             | Some Json.Null | None -> None
                             | Some value -> Json.as_int value
                           in
                           match
                             Provider_plugins.Poe.expires
                               ~now_ms:(env.now_ms ()) expires_in
                           with
                           | Ok expires ->
                               Ok
                                 ( None,
                                   oauth_credential ~method_id:"browser"
                                     ~refresh:"" ~access ~expires
                                     ~metadata:None )
                           | Error _ as error -> error)
                       | _ -> Error "Invalid Poe token response")
                   | None -> Error "Invalid Poe token response")
           ~check_error:poe_callback_error ())

(* --- snowflake browser (snowflake-cortex.ts) --- *)

let snowflake_normalize_account value =
  let value = trim value in
  let lower = String.lowercase_ascii value in
  let value =
    if starts_with ~prefix:"https://" lower then
      String.sub value 8 (String.length value - 8)
    else if starts_with ~prefix:"http://" lower then
      String.sub value 7 (String.length value - 7)
    else value
  in
  let value = strip_trailing_slashes value in
  let suffix = ".snowflakecomputing.com" in
  if
    String.length value > String.length suffix
    && String.lowercase_ascii
         (String.sub value (String.length value - String.length suffix)
            (String.length suffix))
       = suffix
  then String.sub value 0 (String.length value - String.length suffix)
  else value

let snowflake_token env ~account fields =
  if account = "" then Error "Snowflake account is required"
  else
    match
      post_form env
        ~url:(Provider_plugins.Snowflake.issuer account ^ "/oauth/token-request")
        ~headers:
          [
            ("Accept", "application/json");
            ("User-Agent", env.user_agent);
            ( "Authorization",
              "Basic "
              ^ base64_encode
                  (Provider_plugins.Snowflake.client_id ^ ":"
                   ^ Provider_plugins.Snowflake.client_id) );
            ("Content-Type", "application/x-www-form-urlencoded");
          ]
        (fields @ [ ("client_id", Provider_plugins.Snowflake.client_id) ])
    with
    | Error _ as error -> error
    | Ok response ->
        if response.status < 200 || response.status >= 300 then
          Error
            (Printf.sprintf "Snowflake token request failed (%d): %s"
               response.status response.body)
        else
          match json_of_body response.body with
          | Some json -> (
              match jstring json "access_token" with
              | Some access when access <> "" ->
                  let refresh =
                    match jstring json "refresh_token" with
                    | Some refresh when refresh <> "" -> Some refresh
                    | _ -> List.assoc_opt "refresh_token" fields
                  in
                  (match refresh with
                   | None ->
                       Error
                         "Snowflake token response did not include \
                          refresh_token"
                   | Some refresh ->
                       let expires =
                         env.now_ms ()
                         + ((Option.value (jint json "expires_in") ~default:600)
                            * 1000)
                       in
                       Ok
                         ( Some account,
                           oauth_credential ~method_id:"browser" ~refresh
                             ~access ~expires
                             ~metadata:
                               (Some [ ("account", Json.String account) ]) ))
              | _ -> Error "Snowflake token response did not include refresh_token")
          | None -> Error "Snowflake token response did not include refresh_token"

let snowflake_authorize env answer =
  let account =
    snowflake_normalize_account
      (Option.value (answer_string answer "account") ~default:"")
  in
  if account = "" then Error "Snowflake account is required"
  else
    let role =
      trim (Option.value (answer_string answer "role") ~default:"")
    in
    (* pkce(48): 48-byte verifier. *)
    let verifier = Mcp_remote.base64url (Mcp_remote.random_bytes 48) in
    let challenge = Mcp_remote.code_challenge verifier in
    let state = Mcp_remote.new_state () in
    match listen_loopback ~host:"127.0.0.1" ~port:0 ~in_use:None with
    | Error _ as error -> error
    | Ok server ->
        let redirect = Printf.sprintf "http://127.0.0.1:%d/" server.port in
        let received = ref None in
        let held = ref None in
        let handle request =
          if request.path <> "/" then request.respond 404 "text/plain" ""
          else
            let value = param request.params "code" in
            let error =
              if param request.params "state" <> Some state then
                Some "Invalid OAuth state"
              else
                match param request.params "error_description" with
                | Some error when error <> "" -> Some error
                | _ -> (
                    match param request.params "error" with
                    | Some error when error <> "" -> Some error
                    | _ -> (
                        match value with
                        | Some code when code <> "" -> None
                        | _ -> Some "Missing authorization code"))
            in
            match error with
            | Some error ->
                request.respond 400 "text/html"
                  (if
                     param request.params "state" = Some state
                     && param request.params "error" = Some "access_denied"
                   then page_cancelled (Some "Snowflake")
                   else page_error (Some "Snowflake") error);
                if !received = None then received := Some (Error error)
            | None ->
                (* First settlement wins (Deferred in the original). *)
                if !received = None then begin
                  held := Some request.respond;
                  received := Some (Ok (Option.value value ~default:""))
                end
                else request.respond 409 "text/plain" ""
        in
        let scope =
          if role = "" then "refresh_token"
          else if
            String.for_all
              (fun c ->
                (c >= 'a' && c <= 'z')
                || (c >= 'A' && c <= 'Z')
                || (c >= '0' && c <= '9')
                || c = '-' || c = '_')
              role
          then "refresh_token session:role:" ^ role
          else "refresh_token session:role-encoded:" ^ url_encode role
        in
        let url =
          Provider_plugins.Snowflake.issuer account ^ "/oauth/authorize?"
          ^ form_encode
              [
                ("client_id", Provider_plugins.Snowflake.client_id);
                ("response_type", "code");
                ("redirect_uri", redirect);
                ("state", state);
                ("scope", scope);
                ("code_challenge", challenge);
                ("code_challenge_method", "S256");
              ]
        in
        let poll () =
          let rec drain () =
            match poll_loopback server with
            | Some request ->
                handle request;
                drain ()
            | None -> ()
          in
          drain ();
          match !received with
          | None -> None
          | Some (Error message) -> Some (Failed message)
          | Some (Ok code) -> (
              match
                snowflake_token env ~account
                  [
                    ("grant_type", "authorization_code");
                    ("code", code);
                    ("redirect_uri", redirect);
                    ("code_verifier", verifier);
                  ]
              with
              | Ok (label, value) ->
                  (match !held with
                   | Some respond ->
                       respond 200 "text/html" (page_success (Some "Snowflake"))
                   | None -> ());
                  close_loopback server;
                  Some (Settled (label, value))
              | Error message ->
                  (match !held with
                   | Some respond ->
                       respond 400 "text/html"
                         (page_error (Some "Snowflake") message)
                   | None -> ());
                  close_loopback server;
                  Some (Failed message))
        in
        Ok
          (authorization ~paste:true ~url
             ~instructions:"Complete Snowflake sign-in in your browser."
             ~poll
             ~submit:(fun text ->
               match pasted ~state text with
               | Error _ as error -> error
               | Ok (`Provider_error (_, error)) ->
                   if !received = None then received := Some (Error error);
                   Ok ()
               | Ok (`Code (_, code)) ->
                   if !received = None then received := Some (Ok code);
                   Ok ())
             ~cancel:(fun () -> close_loopback server)
             ())

(* --- chatgpt token sharing (chatgpt.ts) --- *)

let chatgpt_metadata value =
  match value with
  | Some
      (Credential.OAuth { metadata = Some metadata; _ }) -> (
      match List.assoc_opt "clientID" metadata with
      | Some (Json.String client_id) ->
          let email =
            match List.assoc_opt "email" metadata with
            | Some (Json.String email) -> Some email
            | _ -> None
          in
          Some (client_id, email)
      | _ -> None)
  | _ -> None

let chatgpt_authorize env =
  let host_id =
    match env.storage_get Provider_plugins.Chatgpt.host_id_storage_key with
    | Some (Json.String host_id) -> host_id
    | _ ->
        let uuid =
          let bytes = Mcp_remote.random_bytes 16 in
          let hex =
            String.concat ""
              (List.init 16 (fun i ->
                   Printf.sprintf "%02x" (Char.code bytes.[i])))
          in
          Printf.sprintf "%s-%s-%s-%s-%s"
            (String.sub hex 0 8) (String.sub hex 8 4) (String.sub hex 12 4)
            (String.sub hex 16 4) (String.sub hex 20 12)
        in
        let host_id = "urn:uuid:" ^ uuid in
        env.storage_set Provider_plugins.Chatgpt.host_id_storage_key
          (Json.String host_id);
        host_id
  in
  let verifier = Mcp_remote.new_code_verifier () in
  let challenge = Mcp_remote.code_challenge verifier in
  let state = Mcp_remote.new_state () in
  let nonce = Mcp_remote.new_state () in
  let metadata = chatgpt_metadata (env.active_credential "openai") in
  let expired =
    match env.storage_get Provider_plugins.Chatgpt.expired_storage_key with
    | Some (Json.Array items) -> List.filter_map Json.as_string items
    | _ -> []
  in
  let reconnect =
    match metadata with
    | Some (client_id, _) as metadata when List.mem client_id expired ->
        metadata
    | _ -> None
  in
  let saved_id = Option.map fst reconnect in
  match listen_loopback ~host:"127.0.0.1" ~port:0 ~in_use:None with
  | Error _ as error -> error
  | Ok server ->
      let redirect =
        Printf.sprintf "http://127.0.0.1:%d/auth/callback" server.port
      in
      let received = ref None in
      let held = ref None in
      let handle request =
        if request.path <> "/auth/callback" then
          request.respond 404 "text/plain" "Not found"
        else
          let error =
            match param request.params "error_description" with
            | Some _ as error -> error
            | None -> param request.params "error"
          in
          let code = param request.params "code" in
          match error with
          | Some error ->
              if !received = None then received := Some (Error error);
              request.respond 400 "text/html"
                (if
                   param request.params "state" = Some state
                   && param request.params "error" = Some "access_denied"
                 then page_cancelled (Some "ChatGPT")
                 else page_error (Some "ChatGPT") error)
          | None ->
              if code = None || param request.params "state" <> Some state
              then begin
                let message =
                  if code <> None then "Invalid OAuth state"
                  else "Missing authorization code"
                in
                if !received = None then received := Some (Error message);
                request.respond 400 "text/html"
                  (page_error (Some "ChatGPT") message)
              end
              else if !received <> None then
                request.respond 409 "text/plain"
                  "OAuth callback already received"
              else begin
                held := Some request.respond;
                received :=
                  Some
                    (Ok
                       ( Option.value code ~default:"",
                         param request.params "client_id" ))
              end
      in
      let url =
        Provider_plugins.Chatgpt.issuer ^ "/api/accounts/authorize?"
        ^ form_encode
            ([
               ( "client_id",
                 Option.value saved_id
                   ~default:Provider_plugins.Chatgpt.registration_client_id );
             ]
            @ (if saved_id = None then
                 [ ("agent_name_hint", Provider_plugins.Chatgpt.agent_name) ]
               else [])
            @ [ ("ext_agent_host_id", host_id) ]
            @ (match reconnect with
               | Some (_, Some email) -> [ ("login_hint", email) ]
               | _ -> [])
            @ [
                ("response_type", "code");
                ("redirect_uri", redirect);
                ( "scope",
                  "openid profile email offline_access resource.invoke "
                  ^ Provider_plugins.Chatgpt.token_sharing_scope );
                ("resource", Provider_plugins.Chatgpt.resource);
                ("state", state);
                ("nonce", nonce);
                ("code_challenge_method", "S256");
                ("code_challenge", challenge);
              ])
      in
      let exchange code client_id =
        match
          post_form env ~url:Provider_plugins.Chatgpt.token_url
            ~headers:
              [
                ("Content-Type", "application/x-www-form-urlencoded");
                ("User-Agent", env.user_agent);
              ]
            [
              ("grant_type", "authorization_code");
              ("client_id", client_id);
              ("code", code);
              ("code_verifier", verifier);
              ("redirect_uri", redirect);
              ("resource", Provider_plugins.Chatgpt.resource);
            ]
        with
        | Error _ as error -> error
        | Ok response ->
            if response.status < 200 || response.status >= 300 then
              Error (Printf.sprintf "Request failed: %d" response.status)
            else
              match json_of_body response.body with
              | None -> Error (Printf.sprintf "Request failed: %d" response.status)
              | Some json ->
                  let scope = Option.value (jstring json "scope") ~default:"" in
                  if
                    not
                      (List.mem Provider_plugins.Chatgpt.token_sharing_scope
                         (String.split_on_char ' ' scope))
                  then
                    Error
                      "ChatGPT sign-in finished without token sharing. Sign \
                       in again and allow token sharing, or connect OpenAI \
                       with an API key."
                  else
                    match jstring json "id_token" with
                    | None -> Error "ChatGPT sign-in did not return an ID token."
                    | Some id_token -> (
                        (* verifyIDToken: RS256 JWKS + iss/aud/exp/nonce/sub *)
                        let verified =
                          match
                            get env
                              ~url:
                                (Provider_plugins.Chatgpt.issuer
                               ^ "/.well-known/jwks.json")
                              ~headers:
                                [
                                  ("Accept", "application/json");
                                  ("User-Agent", env.user_agent);
                                ]
                          with
                          | Ok response
                            when response.status >= 200
                                 && response.status < 300 -> (
                              match json_of_body response.body with
                              | Some jwks ->
                                  verify_rs256 ~jwks ~token:id_token
                              | None -> Error "jwks")
                          | Ok _ -> Error "jwks"
                          | Error _ as error -> error
                        in
                        match verified with
                        | Error _ ->
                            Error "ChatGPT sign-in returned an invalid ID token."
                        | Ok () -> (
                            match jwt_claims id_token with
                            | Some claims ->
                                let sub = jstring claims "sub" in
                                let aud_ok =
                                  match Json.find "aud" claims with
                                  | Some (Json.String aud) -> aud = client_id
                                  | Some (Json.Array items) ->
                                      List.exists
                                        (fun item ->
                                          Json.as_string item
                                          = Some client_id)
                                        items
                                  | _ -> false
                                in
                                let now_s = env.now_ms () / 1000 in
                                if
                                  jstring claims "iss"
                                  <> Some Provider_plugins.Chatgpt.issuer
                                  || not aud_ok
                                  || (match jint claims "exp" with
                                      | Some exp -> exp <= now_s
                                      | None -> true)
                                  || (match jint claims "nbf" with
                                      | Some nbf -> nbf > now_s
                                      | None -> false)
                                  || sub = None
                                  || trim (Option.value sub ~default:"") = ""
                                  || jstring claims "nonce" <> Some nonce
                                then
                                  Error
                                    "ChatGPT sign-in returned an invalid ID \
                                     token."
                                else
                                  let email = jstring claims "email" in
                                  (match
                                     ( jstring json "access_token",
                                       jstring json "refresh_token" )
                                   with
                                   | Some access, Some refresh
                                     when access <> "" && refresh <> "" ->
                                       let stale =
                                         match
                                           env.storage_get
                                             Provider_plugins.Chatgpt
                                             .expired_storage_key
                                         with
                                         | Some (Json.Array items) ->
                                             List.filter_map Json.as_string
                                               items
                                         | _ -> []
                                       in
                                       if List.mem client_id stale then
                                         env.storage_set
                                           Provider_plugins.Chatgpt
                                           .expired_storage_key
                                           (Json.Array
                                              (List.map
                                                 (fun id -> Json.String id)
                                                 (List.filter
                                                    (fun id -> id <> client_id)
                                                    stale)));
                                       let expires =
                                         env.now_ms ()
                                         + int_of_float
                                             (Option.value
                                                (jfloat json "expires_in")
                                                ~default:3600.
                                             *. 1000.)
                                       in
                                       let scopes =
                                         scope |> String.split_on_char ' '
                                         |> List.filter (fun s -> s <> "")
                                       in
                                       Ok
                                         ( None,
                                           oauth_credential
                                             ~method_id:
                                               "chatgpt-token-sharing"
                                             ~refresh ~access ~expires
                                             ~metadata:
                                               (Some
                                                  ([
                                                     ( "clientID",
                                                       Json.String client_id );
                                                     ( "scopes",
                                                       Json.Array
                                                         (List.map
                                                            (fun s ->
                                                              Json.String s)
                                                            scopes) );
                                                   ]
                                                  @
                                                  match email with
                                                  | Some email
                                                    when email <> "" ->
                                                      [ ("email", Json.String email) ]
                                                  | _ -> [])) )
                                   | _ ->
                                       Error
                                         (Printf.sprintf "Request failed: %d"
                                            response.status))
                            | None ->
                                Error
                                  "ChatGPT sign-in returned an invalid ID \
                                   token."))
      in
      let poll () =
        let rec drain () =
          match poll_loopback server with
          | Some request ->
              handle request;
              drain ()
          | None -> ()
        in
        drain ();
        match !received with
        | None -> None
        | Some (Error message) -> Some (Failed message)
        | Some (Ok (code, returned_client_id)) -> (
            let result =
              match (saved_id, returned_client_id) with
              | Some saved, Some returned when saved <> returned ->
                  Error
                    "ChatGPT returned a different client than this \
                     connection. Connect again."
              | _ -> (
                  let client_id =
                    match saved_id with
                    | Some _ as id -> id
                    | None -> returned_client_id
                  in
                  match client_id with
                  | None ->
                      Error
                        "ChatGPT sign-in did not return a client ID. Connect \
                         again."
                  | Some client_id -> exchange code client_id)
            in
            (match !held with
             | Some respond ->
                 respond
                   (match result with Ok _ -> 200 | Error _ -> 400)
                   "text/html"
                   (match result with
                    | Ok _ -> page_success (Some "ChatGPT")
                    | Error message -> page_error (Some "ChatGPT") message)
             | None -> ());
            close_loopback server;
            match result with
            | Ok (label, value) -> Some (Settled (label, value))
            | Error message -> Some (Failed message))
      in
      Ok
        (authorization ~paste:true ~url
           ~instructions:
             "Complete authorization in your browser. This window will \
              close automatically."
           ~poll
           ~submit:(fun text ->
             match pasted ~state text with
             | Error _ as error -> error
             | Ok (`Provider_error (_, error)) ->
                 if !received = None then received := Some (Error error);
                 Ok ()
             | Ok (`Code (params, code)) ->
                 if !received = None then
                   received := Some (Ok (code, param params "client_id"));
                 Ok ())
           ~cancel:(fun () -> close_loopback server)
           ())

(* --- openai codex browser legacy (openai.ts) --- *)

let openai_browser_authorize env =
  let verifier = Mcp_remote.new_code_verifier () in
  let challenge = Mcp_remote.code_challenge verifier in
  let state = Mcp_remote.new_state () in
  (* listen(): 1455, cancel incumbent, retry, fallback 1457. *)
  let rec try_bind ports =
    match ports with
    | [] ->
        Error
          "OpenAI browser login needs local port 1455 or 1457, but both are \
           already in use. Stop the processes using those ports or choose \
           Codex device code (legacy), then try again."
    | port :: rest -> (
        match listen_loopback ~host:"localhost" ~port ~in_use:None with
        | Ok server -> Ok server
        | Error _ ->
            if port = 1455 then
              ignore
                (env.transport
                   {
                     meth = "GET";
                     url = "http://localhost:1455/cancel";
                     headers = [];
                     body = "";
                   });
            env.sleep_ms 200;
            try_bind rest)
  in
  match try_bind [ 1455; 1455; 1457 ] with
  | Error _ as error -> error
  | Ok server ->
      let redirect =
        Printf.sprintf "http://localhost:%d/auth/callback" server.port
      in
      let received = ref None in
      let handle request =
        if request.path <> "/auth/callback" then
          request.respond 404 "text/plain" "Not found"
        else
          let error =
            match param request.params "error_description" with
            | Some _ as error -> error
            | None -> param request.params "error"
          in
          let code = param request.params "code" in
          match error with
          | Some error ->
              if !received = None then received := Some (Error error);
              request.respond 400 "text/html"
                (if
                   param request.params "state" = Some state
                   && param request.params "error" = Some "access_denied"
                 then page_cancelled (Some "ChatGPT")
                 else page_error (Some "ChatGPT") error)
          | None ->
              if code = None || param request.params "state" <> Some state
              then begin
                let message =
                  if code <> None then "Invalid OAuth state"
                  else "Missing authorization code"
                in
                if !received = None then received := Some (Error message);
                request.respond 400 "text/html"
                  (page_error (Some "ChatGPT") message)
              end
              else begin
                if !received = None then
                  received := Some (Ok (Option.value code ~default:""));
                request.respond 200 "text/html" (page_success (Some "ChatGPT"))
              end
      in
      let url =
        openai_issuer ^ "/oauth/authorize?"
        ^ form_encode
            [
              ("response_type", "code");
              ("client_id", openai_client_id);
              ("redirect_uri", redirect);
              ("scope", "openid profile email offline_access");
              ("code_challenge", challenge);
              ("code_challenge_method", "S256");
              ("id_token_add_organizations", "true");
              ("codex_cli_simplified_flow", "true");
              ("state", state);
              ("originator", "opencode");
            ]
      in
      let poll () =
        let rec drain () =
          match poll_loopback server with
          | Some request ->
              handle request;
              drain ()
          | None -> ()
        in
        drain ();
        match !received with
        | None -> None
        | Some (Error message) -> Some (Failed message)
        | Some (Ok code) -> (
            close_loopback server;
            match
              openai_exchange env ~code ~redirect ~verifier
                ~method_id:"chatgpt-browser"
            with
            | Ok value -> Some (Settled (None, value))
            | Error message -> Some (Failed message))
      in
      Ok
        (authorization ~paste:true ~url
           ~instructions:
             "Complete authorization in your browser. This window will \
              close automatically."
           ~poll
           ~submit:(fun text ->
             match pasted ~state text with
             | Error _ as error -> error
             | Ok (`Provider_error (_, error)) ->
                 if !received = None then received := Some (Error error);
                 Ok ()
             | Ok (`Code (_, code)) ->
                 if !received = None then received := Some (Ok code);
                 Ok ())
           ~cancel:(fun () -> close_loopback server)
           ())

(* --- google ai plan (google-ai-plan.ts) --- *)

let google_client_id =
  "680186431664-n77kagmc2shlutibutg718v" ^ "dv027dpl1.apps.googleusercontent.com"

(* Desktop client secret is not confidential (RFC 8252); /token needs it. *)
let google_client_secret = "GOCSPX-866keaxbeP" ^ "LMJBxaxeXTwIwLVVT7"
let google_token_url = "https://oauth2.googleapis.com/token"
let google_quota_scope =
  "https://www.googleapis.com/auth/generative-language.peruserquota"

let google_name = "Google AI Ultra plan"
let google_reconsent_key = "google-ai-plan-reconsent"

type google_post = {
  status : int;
  tokens : Json.t option;
  error : string option;
  nonce : string option;
  server_time : int option;
}

let google_post env ~form ~key ~jti ~nonce ~iat =
  match dpop_proof ~key ~url:google_token_url ~jti ~iat ~nonce with
  | Error _ as error -> error
  | Ok proof -> (
      match
        post_form env ~url:google_token_url
          ~headers:
            [
              ("DPoP", proof);
              ("Content-Type", "application/x-www-form-urlencoded");
            ]
          (form
          @ [
              ("client_id", google_client_id);
              ("client_secret", google_client_secret);
            ])
      with
      | Error _ ->
          Error "Couldn't reach Google. Check your connection and try again."
      | Ok response ->
          let error =
            match json_of_body response.body with
            | Some json -> jstring json "error"
            | None -> None
          in
          Ok
            {
              status = response.status;
              tokens =
                (if response.status = 200 then json_of_body response.body
                 else None);
              error;
              nonce = header response "dpop-nonce";
              server_time =
                (match header response "date" with
                 | None -> None
                 | Some date -> (
                     (* IMF-fixdate: Wed, 21 Oct 2015 07:28:00 GMT *)
                     try
                       let months =
                         [ "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul";
                           "Aug"; "Sep"; "Oct"; "Nov"; "Dec" ]
                       in
                       let parts =
                         String.split_on_char ' ' (trim date)
                         |> List.filter (fun part -> part <> "")
                       in
                       match parts with
                       | _ :: day :: month :: year :: time :: _ ->
                           let month =
                             let rec find index = function
                               | [] -> raise Not_found
                               | name :: rest ->
                                   if name = month then index + 1
                                   else find (index + 1) rest
                             in
                             find 0 months
                           in
                           let day = int_of_string day in
                           let year = int_of_string year in
                           let hour, minute, second =
                             match String.split_on_char ':' time with
                             | [ h; m; sec ] ->
                                 ( int_of_string h, int_of_string m,
                                   int_of_string sec )
                             | _ -> raise Not_found
                           in
                           let days_before_year y =
                             let y = y - 1 in
                             (y * 365) + (y / 4) - (y / 100) + (y / 400)
                           in
                           let leap =
                             year mod 4 = 0
                             && (year mod 100 <> 0 || year mod 400 = 0)
                           in
                           let month_days =
                             [ 31; (if leap then 29 else 28); 31; 30; 31; 30;
                               31; 31; 30; 31; 30; 31 ]
                           in
                           let days_before_month =
                             List.fold_left ( + ) 0
                               (List.filteri
                                  (fun index _ -> index < month - 1)
                                  month_days)
                           in
                           let days =
                             days_before_year year - days_before_year 1970
                             + days_before_month + day - 1
                           in
                           Some
                             ((days * 86400) + (hour * 3600)
                             + (minute * 60) + second)
                       | _ -> None
                     with _ -> None));
            })

let google_refresh env value =
  match value with
  | Credential.OAuth { refresh; metadata = Some metadata; _ } -> (
      let key =
        match List.assoc_opt "dpopKey" metadata with
        | Some json -> dpop_key_of_json json
        | None -> None
      in
      match key with
      | None -> Error (Printf.sprintf "Sign in again to keep using your %s." google_name)
      | Some key ->
          let nonce = ref (match List.assoc_opt "dpopNonce" metadata with
            | Some (Json.String nonce) -> Some nonce
            | _ -> None)
          in
          let iat = ref None in
          let form =
            [ ("grant_type", "refresh_token"); ("refresh_token", refresh) ]
          in
          let attempt () =
            google_post env ~form ~key
              ~jti:(Mcp_remote.base64url (Mcp_remote.random_bytes 24))
              ~nonce:!nonce
              ~iat:
                (Option.value !iat ~default:(env.now_ms () / 1000))
          in
          let rec loop retries result =
            match result with
            | Error _ as error -> error
            | Ok result ->
                if retries >= 2 then Ok result
                else if
                  result.error = Some "use_dpop_nonce"
                  && result.nonce <> None && !nonce <> result.nonce
                then begin
                  nonce := result.nonce;
                  loop (retries + 1) (attempt ())
                end
                else if
                  result.error = Some "invalid_dpop_proof" && !iat = None
                  && result.server_time <> None
                then begin
                  iat := result.server_time;
                  loop (retries + 1) (attempt ())
                end
                else Ok result
          in
          (match loop 0 (attempt ()) with
           | Error _ as error -> error
           | Ok result ->
               if
                 result.error = Some "invalid_grant"
                 || result.error = Some "unauthorized_client"
               then
                 Error
                   (Printf.sprintf
                      "Your %s sign-in expired. Run /connect to sign in with \
                       Google again."
                      google_name)
               else
                 match result.tokens with
                 | None ->
                     Error
                       (Printf.sprintf "Google sign-in failed: %s"
                          (Option.value result.error
                             ~default:
                               (Printf.sprintf "HTTP %d" result.status)))
                 | Some tokens -> (
                     match jstring tokens "access_token" with
                     | None ->
                         Error
                           (Printf.sprintf "Google sign-in failed: %s"
                              (Option.value result.error
                                 ~default:
                                   (Printf.sprintf "HTTP %d" result.status)))
                     | Some access ->
                         let metadata =
                           List.filter
                             (fun (k, _) -> k <> "dpopNonce")
                             metadata
                           @
                           match
                             (match result.nonce with
                              | Some _ as nonce -> nonce
                              | None -> !nonce)
                           with
                           | Some nonce -> [ ("dpopNonce", Json.String nonce) ]
                           | None -> []
                         in
                         Ok
                           (oauth_credential ~method_id:"google"
                              ~refresh:
                                (Option.value
                                   (jstring tokens "refresh_token")
                                   ~default:refresh)
                              ~access
                              ~expires:
                                (env.now_ms ()
                                + ((Option.value (jint tokens "expires_in")
                                      ~default:3600)
                                   * 1000))
                              ~metadata:(Some metadata)))))
  | _ -> Error (Printf.sprintf "Sign in again to keep using your %s." google_name)

let google_callback_error params _state =
  if param params "error" = Some "access_denied" then
    Some "Google sign-in was cancelled."
  else if List.mem_assoc "error" params then
    Some "Google sign-in didn't finish. Try again."
  else
    match param params "code" with
    | Some code when trim code <> "" -> None
    | _ -> Some "Missing authorization code"

let google_authorize env =
  let reconsent = env.storage_get google_reconsent_key = Some (Json.Bool true) in
  let nonce = Mcp_remote.new_state () in
  match dpop_generate () with
  | Error _ as error -> error
  | Ok key -> (
      match
        start_code_flow ~provider:google_name ~host:"127.0.0.1" ~port:0
          ~path:"/oauth2callback" ~in_use:None ~ignore_state_mismatch:true
          ~check_error:google_callback_error
          ~is_cancelled:(fun params _state ->
            param params "error" = Some "access_denied")
      with
      | Error _ as error -> error
      | Ok (flow, handle) ->
          let url =
            "https://accounts.google.com/o/oauth2/v2/auth?"
            ^ form_encode
                ([
                   ("client_id", google_client_id);
                   ("redirect_uri", flow.redirect);
                   ("response_type", "code");
                   ("scope", "openid email profile " ^ google_quota_scope);
                   ("access_type", "offline");
                   ("code_challenge", flow.challenge);
                   ("code_challenge_method", "S256");
                   ("state", flow.state);
                   ("nonce", nonce);
                 ]
                @ if reconsent then [ ("prompt", "consent") ] else [])
          in
          Ok
            (code_flow_authorization flow handle ~url
               ~instructions:"Complete Google sign-in in your browser."
               ~notice:
                 "Requests on your Google AI Ultra plan follow Google's \
                  Unpaid Services Terms: Google logs prompts, code and \
                  responses to improve its models, including through human \
                  review. \
                  https://ai.google.dev/gemini-api/terms#unpaid-services"
               ~exchange:(fun code _params ->
                 let jti =
                   Mcp_remote.base64url (Mcp_remote.sha256 code)
                 in
                 match
                   google_post env
                     ~form:
                       [
                         ("grant_type", "authorization_code");
                         ("code", code);
                         ("code_verifier", flow.verifier);
                         ("redirect_uri", flow.redirect);
                       ]
                     ~key ~jti ~nonce:None ~iat:(env.now_ms () / 1000)
                 with
                 | Error _ as error -> error
                 | Ok result -> (
                     match result.tokens with
                     | None ->
                         Error
                           (Printf.sprintf "Google sign-in failed: %s"
                              (Option.value result.error
                                 ~default:
                                   (Printf.sprintf "HTTP %d" result.status)))
                     | Some tokens -> (
                         match jstring tokens "refresh_token" with
                         | None ->
                             env.storage_set google_reconsent_key
                               (Json.Bool true);
                             Error
                               "Google didn't return a refresh token. Sign \
                                in again to approve access."
                         | Some refresh -> (
                             match jstring tokens "id_token" with
                             | None ->
                                 Error
                                   "Google didn't return the expected \
                                    tokens. Sign in again."
                             | Some id_token ->
                                 let scope =
                                   Option.value (jstring tokens "scope")
                                     ~default:""
                                 in
                                 if
                                   not
                                     (List.mem google_quota_scope
                                        (String.split_on_char ' ' scope))
                                 then
                                   Error
                                     "Google didn't grant access to your \
                                      plan. Sign in again and approve access."
                                 else
                                   let claims = jwt_claims id_token in
                                   let valid =
                                     match claims with
                                     | Some claims ->
                                         (jstring claims "iss"
                                          = Some "https://accounts.google.com"
                                         || jstring claims "iss"
                                            = Some "accounts.google.com")
                                         && jstring claims "aud"
                                            = Some google_client_id
                                         && jstring claims "nonce" = Some nonce
                                         && (match jint claims "exp" with
                                             | Some exp ->
                                                 exp * 1000
                                                 >= env.now_ms () - 60_000
                                             | None -> false)
                                     | None -> false
                                   in
                                   if not valid then
                                     Error
                                       "Google returned an unexpected \
                                        identity. Sign in again."
                                   else
                                     let email =
                                       Option.bind claims (fun claims ->
                                           jstring claims "email")
                                     in
                                     let sub =
                                       Option.bind claims (fun claims ->
                                           jstring claims "sub")
                                     in
                                     let initial =
                                       oauth_credential ~method_id:"google"
                                         ~refresh
                                         ~access:
                                           (Option.value
                                              (jstring tokens "access_token")
                                              ~default:"")
                                         ~expires:
                                           (env.now_ms ()
                                           + ((Option.value
                                                 (jint tokens "expires_in")
                                                 ~default:3600)
                                              * 1000))
                                         ~metadata:
                                           (Some
                                              ((match email with
                                                | Some email ->
                                                    [ ("email", Json.String email) ]
                                                | None -> [])
                                              @ [
                                                  ( "sub",
                                                    Json.String
                                                      (Option.value sub
                                                         ~default:"") );
                                                  ( "dpopKey",
                                                    dpop_key_to_json key );
                                                ]))
                                     in
                                     (* Refresh once right away. *)
                                     (match google_refresh env initial with
                                      | Error _ as error -> error
                                      | Ok value ->
                                          env.storage_set google_reconsent_key
                                            (Json.Bool false);
                                          Ok (email, value))))))
               ~check_error:google_callback_error ()))

(* --- litellm browser sign-in (litellm.ts) --- *)

let litellm_too_old =
  "This LiteLLM proxy doesn't offer browser sign-in, which needs LiteLLM \
   v1.99.0 or later. Connect with a LiteLLM API key instead."

let litellm_post env ~url ~json ~form =
  let headers =
    [ ("Accept", "application/json"); ("User-Agent", env.user_agent) ]
  in
  let result =
    match (json, form) with
    | Some json, _ ->
        post_json env ~url
          ~headers:(("Content-Type", "application/json") :: headers)
          json
    | None, Some form ->
        post_form env ~url
          ~headers:
            (("Content-Type", "application/x-www-form-urlencoded") :: headers)
          form
    | None, None -> Error "empty"
  in
  match result with
  | Error _ as error -> error
  | Ok response ->
      if response.status >= 200 && response.status < 300 then Ok response
      else
        let error, detail = oauth_error_fields response.body in
        let reason =
          match detail with
          | Some detail -> detail
          | None -> (
              match error with
              | Some error -> error
              | None -> Printf.sprintf "HTTP %d" response.status)
        in
        Error
          (Printf.sprintf "LiteLLM refused the sign-in: %s" reason)

let litellm_authorize env answer =
  let root =
    let candidates =
      [
        env.litellm_base_url;
        answer_string answer "baseURL";
        env.getenv "LITELLM_BASE_URL";
        env.getenv "LITELLM_PROXY_URL";
      ]
    in
    List.find_map
      (fun candidate ->
        Option.bind candidate (fun url ->
            Provider_plugins.gateway_url url "/v1"))
      candidates
  in
  match root with
  | None -> Error "Enter your LiteLLM proxy URL"
  | Some root -> (
      let contract =
        match
          get env ~url:(root ^ "/.well-known/litellm-cli-auth")
            ~headers:
              [ ("Accept", "application/json"); ("User-Agent", env.user_agent) ]
        with
        | Error _ ->
            Error
              (Printf.sprintf
                 "Couldn't reach the LiteLLM proxy at %s. Check its URL and \
                  try again."
                 root)
        | Ok response ->
            if response.status < 200 || response.status >= 300 then
              Error litellm_too_old
            else
              match json_of_body response.body with
              | Some json
                when jint json "contract_version" = Some 1
                     && jstring json "issuer" <> None ->
                  let methods =
                    match Json.find "code_challenge_methods_supported" json with
                    | Some (Json.Array items) ->
                        List.filter_map Json.as_string items
                    | _ -> []
                  in
                  if not (List.mem "S256" methods) then
                    Error "This LiteLLM proxy doesn't support PKCE S256 sign-in"
                  else
                    let issuer = Option.value (jstring json "issuer") ~default:"" in
                    if Provider_plugins.gateway_url issuer "/v1" <> Some root
                    then
                      Error
                        (Printf.sprintf
                           "This LiteLLM proxy signs in at %s. Set that as \
                            its URL, then sign in again."
                           issuer)
                    else
                      let origin = Option.value (origin_of root) ~default:"" in
                      let endpoints =
                        List.filter_map
                          (fun key -> jstring json key)
                          [
                            "authorization_endpoint";
                            "token_endpoint";
                            "registration_endpoint";
                            "revocation_endpoint";
                            "resource";
                          ]
                      in
                      let foreign =
                        List.filter
                          (fun endpoint -> origin_of endpoint <> Some origin)
                          endpoints
                      in
                      if foreign <> [] then
                        Error
                          (Printf.sprintf
                             "LiteLLM's sign-in names endpoints outside %s: %s"
                             origin (String.concat ", " foreign))
                      else Ok json
              | _ -> Error litellm_too_old
      in
      match contract with
      | Error _ as error -> error
      | Ok contract -> (
          let state = Mcp_remote.base64url (Mcp_remote.random_bytes 32) in
          let verifier = Mcp_remote.new_code_verifier () in
          let challenge = Mcp_remote.code_challenge verifier in
          match listen_loopback ~host:"127.0.0.1" ~port:0 ~in_use:None with
          | Error _ as error -> error
          | Ok server ->
              let redirect =
                Printf.sprintf "http://127.0.0.1:%d/callback" server.port
              in
              let registration =
                litellm_post env
                  ~url:
                    (Option.value (jstring contract "registration_endpoint")
                       ~default:"")
                  ~json:
                    (Some
                       (Json.Object
                          [
                            ("client_name", Json.String "opencode");
                            ( "redirect_uris",
                              Json.Array [ Json.String redirect ] );
                            ( "grant_types",
                              Json.Array
                                [
                                  Json.String "authorization_code";
                                  Json.String "refresh_token";
                                ] );
                            ( "response_types",
                              Json.Array [ Json.String "code" ] );
                            ( "token_endpoint_auth_method",
                              Json.String "none" );
                          ]))
                  ~form:None
              in
              (match registration with
               | Error _ as error ->
                   close_loopback server;
                   error
               | Ok response -> (
                   match
                     Option.bind (json_of_body response.body) (fun json ->
                         jstring json "client_id")
                   with
                   | None ->
                       close_loopback server;
                       Error "LiteLLM refused the sign-in: registration failed"
                   | Some client_id ->
                       let received = ref None in
                       let held = ref None in
                       let handle request =
                         if request.meth <> "GET" || request.path <> "/callback"
                         then request.respond 404 "text/plain" ""
                         else if param request.params "state" <> Some state
                         then
                           request.respond 400 "text/html"
                             (page_error None "Invalid OAuth state")
                         else
                           let error =
                             match param request.params "error_description" with
                             | Some _ as error -> error
                             | None -> param request.params "error"
                           in
                           match error with
                           | Some error ->
                               request.respond 400 "text/html"
                                 (page_error (Some "LiteLLM") error);
                               if !received = None then
                                 received := Some (Error error)
                           | None -> (
                               match param request.params "code" with
                               | None ->
                                   request.respond 400 "text/plain"
                                     "Missing authorization code"
                               | Some code ->
                                   if !received <> None then
                                     request.respond 409 "text/plain"
                                       "OAuth callback already received"
                                   else begin
                                     held := Some request.respond;
                                     received := Some (Ok code)
                                   end)
                       in
                       let resource =
                         Option.value (jstring contract "resource") ~default:""
                       in
                       let url =
                         Option.value
                           (jstring contract "authorization_endpoint")
                           ~default:""
                         ^ "?"
                         ^ form_encode
                             [
                               ("response_type", "code");
                               ("client_id", client_id);
                               ("redirect_uri", redirect);
                               ("state", state);
                               ("code_challenge", challenge);
                               ("code_challenge_method", "S256");
                               ("resource", resource);
                             ]
                       in
                       let poll () =
                         let rec drain () =
                           match poll_loopback server with
                           | Some request ->
                               handle request;
                               drain ()
                           | None -> ()
                         in
                         drain ();
                         match !received with
                         | None -> None
                         | Some (Error message) -> Some (Failed message)
                         | Some (Ok code) -> (
                             let result =
                               match
                                 litellm_post env
                                   ~url:
                                     (Option.value
                                        (jstring contract "token_endpoint")
                                        ~default:"")
                                   ~json:None
                                   ~form:
                                     (Some
                                        [
                                          ("grant_type", "authorization_code");
                                          ("code", code);
                                          ("redirect_uri", redirect);
                                          ("client_id", client_id);
                                          ("code_verifier", verifier);
                                          ("resource", resource);
                                        ])
                               with
                               | Error _ as error -> error
                               | Ok response -> (
                                   match json_of_body response.body with
                                   | Some json -> (
                                       match
                                         ( jstring json "access_token",
                                           jstring json "refresh_token",
                                           jint json "expires_in" )
                                       with
                                       | Some access, Some refresh, Some expires_in
                                         when expires_in > 0 ->
                                           let user_id =
                                             jstring json "user_id"
                                           in
                                           let team_id =
                                             jstring json "team_id"
                                           in
                                           let team_name =
                                             match team_id with
                                             | None -> None
                                             | Some team_id -> (
                                                 match
                                                   get env
                                                     ~url:
                                                       (root
                                                       ^ "/team/info?team_id="
                                                       ^ url_encode team_id)
                                                     ~headers:
                                                       [
                                                         ( "Accept",
                                                           "application/json" );
                                                         ( "Authorization",
                                                           "Bearer " ^ access );
                                                         ( "User-Agent",
                                                           env.user_agent );
                                                       ]
                                                 with
                                                 | Ok response -> (
                                                     match
                                                       json_of_body
                                                         response.body
                                                     with
                                                     | Some json -> (
                                                         match
                                                           Json.find
                                                             "team_info" json
                                                         with
                                                         | Some info ->
                                                             jstring info
                                                               "team_alias"
                                                         | None -> None)
                                                     | None -> None)
                                                 | Error _ -> None)
                                           in
                                           let metadata =
                                             [
                                               ("baseURL", Json.String root);
                                               ( "clientID",
                                                 Json.String client_id );
                                               ( "tokenEndpoint",
                                                 Json.String
                                                   (Option.value
                                                      (jstring contract
                                                         "token_endpoint")
                                                      ~default:"") );
                                               ( "revocationEndpoint",
                                                 Json.String
                                                   (Option.value
                                                      (jstring contract
                                                         "revocation_endpoint")
                                                      ~default:"") );
                                               ("resource", Json.String resource);
                                             ]
                                             @ (match user_id with
                                                | Some id ->
                                                    [ ("userID", Json.String id) ]
                                                | None -> [])
                                             @ (match team_id with
                                                | Some id ->
                                                    [ ("teamID", Json.String id) ]
                                                | None -> [])
                                             @
                                             match team_name with
                                             | Some name ->
                                                 [ ("teamName", Json.String name) ]
                                             | None -> []
                                           in
                                           let label =
                                             let parts =
                                               List.filter_map
                                                 (fun part -> part)
                                                 [
                                                   user_id;
                                                   (match team_name with
                                                    | Some _ as name -> name
                                                    | None -> team_id);
                                                 ]
                                             in
                                             match parts with
                                             | [] -> None
                                             | _ ->
                                                 Some
                                                   (String.concat " \xc2\xb7 "
                                                      parts)
                                           in
                                           Ok
                                             ( label,
                                               oauth_credential
                                                 ~method_id:"browser" ~refresh
                                                 ~access
                                                 ~expires:
                                                   (env.now_ms ()
                                                   + (expires_in * 1000))
                                                 ~metadata:(Some metadata) )
                                       | _ ->
                                           Error
                                             "LiteLLM refused the sign-in: \
                                              invalid token response")
                                   | None ->
                                       Error
                                         "LiteLLM refused the sign-in: invalid \
                                          token response")
                             in
                             (match !held with
                              | Some respond ->
                                  respond
                                    (match result with
                                     | Ok _ -> 200
                                     | Error _ -> 400)
                                    "text/html"
                                    (match result with
                                     | Ok _ -> page_success (Some "LiteLLM")
                                     | Error message ->
                                         page_error (Some "LiteLLM") message)
                              | None -> ());
                             close_loopback server;
                             match result with
                             | Ok (label, value) -> Some (Settled (label, value))
                             | Error message -> Some (Failed message))
                       in
                       Ok
                         (authorization ~paste:true ~url
                            ~instructions:
                              "Sign in to LiteLLM in your browser and approve \
                               OpenCode. This window will close automatically."
                            ~poll
                            ~submit:(fun text ->
                              match pasted ~state text with
                              | Error _ as error -> error
                              | Ok (`Provider_error (_, error)) ->
                                  if !received = None then
                                    received := Some (Error error);
                                  Ok ()
                              | Ok (`Code (_, code)) ->
                                  if !received = None then
                                    received := Some (Ok code);
                                  Ok ())
                            ~cancel:(fun () -> close_loopback server)
                            ())))))

(* --- digitalocean implicit (digitalocean.ts) --- *)

let digitalocean_authorize env =
  let state = Mcp_remote.base64url (Mcp_remote.random_bytes 32) in
  match
    listen_loopback ~host:"localhost" ~port:1456
      ~in_use:
        (Some
           (fun port ->
             Printf.sprintf
               "DigitalOcean login needs local port %d, but it is already in \
                use. Stop the process using that port and try again."
               port))
  with
  | Error _ as error -> error
  | Ok server ->
      let received = ref None in
      let handle request =
        if request.meth = "GET" && request.path = "/auth/callback" then
          request.respond 200 "text/html"
            (page_bootstrap ~token_path:"/auth/token"
               ~provider:"DigitalOcean")
        else if request.meth = "POST" && request.path = "/auth/token" then
          let body = json_of_body request.body in
          let field key = Option.bind body (fun json -> jstring json key) in
          let nonempty = function
            | Some value when value <> "" -> Some value
            | _ -> None
          in
          let error =
            match nonempty (field "error_description") with
            | Some _ as error -> error
            | None -> nonempty (field "error")
          in
          let access = nonempty (field "access_token") in
          if error <> None || access = None || field "state" <> Some state
          then begin
            let message =
              match error with
              | Some error -> error
              | None ->
                  if access <> None then "Invalid OAuth state"
                  else "Missing access token"
            in
            if !received = None then received := Some (Error message);
            request.respond 400 "application/json"
              (Json.to_string
                 (Json.Object [ ("error", Json.String message) ]))
          end
          else begin
            let expires =
              (* parseInt semantics: leading integer prefix. *)
              let parse_int value =
                let value = trim value in
                let n = String.length value in
                let i = ref 0 in
                if n > 0 && (value.[0] = '-' || value.[0] = '+') then
                  i := 1;
                let start = !i in
                while !i < n && value.[!i] >= '0' && value.[!i] <= '9' do
                  incr i
                done;
                if !i = start then None
                else int_of_string_opt (String.sub value 0 !i)
              in
              match Option.bind (field "expires_in") parse_int with
              | Some seconds when seconds > 0 -> seconds
              | _ -> 60 * 60 * 24 * 30
            in
            if !received = None then
              received :=
                Some (Ok (Option.value access ~default:"", expires));
            request.respond 200 "application/json" "{\"ok\":true}"
          end
        else request.respond 404 "text/plain" "Not found"
      in
      let redirect =
        Printf.sprintf "http://localhost:%d/auth/callback" server.port
      in
      let url =
        "https://cloud.digitalocean.com/v1/oauth/authorize?"
        ^ form_encode
            [
              ("response_type", "token");
              ( "client_id",
                "b1a6c5158156caac821fd1b30253ca8acb52454a48fa744420e41889cb589f82"
              );
              ("redirect_uri", redirect);
              ("scope", "genai:read inference:query");
              ("state", state);
            ]
      in
      let poll () =
        let rec drain () =
          match poll_loopback server with
          | Some request ->
              handle request;
              drain ()
          | None -> ()
        in
        drain ();
        match !received with
        | None -> None
        | Some (Error message) ->
            close_loopback server;
            Some (Failed message)
        | Some (Ok (access, expires_in)) ->
            close_loopback server;
            Some
              (Settled
                 ( None,
                   oauth_credential ~method_id:"browser" ~refresh:"" ~access
                     ~expires:(env.now_ms () + (expires_in * 1000))
                     ~metadata:None ))
      in
      Ok
        (authorization ~url
           ~instructions:
             "Complete authorization in your browser. This window will \
              close automatically."
           ~poll ~cancel:(fun () -> close_loopback server) ())

(* --- opencode console device (opencode.ts) --- *)

let console_authorize env answer =
  let server =
    Option.value (answer_string answer "server")
      ~default:Connect.console_default_server
  in
  match Connect.normalize_server server with
  | Error _ as error -> error
  | Ok server -> (
      let url, body = Connect.console_device_code_request ~server in
      match post_json env ~url ~headers:(json_headers env) body with
      | Error _ as error -> error
      | Ok response
        when response.status < 200 || response.status >= 300 ->
          Error (Printf.sprintf "Request failed: %d" response.status)
      | Ok response -> (
          match json_of_body response.body with
          | Some json -> (
              match
                ( jstring json "device_code",
                  jstring json "user_code",
                  jstring json "verification_uri_complete",
                  jfloat json "interval",
                  jfloat json "expires_in" )
              with
              | Some device_code, Some user_code, Some verification,
                Some interval_s, Some _expires_s
                when device_code <> "" && user_code <> "" -> (
                  match
                    Connect.console_verification_url ~server verification
                  with
                  | Error _ as error -> error
                  | Ok url ->
                      let interval =
                        ref (max (int_of_float (interval_s *. 1000.)) 1)
                      in
                      (* First token request waits one interval. *)
                      let next_poll = ref (env.now_ms () + !interval) in
                      let poll () =
                        if env.now_ms () < !next_poll then None
                        else begin
                          next_poll := env.now_ms () + !interval;
                          let url, body =
                            Connect.console_device_token_request ~server
                              ~device_code
                          in
                          match
                            post_json env ~url
                              ~headers:(json_headers env) body
                          with
                          | Error message -> Some (Failed message)
                          | Ok response -> (
                              match json_of_body response.body with
                              | None ->
                                  Some
                                    (Failed "Device authorization failed")
                              | Some json -> (
                                  match jstring json "error" with
                                  | Some error -> (
                                      match
                                        Connect.device_poll_step
                                          (`Error error)
                                      with
                                      | Connect.Device_pending -> None
                                      | Connect.Device_slow_down ->
                                          interval :=
                                            Connect.device_next_interval_ms
                                              ~interval_ms:!interval
                                              Connect.Device_slow_down;
                                          next_poll :=
                                            env.now_ms () + !interval;
                                          None
                                      | Connect.Device_failed message ->
                                          Some (Failed message)
                                      | Connect.Device_token -> None)
                                  | None -> (
                                      match
                                        ( jstring json "access_token",
                                          jstring json "refresh_token",
                                          jfloat json "expires_in" )
                                      with
                                      | Some access, Some refresh,
                                        Some expires_s
                                        when access <> ""
                                             && refresh <> "" ->
                                          let headers =
                                            [
                                              ( "authorization",
                                                "Bearer " ^ access );
                                              ( "User-Agent",
                                                env.user_agent );
                                            ]
                                          in
                                          let user =
                                            get env
                                              ~url:
                                                (Connect.console_user_url
                                                   ~server)
                                              ~headers
                                          in
                                          let orgs =
                                            get env
                                              ~url:
                                                (Connect.console_orgs_url
                                                   ~server)
                                              ~headers
                                          in
                                          (match (user, orgs) with
                                           | Ok user, Ok orgs
                                             when user.status >= 200
                                                  && user.status < 300
                                                  && orgs.status >= 200
                                                  && orgs.status < 300 -> (
                                               match
                                                 ( json_of_body user.body,
                                                   json_of_body orgs.body )
                                               with
                                               | Some user,
                                                 Some (Json.Array items) -> (
                                                   let org_list =
                                                     List.filter_map
                                                       (fun item ->
                                                         match
                                                           ( jstring item
                                                               "id",
                                                             jstring item
                                                               "name" )
                                                         with
                                                         | Some id, Some name
                                                           ->
                                                             Some (id, name)
                                                         | _ -> None)
                                                       items
                                                   in
                                                   match
                                                     ( jstring user "id",
                                                       jstring user "email" )
                                                   with
                                                   | Some account_id,
                                                     Some email -> (
                                                       match
                                                         Connect
                                                         .console_choose_org
                                                           ~org_id:
                                                             (jstring json
                                                                "org_id")
                                                           org_list
                                                       with
                                                       | Error message ->
                                                           Some
                                                             (Failed message)
                                                       | Ok org ->
                                                           let metadata =
                                                             Connect
                                                             .console_credential_metadata
                                                               ~server
                                                               ~account_id
                                                               ~email ~org
                                                           in
                                                           Some
                                                             (Settled
                                                                ( Connect
                                                                  .console_label
                                                                    metadata,
                                                                  oauth_credential
                                                                    ~method_id:
                                                                      Connect
                                                                      .console_method_id
                                                                    ~refresh
                                                                    ~access
                                                                    ~expires:
                                                                      (env
                                                                       .now_ms
                                                                         ()
                                                                      + int_of_float
                                                                          (expires_s
                                                                          *. 1000.))
                                                                    ~metadata:
                                                                      (Some
                                                                         metadata)
                                                                )))
                                                   | _ ->
                                                       Some
                                                         (Failed
                                                            "Device \
                                                             authorization \
                                                             failed"))
                                               | _ ->
                                                   Some
                                                     (Failed
                                                        "Device \
                                                         authorization \
                                                         failed"))
                                           | _ ->
                                               Some
                                                 (Failed
                                                    "Device authorization \
                                                     failed"))
                                      | _ ->
                                          Some
                                            (Failed
                                               "Device authorization \
                                                failed"))))
                        end
                      in
                      Ok
                        (authorization ~url
                           ~instructions:
                             (Connect.console_instructions user_code)
                           ~poll ()))
              | _ -> Error "Device authorization failed")
          | None -> Error "Device authorization failed"))

(* --- dispatch --- *)

let authorize env ~integration_id ~method_id ~answer =
  match (integration_id, method_id) with
  | "github-copilot", "device" -> copilot_authorize env answer
  | "xai", ("device" | "browser") -> xai_authorize env
  | "gitlab", "pkce" -> gitlab_authorize env answer
  | "openai", "chatgpt-token-sharing" -> chatgpt_authorize env
  | "openai", "chatgpt-browser" -> openai_browser_authorize env
  | "openai", "chatgpt-headless" -> openai_headless_authorize env
  | "google-ai-plan", "google" -> google_authorize env
  | "poe", "browser" -> poe_authorize env
  | "snowflake-cortex", "browser" -> snowflake_authorize env answer
  | "litellm", "browser" -> litellm_authorize env answer
  | "digitalocean", "browser" -> digitalocean_authorize env
  | "opencode", "device" -> console_authorize env answer
  | _ ->
      Error
        (Printf.sprintf "OAuth method not found: %s/%s" integration_id
           method_id)

let supported ~integration_id ~method_id =
  match (integration_id, method_id) with
  | "github-copilot", "device"
  | "xai", ("device" | "browser")
  | "gitlab", "pkce"
  | "openai", ("chatgpt-token-sharing" | "chatgpt-browser" | "chatgpt-headless")
  | "google-ai-plan", "google"
  | "poe", "browser"
  | "snowflake-cortex", "browser"
  | "litellm", "browser"
  | "digitalocean", "browser"
  | "opencode", "device" ->
      true
  | _ -> false

(* --- command methods (integration.ts connectCommand) --- *)

let spawn_command argv =
  match argv with
  | [] -> Error "empty command"
  | program :: _ ->
      let stdout_read, stdout_write = Unix.pipe ~cloexec:true () in
      let stderr_read, stderr_write = Unix.pipe ~cloexec:true () in
      (match Unix.fork () with
       | 0 ->
           let devnull = Unix.openfile "/dev/null" [ Unix.O_CLOEXEC; Unix.O_RDONLY ] 0 in
           Unix.dup2 devnull Unix.stdin;
           Unix.dup2 stdout_write Unix.stdout;
           Unix.dup2 stderr_write Unix.stderr;
           List.iter Unix.close
             [ stdout_read; stdout_write; stderr_read; stderr_write; devnull ];
           (try Unix.execvp program (Array.of_list argv) with _ -> ());
           exit 127
       | pid ->
           Unix.close stdout_write;
           Unix.close stderr_write;
           Unix.set_nonblock stdout_read;
           Unix.set_nonblock stderr_read;
           Ok (pid, stdout_read, stderr_read))

let create env =
  let attempts : (string, pending) Hashtbl.t = Hashtbl.create 8 in
  let command_attempts : (string, command_pending) Hashtbl.t =
    Hashtbl.create 8
  in
  let settle pending outcome =
    match outcome with
    | Settled (label, value) ->
        if pending.settled then Auth_login.Complete
        else (
          pending.settled <- true;
          let label =
            match pending.label with Some _ as label -> label | None -> label
          in
          match
            env.save ~integration_id:pending.integration_id ~label value
          with
          | Ok () -> Auth_login.Complete
          | Error message -> Auth_login.Failed message)
    | Failed message -> Auth_login.Failed message
  in
  let oauth_connect ~integration_id ~method_id ~answer ~label =
    match authorize env ~integration_id ~method_id ~answer with
    | Error _ as error -> error
    | Ok authorization ->
        let attempt_id = "con_" ^ Message.Identifier.ascending () in
        let created = env.now_ms () in
        let expires =
          Option.value authorization.expires_at
            ~default:(created + attempt_lifetime_ms)
        in
        Hashtbl.replace attempts attempt_id
          {
            integration_id;
            method_id;
            label;
            expires_ms = expires;
            outcome = None;
            settled = false;
            completing = true;
            poll = authorization.poll;
            submit = authorization.submit;
            cancel = authorization.cancel;
          };
        Ok
          {
            Auth_login.attempt_id;
            url = authorization.url;
            instructions = authorization.instructions;
            mode = "auto";
            paste = authorization.submit <> None;
            notice = authorization.notice;
            created_ms = created;
            expires_ms = expires;
          }
  in
  let find_attempt ~integration_id ~attempt_id =
    match Hashtbl.find_opt attempts attempt_id with
    | Some pending when pending.integration_id = integration_id -> Some pending
    | _ -> None
  in
  let oauth_status ~integration_id ~attempt_id =
    match find_attempt ~integration_id ~attempt_id with
    | None ->
        Error
          (Printf.sprintf "OAuth attempt not found: %s" attempt_id)
    | Some pending -> (
        match pending.outcome with
        | Some outcome -> Ok (settle pending outcome)
        | None ->
            if env.now_ms () >= pending.expires_ms then begin
              pending.cancel ();
              pending.outcome <- Some (Failed "Authorization expired");
              Ok Auth_login.Expired
            end
            else
              match pending.poll () with
              | None -> Ok Auth_login.Pending
              | Some outcome ->
                  pending.outcome <- Some outcome;
                  (* Attempt scope closes on settlement: a failed
                     callback must not leak its loopback listener
                     (fixed ports like DigitalOcean 1456). *)
                  pending.cancel ();
                  Ok (settle pending outcome))
  in
  let oauth_complete ~integration_id ~attempt_id ~code =
    match find_attempt ~integration_id ~attempt_id with
    | None ->
        Error (Printf.sprintf "OAuth attempt not found: %s" attempt_id)
    | Some pending -> (
        match pending.outcome with
        | Some _ -> Ok ()
        | None -> (
            match pending.submit with
            | Some submit -> submit code
            | None ->
                Error
                  (Printf.sprintf
                     "OAuth attempt does not accept a pasted redirect: %s"
                     attempt_id)))
  in
  let oauth_cancel ~integration_id ~attempt_id =
    match find_attempt ~integration_id ~attempt_id with
    | Some pending ->
        pending.cancel ();
        Hashtbl.remove attempts attempt_id
    | _ -> ()
  in
  let command_connect ~integration_id ~method_id =
    match env.command_of ~integration_id ~method_id with
    | Some (program :: _ as argv) when program <> "" -> (
        match spawn_command argv with
        | Error message -> Error message
        | Ok (pid, stdout_read, stderr_read) ->
            let attempt_id = "con_" ^ Message.Identifier.ascending () in
            let created = env.now_ms () in
            let stdout_buf = Buffer.create 256 in
            let stderr_buf = Buffer.create 256 in
            let exited = ref None in
            let drain fd buf =
              let chunk = Bytes.create 4096 in
              let rec loop () =
                match Unix.read fd chunk 0 (Bytes.length chunk) with
                | 0 -> ()
                | n ->
                    Buffer.add_subbytes buf chunk 0 n;
                    loop ()
                | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> ()
                | exception _ -> ()
              in
              loop ()
            in
            let pending =
              {
                command_integration_id = integration_id;
                command_label = None;
                command_expires_ms = created + attempt_lifetime_ms;
                command_outcome = None;
                command_message = "";
                command_poll =
                  (fun () ->
                    drain stdout_read stdout_buf;
                    drain stderr_read stderr_buf;
                    (match !exited with
                     | Some _ -> ()
                     | None -> (
                         match Unix.waitpid [ Unix.WNOHANG ] pid with
                         | 0, _ -> ()
                         | _, status -> exited := Some status
                         | exception _ -> exited := Some (Unix.WEXITED 127)));
                    match !exited with
                    | None -> ()
                    | Some status ->
                        drain stdout_read stdout_buf;
                        drain stderr_read stderr_buf;
                        (try Unix.close stdout_read with _ -> ());
                        (try Unix.close stderr_read with _ -> ());
                        ignore status);
                command_cancel =
                  (fun () ->
                    (try Unix.kill pid Sys.sigterm with _ -> ());
                    (try Unix.close stdout_read with _ -> ());
                    (try Unix.close stderr_read with _ -> ()));
              }
            in
            (* Outcome/message accessors close over the buffers; the
               record copy below shares mutable fields through [self]. *)
            let self = ref pending in
            let poll_with_outcome () =
              pending.command_poll ();
              (!self).command_message <- Buffer.contents stderr_buf;
              match !exited with
              | None -> ()
              | Some status ->
                  if (!self).command_outcome = None then
                    let exit_code =
                      match status with
                      | Unix.WEXITED code -> code
                      | Unix.WSIGNALED signal -> 128 + signal
                      | Unix.WSTOPPED signal -> 128 + signal
                    in
                    (!self).command_outcome <-
                      Some
                        (if exit_code <> 0 then
                           let message = trim (Buffer.contents stderr_buf) in
                           Failed
                             (if message <> "" then message
                              else
                                Printf.sprintf
                                  "Authentication command exited %d" exit_code)
                         else
                           let credential =
                             trim (Buffer.contents stdout_buf)
                           in
                           if credential = "" then
                             Failed
                               "Authentication command returned no credential"
                           else
                             Settled
                               ( None,
                                 Credential.Key
                                   { key = credential; metadata = None } ))
            in
            let pending = { pending with command_poll = poll_with_outcome } in
            self := pending;
            Hashtbl.replace command_attempts attempt_id pending;
            Ok
              {
                Auth_login.command_attempt_id = attempt_id;
                command_created_ms = created;
                command_expires_ms = created + attempt_lifetime_ms;
              })
    | _ ->
        Error
          (Printf.sprintf "Command method not found: %s/%s" integration_id
             method_id)
  in
  let find_command ~integration_id ~attempt_id =
    match Hashtbl.find_opt command_attempts attempt_id with
    | Some pending when pending.command_integration_id = integration_id ->
        Some pending
    | _ -> None
  in
  let command_status ~integration_id ~attempt_id =
    match find_command ~integration_id ~attempt_id with
    | None ->
        Error (Printf.sprintf "Command attempt not found: %s" attempt_id)
    | Some pending -> (
        pending.command_poll ();
        match pending.command_outcome with
        | Some (Settled (label, value)) -> (
            match
              env.save ~integration_id ~label value
            with
            | Ok () -> Ok Auth_login.Command_complete
            | Error message -> Ok (Auth_login.Command_failed message))
        | Some (Failed message) -> Ok (Auth_login.Command_failed message)
        | None ->
            if env.now_ms () >= pending.command_expires_ms then begin
              pending.command_cancel ();
              pending.command_outcome <- Some (Failed "Authentication expired");
              Ok Auth_login.Command_expired
            end
            else
              Ok
                (Auth_login.Command_pending
                   (if pending.command_message = "" then None
                    else Some pending.command_message)))
  in
  let command_cancel ~integration_id ~attempt_id =
    match find_command ~integration_id ~attempt_id with
    | Some pending when pending.command_outcome = None ->
        pending.command_cancel ();
        Hashtbl.remove command_attempts attempt_id
    | _ -> ()
  in
  {
    oauth_connect;
    oauth_status;
    oauth_complete;
    oauth_cancel;
    command_connect;
    command_status;
    command_cancel;
  }

(* --- generic OAuth refresh/revoke (integration.ts connection.resolve
   / connection.remove implementationFor dispatch) ---
   Registered implementations, mirroring each provider plugin:
   xai (device method; browser credentials were migrated to device),
   gitlab pkce, openai chatgpt-token-sharing, litellm browser,
   google-ai-plan google, opencode console device. github-copilot
   registers neither (its token has expires 0, never expiring).
   Revoke is best-effort on removal: failures are swallowed and the
   local credential is still removed (5s timeout in the original;
   transport timeout is the caller's). *)

let metadata_string metadata key =
  match metadata with
  | Some fields -> (
      match List.assoc_opt key fields with
      | Some (Json.String value) -> Some value
      | _ -> None)
  | None -> None

let xai_refresh env value =
  match value with
  | Credential.OAuth { method_id; refresh; metadata; _ } -> (
      match
        post_form env
          ~url:(Provider_plugins.Xai.issuer ^ "/token")
          ~headers:(form_headers env)
          [
            ("grant_type", "refresh_token");
            ("refresh_token", refresh);
            ("client_id", Provider_plugins.Xai.client_id);
          ]
      with
      | Error _ as error -> error
      | Ok response ->
          if response.status < 200 || response.status >= 300 then
            Error
              (Printf.sprintf "xAI request failed (%d)%s" response.status
                 (if response.body = "" then "" else ": " ^ response.body))
          else
            match json_of_body response.body with
            | Some json ->
                xai_credential env ~method_id json
                  ~current_refresh:(Some refresh) ~metadata
            | None -> Error "xAI token response is missing access_token")
  | _ -> Error "credential is not an OAuth credential"

let revoke_post env ~url ~headers fields ~failure =
  match post_form env ~url ~headers fields with
  | Error _ as error -> error
  | Ok response ->
      if response.status >= 200 && response.status < 300 then Ok ()
      else Error (failure response.status)

let xai_revoke env value =
  match value with
  | Credential.OAuth { refresh; _ } ->
      revoke_post env
        ~url:(Provider_plugins.Xai.issuer ^ "/revoke")
        ~headers:(form_headers env)
        [
          ("token", refresh);
          ("token_type_hint", "refresh_token");
          ("client_id", Provider_plugins.Xai.client_id);
        ]
        ~failure:(fun status ->
          Printf.sprintf "xAI revocation failed (%d)" status)
  | _ -> Ok ()

let gitlab_instance_url env metadata =
  match metadata_string metadata "instanceUrl" with
  | Some url when trim url <> "" -> trim url
  | _ -> (
      match env.getenv "GITLAB_INSTANCE_URL" with
      | Some url when trim url <> "" -> trim url
      | _ -> "https://gitlab.com")

let gitlab_client_id env metadata =
  match metadata_string metadata "clientID" with
  | Some client_id when trim client_id <> "" -> trim client_id
  | _ -> (
      match env.getenv "GITLAB_OAUTH_CLIENT_ID" with
      | Some client_id when trim client_id <> "" -> trim client_id
      | _ -> Provider_plugins.Gitlab.legacy_client_id)

let gitlab_refresh_failure detail client_id =
  Printf.sprintf
    "%s\n\nThe GitLab refresh token was revoked, expired, or issued to a \
     different OAuth application (%s). Sign in to GitLab again."
    detail (gitlab_describe_client client_id)

(* GitLab rotates the refresh token on every refresh; successes are
   retained 60s so a caller holding the pre-rotation credential joins
   the same exchange instead of spending the used token again
   (gitlab.ts singleFlight). *)
let gitlab_refresh_cache :
    (string, Credential.value * int) Hashtbl.t =
  Hashtbl.create 4

let gitlab_refresh env value =
  match value with
  | Credential.OAuth { refresh; metadata; _ } ->
      let instance_url = gitlab_instance_url env metadata in
      let client_id = gitlab_client_id env metadata in
      let key = instance_url ^ "\000" ^ refresh in
      Hashtbl.filter_map_inplace
        (fun _ (cached, until) ->
          if env.now_ms () < until then Some (cached, until) else None)
        gitlab_refresh_cache;
      (match Hashtbl.find_opt gitlab_refresh_cache key with
      | Some (cached, until) when env.now_ms () < until -> Ok cached
      | _ -> (
          match
            gitlab_exchange env ~instance_url ~client_id
              ~describe:gitlab_refresh_failure
              [
                ("grant_type", "refresh_token");
                ("refresh_token", refresh);
                ("redirect_uri", Provider_plugins.Gitlab.redirect_uri);
              ]
          with
          | Ok (_, credential) ->
              Hashtbl.replace gitlab_refresh_cache key
                (credential, env.now_ms () + 60_000);
              Ok credential
          | Error _ as error -> error))
  | _ -> Error "credential is not an OAuth credential"

let gitlab_revoke env value =
  match value with
  | Credential.OAuth { refresh; metadata; _ } ->
      revoke_post env
        ~url:(gitlab_instance_url env metadata ^ "/oauth/revoke")
        ~headers:
          [ ("Content-Type", "application/x-www-form-urlencoded") ]
        [
          ("token", refresh);
          ("token_type_hint", "refresh_token");
          ("client_id", gitlab_client_id env metadata);
        ]
        ~failure:(fun status ->
          Printf.sprintf "GitLab revocation failed: HTTP %d" status)
  | _ -> Ok ()

let chatgpt_refresh env value =
  match chatgpt_metadata (Some value) with
  | None ->
      Error
        "This ChatGPT connection has no registered client ID. Connect \
         again."
  | Some (client_id, _email) -> (
      match value with
      | Credential.OAuth { refresh; metadata; _ } -> (
          let headers =
            [
              ("Content-Type", "application/x-www-form-urlencoded");
              ("User-Agent", env.user_agent);
            ]
          in
          match
            post_form env ~url:Provider_plugins.Chatgpt.token_url ~headers
              [
                ("grant_type", "refresh_token");
                ("client_id", client_id);
                ("refresh_token", refresh);
                ("resource", Provider_plugins.Chatgpt.resource);
              ]
          with
          | Error _ as error -> error
          | Ok response ->
              if response.status < 200 || response.status >= 300 then
                let error, _ = oauth_error_fields response.body in
                if error = Some "invalid_grant" then begin
                  (* Remember the rejected client so a later sign-in
                     reconnects it (chatgpt.ts expiredClients). *)
                  let expired =
                    match
                      env.storage_get
                        Provider_plugins.Chatgpt.expired_storage_key
                    with
                    | Some (Json.Array items) ->
                        List.filter_map Json.as_string items
                    | _ -> []
                  in
                  if not (List.mem client_id expired) then
                    env.storage_set
                      Provider_plugins.Chatgpt.expired_storage_key
                      (Json.Array
                         (List.map
                            (fun id -> Json.String id)
                            (expired @ [ client_id ])));
                  Error
                    "This ChatGPT sign-in has expired or was revoked. \
                     Connect again."
                end
                else
                  Error (Printf.sprintf "Request failed: %d" response.status)
              else
                match json_of_body response.body with
                | Some json -> (
                    match
                      ( jstring json "access_token",
                        jstring json "refresh_token" )
                    with
                    | Some access, Some refresh
                      when access <> "" && refresh <> "" ->
                        let expires =
                          env.now_ms ()
                          + int_of_float
                              (Option.value (jfloat json "expires_in")
                                 ~default:3600.
                              *. 1000.)
                        in
                        (* chatgpt.ts rebuilds metadata on refresh:
                           clientID, scopes (new ?? old ?? []),
                           email when non-empty; other fields drop. *)
                        let old_scopes =
                          match metadata with
                          | Some fields -> (
                              match List.assoc_opt "scopes" fields with
                              | Some (Json.Array items) ->
                                  List.filter_map Json.as_string items
                              | _ -> [])
                          | None -> []
                        in
                        let scopes =
                          match jstring json "scope" with
                          | Some scope ->
                              scope |> String.split_on_char ' '
                              |> List.filter (fun s -> s <> "")
                          | None -> old_scopes
                        in
                        let email = metadata_string metadata "email" in
                        let metadata =
                          Some
                            ([ ("clientID", Json.String client_id);
                               ( "scopes",
                                 Json.Array
                                   (List.map
                                      (fun s -> Json.String s)
                                      scopes) ) ]
                            @
                            match email with
                            | Some email when email <> "" ->
                                [ ("email", Json.String email) ]
                            | _ -> [])
                        in
                        Ok
                          (oauth_credential
                             ~method_id:"chatgpt-token-sharing" ~refresh
                             ~access ~expires ~metadata)
                    | _ ->
                        Error
                          (Printf.sprintf "Request failed: %d"
                             response.status))
                | None ->
                    Error
                      (Printf.sprintf "Request failed: %d" response.status))
      | _ -> Error "credential is not an OAuth credential")

let chatgpt_revoke env value =
  match chatgpt_metadata (Some value) with
  | None -> Error "This ChatGPT connection has no registered client ID."
  | Some (client_id, _email) -> (
      match value with
      | Credential.OAuth { refresh; _ } ->
          revoke_post env ~url:Provider_plugins.Chatgpt.revoke_url
            ~headers:
              [
                ("Content-Type", "application/x-www-form-urlencoded");
                ("User-Agent", env.user_agent);
              ]
            [
              ("token", refresh);
              ("token_type_hint", "refresh_token");
              ("client_id", client_id);
            ]
            ~failure:(fun status ->
              Printf.sprintf "Revocation failed: %d" status)
      | _ -> Ok ())

let litellm_sign metadata =
  (* litellm.ts SignIn requires baseURL too; without it the
     credential is not a browser sign-in and must not renew/revoke. *)
  match
    ( metadata_string metadata "clientID",
      metadata_string metadata "tokenEndpoint",
      metadata_string metadata "revocationEndpoint",
      metadata_string metadata "resource",
      metadata_string metadata "baseURL" )
  with
  | Some client_id, Some token_endpoint, Some revocation_endpoint, Some resource,
    Some base_url
    when client_id <> "" && token_endpoint <> "" && revocation_endpoint <> ""
         && resource <> "" && base_url <> "" ->
      Some (client_id, token_endpoint, revocation_endpoint, resource)
  | _ -> None

let litellm_refresh env value =
  match value with
  | Credential.OAuth { refresh; metadata; _ } -> (
      match litellm_sign metadata with
      | None ->
          Error
            "LiteLLM refused to renew your sign-in (the sign-in is \
             missing its LiteLLM details). Sign in with LiteLLM again."
      | Some (client_id, token_endpoint, _revocation, resource) -> (
          match
            litellm_post env ~url:token_endpoint ~json:None
              ~form:
                (Some
                   [
                     ("grant_type", "refresh_token");
                     ("refresh_token", refresh);
                     ("client_id", client_id);
                     ("resource", resource);
                   ])
          with
          | Error message ->
              (* invalid_grant renewal refusal (litellm.ts
                 RenewalRefused); litellm_post surfaces the reason. *)
              if contains ~needle:"invalid_grant" message then
                Error
                  (Printf.sprintf
                     "LiteLLM refused to renew your sign-in (%s). Sign \
                      in with LiteLLM again."
                     message)
              else Error message
          | Ok response -> (
              match json_of_body response.body with
              | Some json -> (
                  match
                    ( jstring json "access_token",
                      jstring json "refresh_token",
                      jint json "expires_in" )
                  with
                  | Some access, Some refresh, Some expires_in
                    when access <> "" && refresh <> "" && expires_in > 0 ->
                      let fields =
                        Option.value metadata ~default:[]
                      in
                      let fields =
                        match jstring json "user_id" with
                        | Some user_id when user_id <> "" ->
                            List.filter
                              (fun (name, _) -> name <> "userID")
                              fields
                            @ [ ("userID", Json.String user_id) ]
                        | _ -> fields
                      in
                      let fields =
                        match jstring json "team_id" with
                        | Some team_id when team_id <> "" ->
                            List.filter
                              (fun (name, _) -> name <> "teamID")
                              fields
                            @ [ ("teamID", Json.String team_id) ]
                        | _ -> fields
                      in
                      Ok
                        (oauth_credential ~method_id:"browser" ~refresh
                           ~access
                           ~expires:(env.now_ms () + (expires_in * 1000))
                           ~metadata:(Some fields))
                  | _ ->
                      Error
                        "LiteLLM refused the sign-in: invalid token \
                         response")
              | None ->
                  Error
                    "LiteLLM refused the sign-in: invalid token response")))
  | _ -> Error "credential is not an OAuth credential"

let litellm_revoke env value =
  match value with
  | Credential.OAuth { refresh; metadata; _ } -> (
      match litellm_sign metadata with
      | None -> Ok ()
      | Some (client_id, _token, revocation_endpoint, _resource) -> (
          match
            litellm_post env ~url:revocation_endpoint ~json:None
              ~form:
                (Some
                   [
                     ("token", refresh);
                     ("token_type_hint", "refresh_token");
                     ("client_id", client_id);
                   ])
          with
          | Ok _ -> Ok ()
          | Error _ as error -> error))
  | _ -> Ok ()

let google_revoke env value =
  match value with
  | Credential.OAuth { refresh; _ } -> (
      match
        post_form env ~url:"https://oauth2.googleapis.com/revoke"
          ~headers:
            [ ("Content-Type", "application/x-www-form-urlencoded") ]
          [ ("token", refresh) ]
      with
      | Error _ as error -> error
      | Ok response ->
          if response.status = 200 then Ok ()
          else
            Error
              (Printf.sprintf "Google revoke failed: HTTP %d"
                 response.status))
  | _ -> Ok ()

let console_refresh env value =
  match value with
  | Credential.OAuth { method_id; refresh; metadata; _ } -> (
      let server =
        Connect.console_server (Option.value metadata ~default:[])
      in
      let url, body =
        Connect.console_refresh_request ~server ~refresh
      in
      match post_json env ~url ~headers:(json_headers env) body with
      | Error _ as error -> error
      | Ok response ->
          if response.status = 400 then
            let error, _ = oauth_error_fields response.body in
            if error = Some "invalid_grant" then
              Error (Connect.console_signed_out_message ^ ".")
            else
              Error (Printf.sprintf "Request failed: %d" response.status)
          else if response.status < 200 || response.status >= 300 then
            Error (Printf.sprintf "Request failed: %d" response.status)
          else
            match json_of_body response.body with
            | Some json -> (
                match
                  ( jstring json "access_token",
                    jstring json "refresh_token",
                    jint json "expires_in" )
                with
                | Some access, Some refresh, Some expires_in ->
                    let metadata =
                      Connect.console_refresh_metadata
                        ~metadata:(Option.value metadata ~default:[])
                        ~org_id:(jstring json "org_id")
                    in
                    Ok
                      (oauth_credential ~method_id ~refresh ~access
                         ~expires:(env.now_ms () + (expires_in * 1000))
                         ~metadata:(metadata_of metadata))
                | _ ->
                    Error
                      (Printf.sprintf "Request failed: %d" response.status))
            | None ->
                Error (Printf.sprintf "Request failed: %d" response.status))
  | _ -> Error "credential is not an OAuth credential"

let console_revoke env value =
  match value with
  | Credential.OAuth { refresh; metadata; _ } ->
      let server =
        Connect.console_server (Option.value metadata ~default:[])
      in
      let url, fields = Connect.console_revoke_request ~server ~refresh in
      revoke_post env ~url
        ~headers:[ ("Content-Type", "application/x-www-form-urlencoded") ]
        fields
        ~failure:(fun status ->
          Printf.sprintf "Request failed: %d" status)
  | _ -> Ok ()

(* implementationFor: refresh/revoke by (integrationID, methodID).
   None means no implementation registered, as in the original. *)
let snowflake_refresh env value =
  match value with
  | Credential.OAuth { refresh; metadata; _ } ->
      (* Env-token override must work even when the saved OAuth
         login has expired (snowflake-cortex.ts refresh wrapper). *)
      let env_token =
        match env.getenv "SNOWFLAKE_CORTEX_TOKEN" with
        | Some token when trim token <> "" -> true
        | _ -> (
            match env.getenv "SNOWFLAKE_CORTEX_PAT" with
            | Some token when trim token <> "" -> true
            | _ -> false)
      in
      if env_token then Ok value
      else
        let account =
          snowflake_normalize_account
            (Option.value (metadata_string metadata "account") ~default:"")
        in
        (match
           snowflake_token env ~account
             [ ("grant_type", "refresh_token"); ("refresh_token", refresh) ]
         with
        | Ok (_, credential) -> Ok credential
        | Error _ as error -> error)
  | _ -> Error "credential is not an OAuth credential"

let poe_refresh env value =
  match value with
  | Credential.OAuth { expires; _ } ->
      if expires > env.now_ms () then Ok value
      else Error Provider_plugins.Poe.refresh_error
  | _ -> Error "credential is not an OAuth credential"

let digitalocean_revoke env value =
  match value with
  | Credential.OAuth { access; _ } ->
      revoke_post env
        ~url:"https://cloud.digitalocean.com/v1/oauth/revoke"
        ~headers:
          [
            ("Authorization", "Bearer " ^ access);
            ("Content-Type", "application/x-www-form-urlencoded");
          ]
        [ ("token", access) ]
        ~failure:(fun _ -> "DigitalOcean revocation failed")
  | _ -> Ok ()

let openai_legacy_refresh env value =
  match value with
  | Credential.OAuth { method_id; refresh; metadata; _ } -> (
      match
        post_form env ~url:(openai_issuer ^ "/oauth/token")
          ~headers:
            [
              ("Content-Type", "application/x-www-form-urlencoded");
              ("User-Agent", env.user_agent);
            ]
          [
            ("grant_type", "refresh_token");
            ("refresh_token", refresh);
            ("client_id", openai_client_id);
          ]
      with
      | Error _ as error -> error
      | Ok response ->
          if response.status < 200 || response.status >= 300 then
            Error (Printf.sprintf "Request failed: %d" response.status)
          else
            match json_of_body response.body with
            | Some json -> (
                match openai_credential env ~method_id json with
                | Ok (Credential.OAuth next) ->
                    (* Keep old metadata when the refreshed token
                       carries no accountID (openai.ts refresh). *)
                    Ok
                      (Credential.OAuth
                         {
                           next with
                           metadata =
                             (match next.metadata with
                              | Some _ as metadata -> metadata
                              | None -> metadata);
                         })
                | Ok _ as ok -> ok
                | Error _ as error -> error)
            | None ->
                Error (Printf.sprintf "Request failed: %d" response.status))
  | _ -> Error "credential is not an OAuth credential"

let refresh_impl env ~integration_id value =
  match (integration_id, value) with
  | "xai", Credential.OAuth { method_id = "device" | "browser"; _ } ->
      Some (xai_refresh env value)
  | "gitlab", Credential.OAuth { method_id = "pkce"; _ } ->
      Some (gitlab_refresh env value)
  | "openai", Credential.OAuth { method_id = "chatgpt-token-sharing"; _ } ->
      Some (chatgpt_refresh env value)
  | "openai",
    Credential.OAuth
      { method_id = ("chatgpt-browser" | "chatgpt-headless"); _ } ->
      Some (openai_legacy_refresh env value)
  | "litellm", Credential.OAuth { method_id = "browser"; _ } ->
      Some (litellm_refresh env value)
  | "google-ai-plan", Credential.OAuth { method_id = "google"; _ } ->
      Some (google_refresh env value)
  | "opencode", Credential.OAuth { method_id = "device"; _ } ->
      Some (console_refresh env value)
  | "snowflake-cortex", Credential.OAuth { method_id = "browser"; _ } ->
      Some (snowflake_refresh env value)
  | "poe", Credential.OAuth { method_id = "browser"; _ } ->
      Some (poe_refresh env value)
  | _ -> None

let revoke_impl env ~integration_id value =
  match (integration_id, value) with
  | "xai", Credential.OAuth { method_id = "device" | "browser"; _ } ->
      Some (xai_revoke env value)
  | "gitlab", Credential.OAuth { method_id = "pkce"; _ } ->
      Some (gitlab_revoke env value)
  | "openai", Credential.OAuth { method_id = "chatgpt-token-sharing"; _ } ->
      Some (chatgpt_revoke env value)
  | "litellm", Credential.OAuth { method_id = "browser"; _ } ->
      Some (litellm_revoke env value)
  | "google-ai-plan", Credential.OAuth { method_id = "google"; _ } ->
      Some (google_revoke env value)
  | "opencode", Credential.OAuth { method_id = "device"; _ } ->
      Some (console_revoke env value)
  | "digitalocean", Credential.OAuth { method_id = "browser"; _ } ->
      Some (digitalocean_revoke env value)
  | _ -> None

(* connection.resolve: refresh only when an implementation exists and
   the token is expiring, through the credential refresh lock. *)
let resolve_credential env store ?lock_dir ~id () =
  match Credential.get store id with
  | None -> Ok None
  | Some entry ->
      Oauth_refresh.resolve store ?lock_dir
        ~now_ms:(fun () -> env.now_ms ())
        ~id
        ~refresh_impl:
          (match entry.Credential.value with
          | Credential.OAuth { method_id; _ } ->
              if
                not
                  (List.mem (entry.integration_id, method_id)
                     [
                       ("xai", "device");
                       ("xai", "browser");
                       ("gitlab", "pkce");
                       ("openai", "chatgpt-token-sharing");
                       ("openai", "chatgpt-browser");
                       ("openai", "chatgpt-headless");
                       ("litellm", "browser");
                       ("google-ai-plan", "google");
                       ("opencode", "device");
                       ("snowflake-cortex", "browser");
                       ("poe", "browser");
                     ])
              then None
              else
                Some
                  (fun current ->
                    match
                      refresh_impl env
                        ~integration_id:entry.integration_id current
                    with
                    | Some result -> result
                    | None -> Ok current)
          | _ -> None)
        ()

(* connection.remove: revoke first (best-effort), then remove local. *)
let remove_credential env store ~id =
  (match Credential.get store id with
  | Some entry -> (
      match entry.Credential.value with
      | Credential.OAuth _ as value ->
          ignore (revoke_impl env ~integration_id:entry.integration_id value)
      | _ -> ())
  | None -> ());
  Credential.remove store id

(* Http_engine transport shared by the CLI and server executors:
   status, headers and body from one request; proxy CONNECT / 1xx
   header blocks are skipped. Body goes over stdin, never argv.
   No redirects (LiteLLM posts must not replay codes). *)
let curl_transport (request : http_request) =
  let curl_argv _config =
    [ "curl"; "-sS"; "-i"; "--max-time"; "30"; "-X"; request.meth;
      request.url ]
    @ List.concat_map (fun (k, v) -> [ "-H"; k ^ ": " ^ v ]) request.headers
    @ (if request.body = "" then
         (* Bodyless POST/PUT/PATCH sends Content-Length: 0 like
            fetch (2.6.1 #72112); curl -X POST alone sends none. *)
         match String.uppercase_ascii request.meth with
         | "POST" | "PUT" | "PATCH" -> [ "-H"; "content-length: 0" ]
         | _ -> []
       else [ "--data-binary"; "@-" ])
  in
  match
    Http_engine.request ~method_:request.meth ~url:request.url
      ~headers:request.headers
      ~body:(if request.body = "" then None else Some request.body)
      ~redirects:0 ~curl_argv
      ~deadline:(Unix.gettimeofday () +. 30.0)
      ()
  with
  | Error _ -> Error "request failed"
  | Ok collected -> (
      match collected.status with
      | Unix.WEXITED 0 ->
          let text = collected.raw in
           let rec split_blocks text =
             let rec find i =
               if i + 3 < String.length text
                  && String.sub text i 4 = "\r\n\r\n"
               then Some i
               else if i < String.length text then find (i + 1)
               else None
             in
             match find 0 with
             | None -> (text, "")
             | Some i ->
                 let head = String.sub text 0 i in
                 let rest =
                   String.sub text (i + 4) (String.length text - i - 4)
                 in
                 let first =
                   match String.split_on_char '\n' head with
                   | line :: _ -> trim line
                   | [] -> ""
                 in
                 if
                   String.length first > 12
                   && String.sub first 0 12 = "HTTP/1.1 200"
                   && String.length rest > 5
                   && String.sub rest 0 5 = "HTTP/"
                 then split_blocks rest
                 else (head, rest)
           in
           let head, body = split_blocks text in
           let lines = String.split_on_char '\n' head in
           let status =
             match lines with
             | first :: _ -> (
                 match String.split_on_char ' ' (trim first) with
                 | _ :: code :: _ ->
                     Option.value (int_of_string_opt code) ~default:0
                 | _ -> 0)
             | [] -> 0
           in
           let headers =
             List.filter_map
               (fun line ->
                 match String.index_opt line ':' with
                 | Some i ->
                     Some
                       ( trim (String.sub line 0 i),
                         trim
                           (String.sub line (i + 1)
                              (String.length line - i - 1)) )
                 | None -> None)
               (match lines with _ :: rest -> rest | [] -> [])
           in
           Ok { status; headers; body }
       | _ -> Error "request failed")
