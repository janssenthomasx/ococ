(* Differential oracle for the oauth_exec crate. Mirrors
   oauth_exec_harness.sla line for line: same scenarios, same
   printed lines, same normalization (generated
   state/nonce/verifier/challenge/host-id/port/client-secret
   masked, PKCE recomputed, DPoP signatures verified).

   Usage: oauth_exec_oracle <scenario-id>
   Env: FIXDIR (store/lock scratch), OE_RSA_PEM (test key),
        OE_FAKEBIN (dir with fake curl), OE_CURL_LOG (prefix). *)

let now0 = 1_700_000_000_000

let ln name value = Printf.printf "%s=%s\n%!" name value
let section name = Printf.printf "## %s\n%!" name
let bstr b = if b then "true" else "false"
let istr = string_of_int

let delta v = if v = 0 then "0" else "+" ^ string_of_int (v - now0)

let replace_all s needle repl =
  if needle = "" then s
  else
    let ln_ = String.length needle and ls = String.length s in
    let buf = Buffer.create ls in
    let rec go i =
      if i >= ls then ()
      else if i + ln_ <= ls && String.sub s i ln_ = needle then begin
        Buffer.add_string buf repl;
        go (i + ln_)
      end
      else begin
        Buffer.add_char buf s.[i];
        go (i + 1)
      end
    in
    go 0;
    Buffer.contents buf

let contains ~needle haystack =
  let ln_ = String.length needle and lh = String.length haystack in
  let rec go i =
    i + ln_ <= lh && (String.sub haystack i ln_ = needle || go (i + 1))
  in
  ln_ = 0 || go 0

(* --- oracle state (mirrors the SLA harness env) --- *)

type step = {
  status : int;
  headers : (string * string) list;
  body : string;
  err : string option;
  jwt_kid : string;
  jwt_claims : string;
  advance_ms : int;
  mutate : bool;
  mutate_id : string;
  mutate_access : string;
  mutate_refresh : string;
}

let step_ok status headers body =
  { status; headers; body; err = None; jwt_kid = ""; jwt_claims = "";
    advance_ms = 0; mutate = false; mutate_id = ""; mutate_access = "";
    mutate_refresh = "" }

let step_err msg = { (step_ok 0 [] "") with err = Some msg }

let step_jwt status headers body kid claims =
  { (step_ok status headers body) with jwt_kid = kid; jwt_claims = claims }

type ostate = {
  now : int ref;
  sleeps : int list ref;
  requests : Oauth_exec.http_request list ref;
  steps : step Queue.t;
  saved : (string * string option * Credential.value) list ref;
  save_steps : (unit, string) result Queue.t;
  storage : (string * Json.t) list ref;
  active : (string * Credential.value) list ref;
  commands : (string * string * string list) list ref;
  getenv_pairs : (string * string) list ref;
  litellm_base_url : string option ref;
  responses : (int * string * string) list ref;
  cmd_log : string list ref;
  curl_log : string list ref;
  (* captured generated values for masking/template expansion *)
  gen_state : string ref;
  gen_nonce : string ref;
  gen_verifier : string ref;
  gen_challenge : string ref;
  gen_host_id : string ref;
  ports : int list ref;
  store : Credential.store;
  fixdir : string;
}

let fixdir () =
  match Sys.getenv_opt "FIXDIR" with Some d -> d | None -> "/tmp"

let new_state () =
  {
    now = ref now0;
    sleeps = ref [];
    requests = ref [];
    steps = Queue.create ();
    saved = ref [];
    save_steps = Queue.create ();
    storage = ref [];
    active = ref [];
    commands = ref [];
    getenv_pairs = ref [];
    litellm_base_url = ref None;
    responses = ref [];
    cmd_log = ref [];
    curl_log = ref [];
    gen_state = ref "";
    gen_nonce = ref "";
    gen_verifier = ref "";
    gen_challenge = ref "";
    gen_host_id = ref "";
    ports = ref [];
    store = Credential.create_store ();
    fixdir = fixdir ();
  }

let push_step st s = Queue.add s st.steps

let mask_verifier_runs s =
  let needle = "code_verifier=" in
  let nl = String.length needle and ls = String.length s in
  let buf = Buffer.create ls in
  let is_b64 c =
    (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')
    || (c >= '0' && c <= '9') || c = '-' || c = '_'
  in
  let rec go i =
    if i >= ls then ()
    else if i + nl <= ls && String.sub s i nl = needle then begin
      Buffer.add_string buf needle;
      let j = ref (i + nl) in
      while !j < ls && is_b64 s.[!j] do
        incr j
      done;
      if !j > i + nl then Buffer.add_string buf "{verifier}";
      go !j
    end
    else begin
      Buffer.add_char buf s.[i];
      go (i + 1)
    end
  in
  go 0;
  Buffer.contents buf

let mask st s =
  let out = ref s in
  let rep gen tag =
    if !gen <> "" then out := replace_all !out !gen tag
  in
  rep st.gen_state "{state}";
  rep st.gen_nonce "{nonce}";
  rep st.gen_verifier "{verifier}";
  out := mask_verifier_runs !out;
  rep st.gen_challenge "{challenge}";
  rep st.gen_host_id "{host_id}";
  if !(st.gen_host_id) <> "" then
    out :=
      replace_all !out
        (replace_all !(st.gen_host_id) ":" "%3A")
        "{host_id}";
  out := replace_all !out Oauth_exec.google_client_secret "{secret}";
  List.iter
    (fun port ->
      let p = string_of_int port in
      out := replace_all !out (":" ^ p ^ "/") ":{port}/";
      out := replace_all !out ("%3A" ^ p ^ "%2F") "%3A{port}%2F";
      out := replace_all !out (":" ^ p ^ "\"") ":{port}\"")
    !(st.ports);
  !out

(* --- JWT minting (RS256 via the shared test key) --- *)

let rsa_pem () =
  match Sys.getenv_opt "OE_RSA_PEM" with
  | Some p -> p
  | None -> "test_rsa.pem"

let run_capture argv stdin_text =
  let in_r, in_w = Unix.pipe ~cloexec:true () in
  let out_r, out_w = Unix.pipe ~cloexec:true () in
  let pid =
    Unix.create_process argv.(0) argv in_r out_w Unix.stderr
  in
  Unix.close in_r;
  Unix.close out_w;
  (try
     let _ =
       Unix.write_substring in_w stdin_text 0 (String.length stdin_text)
     in
     ()
   with _ -> ());
  Unix.close in_w;
  let buf = Buffer.create 4096 in
  let chunk = Bytes.create 4096 in
  let rec drain () =
    match Unix.read out_r chunk 0 (Bytes.length chunk) with
    | 0 -> ()
    | n ->
        Buffer.add_subbytes buf chunk 0 n;
        drain ()
  in
  drain ();
  Unix.close out_r;
  let _, status = Unix.waitpid [] pid in
  (Buffer.contents buf, status)

let rsa_sign signing =
  let out, _ =
    run_capture
      [| "openssl"; "dgst"; "-sha256"; "-sign"; rsa_pem (); "-binary" |]
      signing
  in
  out

let rsa_modulus_b64 () =
  let out, _ =
    run_capture
      [| "openssl"; "rsa"; "-in"; rsa_pem (); "-modulus"; "-noout" |] ""
  in
  let hex =
    let t = String.trim out in
    if String.length t > 8 && String.sub t 0 8 = "Modulus=" then
      String.sub t 8 (String.length t - 8)
    else t
  in
  let bytes =
    let buf = Buffer.create (String.length hex / 2) in
    let hexv c =
      match c with
      | '0' .. '9' -> Char.code c - Char.code '0'
      | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
      | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
      | _ -> 0
    in
    let i = ref 0 in
    while !i + 1 < String.length hex do
      Buffer.add_char buf
        (Char.chr ((hexv hex.[!i] * 16) + hexv hex.[!i + 1]));
      i := !i + 2
    done;
    Buffer.contents buf
  in
  Mcp_remote.base64url bytes

let jwks_json kid =
  Printf.sprintf
    "{\"keys\":[{\"kty\":\"RSA\",\"kid\":\"%s\",\"use\":\"sig\",\"alg\":\"RS256\",\"n\":\"%s\",\"e\":\"AQAB\"}]}"
    kid (rsa_modulus_b64 ())

let mint_jwt_rs256 kid claims =
  let header =
    Printf.sprintf "{\"alg\":\"RS256\",\"typ\":\"JWT\",\"kid\":\"%s\"}" kid
  in
  let signing =
    Mcp_remote.base64url header ^ "." ^ Mcp_remote.base64url claims
  in
  signing ^ "." ^ Mcp_remote.base64url (rsa_sign signing)

let mint_jwt_plain claims =
  Mcp_remote.base64url "{\"alg\":\"none\"}"
  ^ "." ^ Mcp_remote.base64url claims ^ "."

let expand_template st step body =
  let out = ref body in
  let rep tag value = out := replace_all !out tag value in
  rep "{state}" !(st.gen_state);
  rep "{nonce}" !(st.gen_nonce);
  rep "{verifier}" !(st.gen_verifier);
  rep "{challenge}" !(st.gen_challenge);
  rep "{host_id}" !(st.gen_host_id);
  rep "{client_id}" Oauth_exec.google_client_id;
  if contains ~needle:"{jwt_plain}" !out then begin
    let claims =
      let c = ref step.jwt_claims in
      c := replace_all !c "{nonce}" !(st.gen_nonce);
      c := replace_all !c "{client_id}" Oauth_exec.google_client_id;
      !c
    in
    rep "{jwt_plain}" (mint_jwt_plain claims)
  end;
  if contains ~needle:"{jwt}" !out then begin
    let claims =
      let c = ref step.jwt_claims in
      c := replace_all !c "{nonce}" !(st.gen_nonce);
      c := replace_all !c "{client_id}" Oauth_exec.google_client_id;
      !c
    in
    rep "{jwt}" (mint_jwt_rs256 step.jwt_kid claims)
  end;
  if contains ~needle:"{jwks}" !out then
    rep "{jwks}" (jwks_json step.jwt_kid);
  !out

(* --- env --- *)

let make_env st : Oauth_exec.env =
  {
    transport =
      (fun request ->
        st.requests := !(st.requests) @ [ request ];
        (* capture loopback ports named in request bodies (e.g.
           LiteLLM registration redirect_uris before connect
           completes) *)
        (let scan text =
           let needle = "127.0.0.1:" in
           let nl = String.length needle and ls = String.length text in
           let rec go i =
             if i + nl <= ls then
               if String.sub text i nl = needle then begin
                 let j = ref (i + nl) in
                 while
                   !j < ls && text.[!j] >= '0' && text.[!j] <= '9'
                 do
                   incr j
                 done;
                 (match
                    int_of_string_opt
                      (String.sub text (i + nl) (!j - i - nl))
                  with
                 | Some p ->
                     if not (List.mem p !(st.ports)) then
                       st.ports := !(st.ports) @ [ p ]
                 | None -> ());
                 go !j
               end
               else go (i + 1)
           in
           go 0
         in
         scan request.body;
         scan request.url);
        (* capture the PKCE verifier when it appears *)
        (match
           Oauth_exec.param
             (Oauth_exec.query_params ("x?" ^ request.body))
             "code_verifier"
         with
        | Some v -> st.gen_verifier := v
        | None -> ());
        if Queue.is_empty st.steps then Error "no scripted step"
        else
          let step = Queue.pop st.steps in
          if step.advance_ms <> 0 then begin
            st.now := !(st.now) + step.advance_ms;
            Unix.sleepf (float_of_int step.advance_ms /. 1000.)
          end;
          if step.mutate then begin
            match Credential.get st.store step.mutate_id with
            | Some entry -> (
                match entry.Credential.value with
                | Credential.OAuth o ->
                    ignore
                      (Credential.update st.store step.mutate_id
                         ~value:
                           (Credential.OAuth
                              { o with
                                access = step.mutate_access;
                                refresh = step.mutate_refresh
                              })
                         ())
                | _ -> ())
            | None -> ()
          end;
          match step.err with
          | Some msg -> Error msg
          | None ->
              Ok
                {
                  Oauth_exec.status = step.status;
                  headers = step.headers;
                  body = expand_template st step step.body;
                });
    user_agent = "opencode/latest/2.5.1/cli";
    now_ms = (fun () -> !(st.now));
    sleep_ms =
      (fun ms ->
        st.sleeps := !(st.sleeps) @ [ ms ];
        st.now := !(st.now) + ms);
    getenv = (fun name -> List.assoc_opt name !(st.getenv_pairs));
    save =
      (fun ~integration_id ~label value ->
        if Queue.is_empty st.save_steps then begin
          st.saved := !(st.saved) @ [ (integration_id, label, value) ];
          Ok ()
        end
        else
          match Queue.pop st.save_steps with
          | Ok () ->
              st.saved := !(st.saved) @ [ (integration_id, label, value) ];
              Ok ()
          | Error msg -> Error msg);
    storage_get = (fun key -> List.assoc_opt key !(st.storage));
    storage_set =
      (fun key value ->
        let rec replace = function
          | [] -> [ (key, value) ]
          | (k, _) :: rest when k = key -> (key, value) :: rest
          | kv :: rest -> kv :: replace rest
        in
        st.storage := replace !(st.storage));
    active_credential =
      (fun integration_id -> List.assoc_opt integration_id !(st.active));
    command_of =
      (fun ~integration_id ~method_id ->
        let rec find = function
          | [] -> None
          | (i, m, argv) :: _ when i = integration_id && m = method_id ->
              Some argv
          | _ :: rest -> find rest
        in
        find !(st.commands));
    litellm_base_url = !(st.litellm_base_url);
  }

(* --- printing --- *)

let opt_str = function Some v -> "some:" ^ v | None -> "none"
let opt_i64 = function Some v -> "some:" ^ string_of_int v | None -> "none"

let show_meta st metadata =
  match metadata with
  | None -> "-"
  | Some fields ->
      let out = ref (Json.to_string (Json.Object fields)) in
      (match List.assoc_opt "dpopKey" fields with
      | Some (Json.Object kfields) ->
          List.iter
            (fun key ->
              match List.assoc_opt key kfields with
              | Some (Json.String v) ->
                  out :=
                    replace_all !out v
                      (Printf.sprintf "{%s%d}" key (String.length v))
              | _ -> ())
            [ "x"; "y"; "d" ]
      | _ -> ());
      mask st !out

let show_cred st value =
  match value with
  | Credential.Key { key; metadata } ->
      Printf.sprintf "key(%s,%s)" key (show_meta st metadata)
  | Credential.External { method_id; metadata } ->
      Printf.sprintf "external(%s,%s)" method_id (show_meta st metadata)
  | Credential.OAuth { method_id; refresh; access; expires; metadata } ->
      Printf.sprintf "oauth(%s,%s,%s,%s,%s)" method_id refresh access
        (delta expires) (show_meta st metadata)

let capture_from_url st url =
  let params = Oauth_exec.query_params url in
  (match Oauth_exec.param params "state" with
  | Some v -> st.gen_state := v
  | None -> ());
  (match Oauth_exec.param params "nonce" with
  | Some v -> st.gen_nonce := v
  | None -> ());
  (match Oauth_exec.param params "code_challenge" with
  | Some v -> st.gen_challenge := v
  | None -> ());
  (match Oauth_exec.param params "redirect_uri" with
  | Some uri -> (
      (* port from redirect_uri *)
      let rec find_port i =
        if i + 1 >= String.length uri then None
        else if uri.[i] = ':' && uri.[i + 1] >= '0' && uri.[i + 1] <= '9'
        then
          let j = ref (i + 1) in
          while
            !j < String.length uri && uri.[!j] >= '0' && uri.[!j] <= '9'
          do
            incr j
          done;
          int_of_string_opt (String.sub uri (i + 1) (!j - i - 1))
        else find_port (i + 1)
      in
      match find_port 0 with
      | Some p -> st.ports := !(st.ports) @ [ p ]
      | None -> ())
  | None -> ());
  match List.assoc_opt "chatgpt-agent-host-id" !(st.storage) with
  | Some (Json.String v) -> st.gen_host_id := v
  | _ -> ()

let show_attempt st result =
  match result with
  | Error msg ->
      ln "connect" (Printf.sprintf "err:%s|raised=false" msg)
  | Ok attempt ->
      capture_from_url st attempt.Auth_login.url;
      ln "connect" "ok";
      ln "attempt.id"
        (Printf.sprintf "len%d|prefix=%s"
           (String.length attempt.Auth_login.attempt_id)
           (String.sub attempt.Auth_login.attempt_id 0 4));
      ln "attempt.url" (mask st attempt.Auth_login.url);
      ln "attempt.instructions" (mask st attempt.Auth_login.instructions);
      ln "attempt.mode" attempt.Auth_login.mode;
      ln "attempt.paste" (bstr attempt.Auth_login.paste);
      ln "attempt.notice"
        (Printf.sprintf "%s:%s"
           (bstr (attempt.Auth_login.notice <> None))
           (mask st (Option.value attempt.Auth_login.notice ~default:"")));
      ln "attempt.created" (delta attempt.Auth_login.created_ms);
      ln "attempt.expires" (delta attempt.Auth_login.expires_ms)

let status_str = function
  | Auth_login.Pending -> "pending"
  | Auth_login.Complete -> "complete"
  | Auth_login.Failed msg -> "failed:" ^ msg
  | Auth_login.Expired -> "expired"

let cmd_status_str = function
  | Auth_login.Command_pending (Some msg) -> "pending:" ^ msg
  | Auth_login.Command_pending None -> "pending"
  | Auth_login.Command_complete -> "complete"
  | Auth_login.Command_failed msg -> "failed:" ^ msg
  | Auth_login.Command_expired -> "expired"

(* DPoP proof display: verify the ES256 signature with openssl. *)

let ec_pubkey_pem x_b64 y_b64 =
  let x = Oauth_exec.base64url_decode x_b64 in
  let y = Oauth_exec.base64url_decode y_b64 in
  let der =
    let spki_prefix =
      "\x30\x59\x30\x13\x06\x07\x2a\x86\x48\xce\x3d\x02\x01\x06\x08\x2a\x86\x48\xce\x3d\x03\x01\x07\x03\x42\x00\x04"
    in
    spki_prefix ^ x ^ y
  in
  Oauth_exec.pem_of_der "PUBLIC KEY" der

let der_of_raw_sig raw =
  if String.length raw <> 64 then ""
  else
    let int_der bytes =
      let b = ref bytes in
      while String.length !b > 1 && !b.[0] = '\x00' do
        b := String.sub !b 1 (String.length !b - 1)
      done;
      let body =
        if Char.code !b.[0] >= 0x80 then "\x00" ^ !b else !b
      in
      Oauth_exec.der_tlv 0x02 body
    in
    Oauth_exec.der_tlv 0x30
      (int_der (String.sub raw 0 32) ^ int_der (String.sub raw 32 32))

let ecdsa_verify x y signing sig_raw =
  let pem = ec_pubkey_pem x y in
  let pub_path = Filename.temp_file "oe_pub" ".pem" in
  let sig_path = Filename.temp_file "oe_sig" ".bin" in
  let oc = open_out_bin pub_path in
  output_string oc pem;
  close_out oc;
  let oc = open_out_bin sig_path in
  output_string oc (der_of_raw_sig sig_raw);
  close_out oc;
  let out, status =
    run_capture
      [| "openssl"; "dgst"; "-sha256"; "-verify"; pub_path; "-signature";
         sig_path |]
      signing
  in
  ignore out;
  status = Unix.WEXITED 0

let show_proof proof =
  match String.split_on_char '.' proof with
  | [ h; c; s ] -> (
      let header = Oauth_exec.jwt_claims (h ^ "." ^ c ^ "." ^ s) in
      ignore header;
      let header_json =
        match Json.parse (Oauth_exec.base64url_decode h) with
        | Ok j -> j
        | Error _ -> Json.Null
      in
      let claims_json =
        match Json.parse (Oauth_exec.base64url_decode c) with
        | Ok j -> j
        | Error _ -> Json.Null
      in
      let jstring json key =
        match json with
        | Json.Object fields -> (
            match List.assoc_opt key fields with
            | Some (Json.String v) -> Some v
            | _ -> None)
        | _ -> None
      in
      let jwk =
        match header_json with
        | Json.Object fields -> (
            match List.assoc_opt "jwk" fields with
            | Some j -> j
            | None -> Json.Null)
        | _ -> Json.Null
      in
      let x = Option.value (jstring jwk "x") ~default:"" in
      let y = Option.value (jstring jwk "y") ~default:"" in
      let valid =
        ecdsa_verify x y (h ^ "." ^ c) (Oauth_exec.base64url_decode s)
      in
      let jti = Option.value (jstring claims_json "jti") ~default:"" in
      let jti_show =
        if String.length jti = 43 then jti
        else Printf.sprintf "{jti%d}" (String.length jti)
      in
      let htu = Option.value (jstring claims_json "htu") ~default:"" in
      let iat =
        match claims_json with
        | Json.Object fields -> (
            match List.assoc_opt "iat" fields with
            | Some (Json.Number raw) -> (
                match int_of_string_opt raw with
                | Some v -> v
                | None -> 0)
            | _ -> 0)
        | _ -> 0
      in
      let nonce =
        Option.value (jstring claims_json "nonce") ~default:"-"
      in
      Printf.sprintf "dpop[x=%d,y=%d,jti=%s,htu=%s,iat=%d,nonce=%s,sig=%s]"
        (String.length x) (String.length y) jti_show htu iat nonce
        (bstr valid))
  | _ -> "bad-proof"

let show_headers st headers =
  headers
  |> List.map (fun (k, v) ->
         let value = if k = "DPoP" then show_proof v else mask st v in
         k ^ ": " ^ value)
  |> String.concat "; "

let dump_requests st =
  List.iteri
    (fun i (req : Oauth_exec.http_request) ->
      let tag = "req" ^ string_of_int i in
      ln tag (req.meth ^ " " ^ mask st req.url);
      ln (tag ^ ".headers") (show_headers st req.headers);
      ln (tag ^ ".body") (mask st req.body))
    !(st.requests)

let dump_saved st =
  List.iteri
    (fun i (integration_id, label, value) ->
      ln
        ("saved" ^ string_of_int i)
        (Printf.sprintf "%s|%s|%s" integration_id
           (Option.value label ~default:"-")
           (show_cred st value)))
    !(st.saved);
  ln "saved.count" (string_of_int (List.length !(st.saved)))

let dump_sleeps st =
  ln "sleeps" (String.concat "," (List.map string_of_int !(st.sleeps)))

let dump_storage st =
  List.iter
    (fun (key, value) ->
      let v = Json.to_string value in
      let v = if contains ~needle:"urn:uuid:" v then "{host_id}" else v in
      ln ("storage." ^ key) (mask st v))
    !(st.storage)

let dump_responses st =
  ln "resp.count" (string_of_int (List.length !(st.responses)));
  List.iteri
    (fun i (status, content_type, body) ->
      let tag = "resp" ^ string_of_int i in
      ln (tag ^ ".bodylen") (string_of_int (String.length body));
      ln tag
        (Printf.sprintf "%d|%s|%s" status content_type (mask st body)))
    !(st.responses)

let dump_cmdlog st =
  List.iteri
    (fun i line -> ln ("cmd" ^ string_of_int i) line)
    !(st.cmd_log)

let dump_curllog st =
  List.iteri
    (fun i line -> ln ("curl" ^ string_of_int i) (mask st line))
    !(st.curl_log)

let dump_all st =
  dump_requests st;
  dump_saved st;
  dump_sleeps st;
  dump_storage st;
  dump_responses st

(* --- loopback client --- *)

let open_socks : (int, Unix.file_descr) Hashtbl.t = Hashtbl.create 8

let read_response sock =
  Unix.set_nonblock sock;
  let buf = Buffer.create 8192 in
  let chunk = Bytes.create 8192 in
  let deadline = Unix.gettimeofday () +. 3.0 in
  let rec loop () =
    match Unix.select [ sock ] [] [] 0.2 with
    | [], _, _ ->
        if Unix.gettimeofday () > deadline then Buffer.contents buf
        else loop ()
    | _ -> (
        match Unix.read sock chunk 0 (Bytes.length chunk) with
        | 0 -> Buffer.contents buf
        | n ->
            Buffer.add_subbytes buf chunk 0 n;
            loop ()
        | exception _ -> Buffer.contents buf)
  in
  loop ()

let record_response st raw =
  if raw = "" then ()
  else
    let header_end =
      let rec find i =
        if i + 3 < String.length raw && String.sub raw i 4 = "\r\n\r\n"
        then Some i
        else if i < String.length raw then find (i + 1)
        else None
      in
      find 0
    in
    match header_end with
    | None -> ()
    | Some i ->
        let head = String.sub raw 0 i in
        let body =
          String.sub raw (i + 4) (String.length raw - i - 4)
        in
        let lines = String.split_on_char '\n' head in
        let status =
          match lines with
          | first :: _ -> (
              match
                String.split_on_char ' ' (String.trim first)
              with
              | _ :: code :: _ ->
                  Option.value (int_of_string_opt code) ~default:0
              | _ -> 0)
          | [] -> 0
        in
        let content_type =
          let rec find = function
            | [] -> ""
            | line :: rest ->
                let line = String.trim line in
                if
                  String.length line > 13
                  && String.lowercase_ascii (String.sub line 0 13)
                     = "content-type:"
                then
                  String.trim
                    (String.sub line 13 (String.length line - 13))
                else find rest
          in
          find lines
        in
        st.responses := !(st.responses) @ [ (status, content_type, body) ]

let inject st server_idx raw =
  let port = List.nth !(st.ports) server_idx in
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.connect sock (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
  let _ = Unix.write_substring sock raw 0 (String.length raw) in
  Hashtbl.replace open_socks server_idx sock

let collect_response st server_idx =
  match Hashtbl.find_opt open_socks server_idx with
  | None -> ()
  | Some sock ->
      let raw = read_response sock in
      (try Unix.close sock with _ -> ());
      Hashtbl.remove open_socks server_idx;
      record_response st raw

let callback_raw path =
  "GET " ^ path ^ " HTTP/1.1\r\nhost: localhost\r\nHost: 127.0.0.1\r\n\r\n"

let post_raw path body =
  Printf.sprintf
    "POST %s HTTP/1.1\r\nhost: localhost\r\nContent-Type: application/json\r\nContent-Length: %d\r\n\r\n%s"
    path (String.length body) body

let post_raw_no_ct path body =
  Printf.sprintf
    "POST %s HTTP/1.1\r\nhost: localhost\r\nContent-Length: %d\r\n\r\n%s"
    path (String.length body) body

(* --- scenario plumbing --- *)

let connect st exec integration method_id =
  let r =
    exec.Oauth_exec.oauth_connect ~integration_id:integration
      ~method_id ~answer:None ~label:None
  in
  show_attempt st r;
  r

let connect_answer st exec integration method_id answer =
  let r =
    exec.Oauth_exec.oauth_connect ~integration_id:integration
      ~method_id ~answer:(Some answer) ~label:None
  in
  show_attempt st r;
  r

let answer1 k v = [ (k, Json.String v) ]

let attempt_id_of = function
  | Ok attempt -> attempt.Auth_login.attempt_id
  | Error _ -> ""

let attempt_url_of = function
  | Ok attempt -> attempt.Auth_login.url
  | Error _ -> ""

let mask_attempt_id attempt_id msg =
  if attempt_id = "" then msg
  else replace_all msg attempt_id "{attempt}"

let show_status st exec integration attempt_id tag =
  match
    exec.Oauth_exec.oauth_status ~integration_id:integration ~attempt_id
  with
  | Error msg -> ln tag ("err:" ^ mask_attempt_id attempt_id msg)
  | Ok status -> ln tag (status_str status)

let complete_line exec integration attempt_id code tag =
  match
    exec.Oauth_exec.oauth_complete ~integration_id:integration
      ~attempt_id ~code
  with
  | Ok () -> ln tag "true:"
  | Error msg -> ln tag ("false:" ^ mask_attempt_id attempt_id msg)

let pkce_check st attempt_url =
  let params = Oauth_exec.query_params attempt_url in
  let challenge = Oauth_exec.param params "code_challenge" in
  let verifier = ref "" in
  List.iter
    (fun (req : Oauth_exec.http_request) ->
      match
        Oauth_exec.param
          (Oauth_exec.query_params ("x?" ^ req.body))
          "code_verifier"
      with
      | Some v -> verifier := v
      | None -> ())
    !(st.requests);
  match challenge with
  | Some c when !verifier <> "" ->
      ln "pkce_ok" (bstr (Mcp_remote.code_challenge !verifier = c))
  | _ -> ()

let oauth_value method_id refresh access expires metadata =
  Credential.OAuth { method_id; refresh; access; expires; metadata }

let meta1 k v = Some [ (k, Json.String v) ]

(* --- scenarios --- *)

let hex_of s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
    s;
  Buffer.contents buf

let parse_http_date date =
  try
    let months =
      [ "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep";
        "Oct"; "Nov"; "Dec" ]
    in
    let parts =
      String.split_on_char ' ' (String.trim date)
      |> List.filter (fun part -> part <> "")
    in
    match parts with
    | _ :: day :: month :: year :: time :: _ ->
        let month =
          let rec find index = function
            | [] -> raise Not_found
            | name :: rest ->
                if name = month then index + 1 else find (index + 1) rest
          in
          find 0 months
        in
        let day = int_of_string day in
        let year = int_of_string year in
        let hour, minute, second =
          match String.split_on_char ':' time with
          | [ h; m; sec ] ->
              (int_of_string h, int_of_string m, int_of_string sec)
          | _ -> raise Not_found
        in
        let days_before_year y =
          let y = y - 1 in
          (y * 365) + (y / 4) - (y / 100) + (y / 400)
        in
        let leap =
          year mod 4 = 0 && (year mod 100 <> 0 || year mod 400 = 0)
        in
        let month_days =
          [ 31; (if leap then 29 else 28); 31; 30; 31; 30; 31; 31; 30;
            31; 30; 31 ]
        in
        let days_before_month =
          List.fold_left ( + ) 0
            (List.filteri (fun index _ -> index < month - 1) month_days)
        in
        let days =
          days_before_year year - days_before_year 1970 + days_before_month
          + day - 1
        in
        Some ((days * 86400) + (hour * 3600) + (minute * 60) + second)
    | _ -> None
  with _ -> None

let pasted_str = function
  | Ok (`Code (params, code)) ->
      Printf.sprintf "code:%s|params=%d|state=%s" code
        (List.length params)
        (opt_str (Oauth_exec.param params "state"))
  | Ok (`Provider_error (_, error)) -> "provider_error:" ^ error
  | Error msg -> "err:" ^ msg

let sc_pasted () =
  let st_ = "state-123" in
  let cases =
    [
      "http://127.0.0.1:8080/callback?code=abc&state=state-123";
      "http://127.0.0.1:8080/callback?code=abc&state=wrong";
      "http://127.0.0.1:8080/callback?error=access_denied&error_description=Nope&state=state-123";
      "http://127.0.0.1:8080/callback?error=server_error&state=wrong";
      "abc";
      "http://127.0.0.1:8080/callback?state=state-123";
      "  http://127.0.0.1:8080/callback?code=xyz&state=state-123  ";
      "";
      "http://127.0.0.1:8080/callback?code=&state=state-123";
    ]
  in
  List.iteri
    (fun i text ->
      ln
        ("pasted." ^ string_of_int (i + 1))
        (pasted_str (Oauth_exec.pasted ~state:st_ text)))
    cases

let sc_der () =
  let der1 = Oauth_exec.der_tlv 2 "\x00\x80\x01" in
  ln "der_tlv.1" (hex_of der1);
  let body200 = String.make 200 'A' in
  ln "der_tlv.2" (hex_of (String.sub (Oauth_exec.der_tlv 4 body200) 0 6));
  ln "pad32.1" (hex_of (Oauth_exec.pad32 "\x01\x02"));
  ln "pad32.2"
    (string_of_int (String.length (Oauth_exec.pad32 (String.make 40 '\x07'))));
  let der_sig =
    Oauth_exec.der_tlv 48
      (Oauth_exec.der_tlv 2 "\x00\xff\x01"
      ^ Oauth_exec.der_tlv 2 "\x00\x02")
  in
  (match Oauth_exec.der_to_raw_signature der_sig with
  | Some raw -> ln "der_to_raw.1" (hex_of raw)
  | None -> ln "der_to_raw.1" "none");
  (match Oauth_exec.der_to_raw_signature "junk" with
  | Some raw -> ln "der_to_raw.2" (hex_of raw)
  | None -> ln "der_to_raw.2" "none");
  let n_bytes =
    let out, _ =
      run_capture
        [| "openssl"; "rsa"; "-in"; rsa_pem (); "-modulus"; "-noout" |] ""
    in
    let hex =
      let t = String.trim out in
      if String.length t > 8 && String.sub t 0 8 = "Modulus=" then
        String.sub t 8 (String.length t - 8)
      else t
    in
    let buf = Buffer.create 256 in
    let hexv c =
      match c with
      | '0' .. '9' -> Char.code c - Char.code '0'
      | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
      | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
      | _ -> 0
    in
    let i = ref 0 in
    while !i + 1 < String.length hex do
      Buffer.add_char buf
        (Char.chr ((hexv hex.[!i] * 16) + hexv hex.[!i + 1]));
      i := !i + 2
    done;
    Buffer.contents buf
  in
  ln "rsa_pem" (Oauth_exec.rsa_public_pem ~n:n_bytes ~e:"\x01\x00\x01");
  ln "pem_of_der" (Oauth_exec.pem_of_der "TEST" "hello")

let sc_helpers st _exec =
  section "helpers";
  ln "url_encode.1" (Oauth_exec.url_encode "a b+c/d?e=f&g~h*i_j.k-l");
  ln "url_encode.2" (Oauth_exec.url_encode "");
  ln "url_encode.3" (Oauth_exec.url_encode "héllo");
  ln "url_decode.1" (Oauth_exec.url_decode "a+b%20c%2Fd%zz%4");
  ln "url_decode.2" (Oauth_exec.url_decode "%41%42%");
  ln "form_encode"
    (Oauth_exec.form_encode
       [ ("a b", "x&y"); ("empty", ""); ("uni", "héllo") ]);
  let params =
    Oauth_exec.query_params "http://x/cb?a=1&b&c=&a=2&d=x+y%26z#frag"
  in
  List.iteri
    (fun i (k, v) -> ln ("param." ^ string_of_int i) (k ^ "=" ^ v))
    params;
  ln "param.a" (opt_str (Oauth_exec.param params "a"));
  ln "param.zz" (opt_str (Oauth_exec.param params "zz"));
  ln "origin.1" (opt_str (Oauth_exec.origin_of "https://example.com:8443/path?q=1"));
  ln "origin.2" (opt_str (Oauth_exec.origin_of "http://127.0.0.1:8080/cb"));
  ln "origin.3" (opt_str (Oauth_exec.origin_of "not-a-url"));
  ln "origin.4" (opt_str (Oauth_exec.origin_of "https://example.com"));
  ln "host.1" (opt_str (Oauth_exec.host_of "https://user@example.com:8443/p"));
  ln "host.2" (opt_str (Oauth_exec.host_of "http://127.0.0.1:8080/cb"));
  ln "host.3" (opt_str (Oauth_exec.host_of "example.com/path"));
  ln "b64.1" (Oauth_exec.base64_encode "hello world");
  ln "b64.2" (Oauth_exec.base64_encode "");
  ln "b64url_dec.1" (Oauth_exec.base64url_decode "aGVsbG8td29ybGQ");
  ln "b64url_dec.2" (Oauth_exec.base64url_decode "aGVsbG8td29ybGQ=");
  ln "b64url_dec.3" (Oauth_exec.base64url_decode "!!!");
  ln "b64url_dec.4" (hex_of (Oauth_exec.base64url_decode "-_8"));
  ln "sha256" (hex_of (Mcp_remote.sha256 "abc"));
  let claims_tok =
    Mcp_remote.base64url "{\"alg\":\"none\"}"
    ^ "." ^ Mcp_remote.base64url "{\"sub\":\"u1\",\"exp\":123}" ^ ".sig"
  in
  let jwt_line tag tok =
    match Oauth_exec.jwt_claims tok with
    | Some c -> ln tag (Json.to_string c)
    | None -> ln tag "none"
  in
  jwt_line "jwt_claims.1" claims_tok;
  jwt_line "jwt_claims.2" "only.two";
  jwt_line "jwt_claims.3" "a.!!!.c";
  jwt_line "jwt_claims.4" ("h." ^ Mcp_remote.base64url "not json" ^ ".s");
  sc_pasted ();
  sc_der ();
  ln "http_date.1" (opt_i64 (parse_http_date "Wed, 21 Oct 2015 07:28:00 GMT"));
  ln "http_date.2"
    (opt_i64 (parse_http_date "Wednesday, 21-Oct-15 07:28:00 GMT"));
  ln "http_date.3" (opt_i64 (parse_http_date "Wed Oct 21 07:28:00 2015"));
  ln "http_date.4" (opt_i64 (parse_http_date "garbage"));
  ln "http_date.5" (opt_i64 (parse_http_date "Sun, 06 Nov 1994 08:49:37 GMT"));
  ln "http_date.6" (opt_i64 (parse_http_date "Wed, 32 Oct 2015 07:28:00 GMT"));
  let id1 = Message.Identifier.ascending () in
  let hex12 =
    let current =
      Int64.add (Int64.shift_left (Int64.of_int now0) 12) 1L
    in
    String.init 12 (fun i ->
        let byte_index = i / 2 in
        let byte =
          Int64.to_int
            (Int64.logand
               (Int64.shift_right_logical current (40 - (8 * byte_index)))
               0xffL)
        in
        let nibble = if i mod 2 = 0 then byte lsr 4 else byte land 0xf in
        "0123456789abcdef".[nibble])
  in
  ln "identifier"
    (Printf.sprintf "len%d|hex12=%s" (String.length id1) hex12);
  ignore st

let sc_dpop _st _exec =
  section "dpop";
  (match Oauth_exec.dpop_generate () with
  | Ok key ->
      ln "key.x" (string_of_int (String.length key.Oauth_exec.x));
      ln "key.y" (string_of_int (String.length key.Oauth_exec.y));
      ln "key.d" (string_of_int (String.length key.Oauth_exec.d));
      let kj = Oauth_exec.dpop_key_to_json key in
      (match Oauth_exec.dpop_key_of_json kj with
      | Some k2 ->
          ln "key.roundtrip"
            (bstr
               (k2.Oauth_exec.x = key.Oauth_exec.x
               && k2.Oauth_exec.y = key.Oauth_exec.y
               && k2.Oauth_exec.d = key.Oauth_exec.d))
      | None -> ln "key.roundtrip" "none");
      ln "ec_der.len"
        (string_of_int (String.length (Oauth_exec.ec_private_der key)));
      ln "ec_pem.head"
        (String.sub
           (Oauth_exec.pem_of_der "EC PRIVATE KEY"
              (Oauth_exec.ec_private_der key))
           0 31);
      (match
         Oauth_exec.dpop_proof ~key
           ~url:"https://oauth2.googleapis.com/token?x=1" ~jti:"test-jti-1"
           ~iat:1700000000 ~nonce:None
       with
      | Ok proof ->
          ln "proof.1" (show_proof proof);
          let parts = String.split_on_char '.' proof in
          let header_s = Oauth_exec.base64url_decode (List.nth parts 0) in
          let header_s =
            replace_all header_s key.Oauth_exec.x
              (Printf.sprintf "{x%d}" (String.length key.Oauth_exec.x))
          in
          let header_s =
            replace_all header_s key.Oauth_exec.y
              (Printf.sprintf "{y%d}" (String.length key.Oauth_exec.y))
          in
          ln "proof.1.header" header_s;
          ln "proof.1.claims"
            (replace_all
               (Oauth_exec.base64url_decode (List.nth parts 1))
               "test-jti-1" "{jti}")
      | Error e -> ln "proof.1" ("err:" ^ e));
      (match
         Oauth_exec.dpop_proof ~key
           ~url:"https://oauth2.googleapis.com/token" ~jti:"jti-2"
           ~iat:1700000100 ~nonce:(Some "nonce-9")
       with
      | Ok proof -> ln "proof.2" (show_proof proof)
      | Error e -> ln "proof.2" ("err:" ^ e));
      let bad_key =
        { key with
          Oauth_exec.d = Mcp_remote.base64url (String.make 32 '\x00')
        }
      in
      (match
         Oauth_exec.dpop_proof ~key:bad_key
           ~url:"https://oauth2.googleapis.com/token" ~jti:"jti-3"
           ~iat:1700000200 ~nonce:None
       with
      | Ok proof -> ln "proof.bad_d" (show_proof proof)
      | Error e -> ln "proof.bad_d" ("err:" ^ e))
  | Error e -> ln "key" ("err:" ^ e));
  (match Oauth_exec.dpop_key_of_json Json.Null with
  | Some _ -> ln "key_of_json.null" "some"
  | None -> ln "key_of_json.null" "none");
  (match
     Oauth_exec.dpop_key_of_json
       (Json.Object [ ("x", Json.String "xx") ])
   with
  | Some _ -> ln "key_of_json.partial" "some"
  | None -> ln "key_of_json.partial" "none")

let rs256_line jwks tok tag =
  match Oauth_exec.verify_rs256 ~jwks ~token:tok with
  | Ok () -> ln ("rs256." ^ tag) "ok"
  | Error e -> ln ("rs256." ^ tag) ("err:" ^ e)

let sc_rs256 _st _exec =
  section "rs256";
  let jwks_s = jwks_json "test-key-1" in
  ln "jwks" jwks_s;
  let jwks =
    match Json.parse jwks_s with Ok j -> j | Error _ -> Json.Null
  in
  let claims = "{\"iss\":\"https://auth.openai.com\",\"sub\":\"u1\",\"exp\":1700003600}" in
  let tok = mint_jwt_rs256 "test-key-1" claims in
  rs256_line jwks tok "valid";
  let parts = String.split_on_char '.' tok in
  let tampered =
    List.nth parts 0 ^ "."
    ^ Mcp_remote.base64url "{\"iss\":\"evil\"}"
    ^ "." ^ List.nth parts 2
  in
  rs256_line jwks tampered "tampered";
  let hs =
    Mcp_remote.base64url "{\"alg\":\"HS256\",\"kid\":\"test-key-1\"}"
    ^ "." ^ List.nth parts 1 ^ "." ^ List.nth parts 2
  in
  rs256_line jwks hs "hs256";
  let nokid =
    Mcp_remote.base64url "{\"alg\":\"RS256\",\"typ\":\"JWT\"}"
    ^ "." ^ List.nth parts 1 ^ "." ^ List.nth parts 2
  in
  rs256_line jwks nokid "nokid";
  let badkid =
    Mcp_remote.base64url "{\"alg\":\"RS256\",\"kid\":\"other\"}"
    ^ "." ^ List.nth parts 1 ^ "." ^ List.nth parts 2
  in
  rs256_line jwks badkid "badkid";
  rs256_line jwks "two.parts" "twoparts";
  rs256_line jwks "a.b.c.d" "fourparts";
  let variant old new_ tag =
    let s = replace_all jwks_s old new_ in
    match Json.parse s with
    | Ok j -> rs256_line j tok tag
    | Error _ -> ()
  in
  variant "\"kty\":\"RSA\"" "\"kty\":\"EC\"" "kty_ec";
  variant "\"use\":\"sig\"" "\"use\":\"enc\"" "use_enc";
  variant "\"alg\":\"RS256\"" "\"alg\":\"RS384\"" "alg384";
  let trunc_sig =
    List.nth parts 0 ^ "." ^ List.nth parts 1 ^ "."
    ^ Mcp_remote.base64url "short"
  in
  rs256_line jwks trunc_sig "shortsig"

let sup_line i m =
  ln
    (Printf.sprintf "supported.%s/%s" i m)
    (bstr (Oauth_exec.supported ~integration_id:i ~method_id:m))

let sc_supported _st _exec =
  section "supported";
  sup_line "github-copilot" "device";
  sup_line "xai" "device";
  sup_line "xai" "browser";
  sup_line "gitlab" "pkce";
  sup_line "openai" "chatgpt-token-sharing";
  sup_line "openai" "chatgpt-browser";
  sup_line "openai" "chatgpt-headless";
  sup_line "google-ai-plan" "google";
  sup_line "poe" "browser";
  sup_line "snowflake-cortex" "browser";
  sup_line "litellm" "browser";
  sup_line "digitalocean" "browser";
  sup_line "opencode" "device";
  sup_line "github-copilot" "browser";
  sup_line "xai" "pkce";
  sup_line "nope" "browser";
  sup_line "openai" "device"

let copilot_steps st =
  push_step st
    (step_ok 200 []
       "{\"verification_uri\":\"https://github.com/login/device\",\"user_code\":\"ABCD-1234\",\"device_code\":\"dev1\",\"interval\":5}");
  push_step st (step_ok 200 [] "{\"error\":\"authorization_pending\"}");
  push_step st (step_ok 200 [] "{\"error\":\"slow_down\",\"interval\":7}");
  push_step st (step_ok 200 [] "{\"access_token\":\"gho_token\"}");
  push_step st
    (step_ok 200 []
       "{\"chat_enabled\":true,\"endpoints\":{\"api\":\"https://api.example.com/\"}}")

let sc_copilot st exec =
  section "copilot";
  copilot_steps st;
  let r =
    connect_answer st exec "github-copilot" "device"
      (answer1 "deploymentType" "github.com")
  in
  let id = attempt_id_of r in
  show_status st exec "github-copilot" id "status1";
  show_status st exec "github-copilot" id "status2";
  show_status st exec "github-copilot" id "status3";
  show_status st exec "github-copilot" id "status4";
  dump_all st

let sc_copilot_enterprise st exec =
  section "copilot_enterprise";
  let _r0 =
    connect_answer st exec "github-copilot" "device"
      (answer1 "deploymentType" "enterprise")
  in
  push_step st
    (step_ok 200 []
       "{\"verification_uri\":\"https://ghe.example.com/login/device\",\"user_code\":\"WXYZ-9876\",\"device_code\":\"dev2\",\"interval\":2.5}");
  push_step st (step_ok 200 [] "{\"access_token\":\"ghe_token\"}");
  push_step st
    (step_ok 200 [] "{\"chat_enabled\":true,\"can_signup_for_limited\":false}");
  let ans =
    [ ("deploymentType", Json.String "enterprise");
      ("enterpriseUrl", Json.String "https://ghe.example.com/") ]
  in
  let r = connect_answer st exec "github-copilot" "device" ans in
  show_status st exec "github-copilot" (attempt_id_of r) "status1";
  dump_all st

let sc_copilot_denied st exec =
  section "copilot_denied";
  push_step st
    (step_ok 200 []
       "{\"verification_uri\":\"https://github.com/login/device\",\"user_code\":\"ABCD-1234\",\"device_code\":\"dev1\",\"interval\":5}");
  push_step st (step_ok 200 [] "{\"access_token\":\"gho_token\"}");
  push_step st
    (step_ok 200 [] "{\"chat_enabled\":false,\"can_signup_for_limited\":true}");
  let r = connect st exec "github-copilot" "device" in
  show_status st exec "github-copilot" (attempt_id_of r) "status1";
  dump_all st

let sc_copilot_errors st exec =
  section "copilot_errors";
  push_step st (step_err "connection refused");
  let _r1 = connect st exec "github-copilot" "device" in
  push_step st (step_ok 500 [] "oops");
  let _r2 = connect st exec "github-copilot" "device" in
  push_step st (step_ok 200 [] "not json");
  let _r3 = connect st exec "github-copilot" "device" in
  push_step st
    (step_ok 200 []
       "{\"verification_uri\":\"https://github.com/login/device\"}");
  let _r4 = connect st exec "github-copilot" "device" in
  push_step st
    (step_ok 200 []
       "{\"verification_uri\":\"https://github.com/login/device\",\"user_code\":\"U\",\"device_code\":\"d\",\"interval\":5}");
  push_step st (step_ok 200 [] "{\"error\":\"expired_token\"}");
  let r5 = connect st exec "github-copilot" "device" in
  show_status st exec "github-copilot" (attempt_id_of r5) "status5";
  dump_requests st;
  dump_saved st

let sc_copilot_save_fail st exec =
  section "copilot_save_fail";
  Queue.add (Error "disk full") st.save_steps;
  push_step st
    (step_ok 200 []
       "{\"verification_uri\":\"https://github.com/login/device\",\"user_code\":\"ABCD-1234\",\"device_code\":\"dev1\",\"interval\":5}");
  push_step st (step_ok 200 [] "{\"access_token\":\"gho_token\"}");
  push_step st (step_ok 200 [] "{\"chat_enabled\":true}");
  let r = connect st exec "github-copilot" "device" in
  let id = attempt_id_of r in
  show_status st exec "github-copilot" id "status1";
  show_status st exec "github-copilot" id "status2";
  dump_all st

let sc_xai st exec =
  section "xai";
  push_step st
    (step_ok 200 []
       "{\"device_code\":\"d1\",\"user_code\":\"U1\",\"verification_uri\":\"https://auth.x.ai/device\",\"verification_uri_complete\":\"https://auth.x.ai/device?code=U1\",\"expires_in\":600,\"interval\":5}");
  push_step st (step_ok 400 [] "{\"error\":\"authorization_pending\"}");
  push_step st (step_ok 400 [] "{\"error\":\"slow_down\"}");
  push_step st
    (step_ok 200 []
       "{\"access_token\":\"at\",\"refresh_token\":\"rt\",\"expires_in\":3600}");
  let r = connect st exec "xai" "device" in
  let id = attempt_id_of r in
  show_status st exec "xai" id "status1";
  show_status st exec "xai" id "status2";
  show_status st exec "xai" id "status3";
  dump_all st

let xai_device_step st expires interval =
  push_step st
    (step_ok 200 []
       (Printf.sprintf
          "{\"device_code\":\"d1\",\"user_code\":\"U1\",\"verification_uri\":\"https://auth.x.ai/device\",\"expires_in\":%d,\"interval\":%d}"
          expires interval))

let sc_xai_errors st exec =
  section "xai_errors";
  push_step st (step_ok 400 [] "bad request body");
  let _r1 = connect st exec "xai" "device" in
  push_step st (step_ok 200 [] "{\"device_code\":\"d1\"}");
  let _r2 = connect st exec "xai" "device" in
  xai_device_step st 60 1;
  push_step st (step_ok 400 [] "{\"error\":\"access_denied\"}");
  let r3 = connect st exec "xai" "browser" in
  show_status st exec "xai" (attempt_id_of r3) "status3";
  xai_device_step st 60 1;
  push_step st (step_ok 400 [] "{\"error\":\"expired_token\"}");
  let r4 = connect st exec "xai" "device" in
  show_status st exec "xai" (attempt_id_of r4) "status4";
  xai_device_step st 60 1;
  push_step st
    (step_ok 500 []
       "{\"error\":\"server_error\",\"error_description\":\"boom\"}");
  let r5 = connect st exec "xai" "device" in
  show_status st exec "xai" (attempt_id_of r5) "status5";
  xai_device_step st 2 1;
  let r6 = connect st exec "xai" "device" in
  st.now := !(st.now) + 3000;
  show_status st exec "xai" (attempt_id_of r6) "status6";
  dump_requests st;
  dump_sleeps st

let sc_openai_headless st exec =
  section "openai_headless";
  push_step st
    (step_ok 200 []
       "{\"device_auth_id\":\"da1\",\"user_code\":\"UC1\",\"interval\":\"5\"}");
  push_step st (step_ok 404 [] "{}");
  push_step st (step_ok 403 [] "{}");
  push_step st
    (step_ok 200 []
       "{\"authorization_code\":\"ac1\",\"code_verifier\":\"v1\"}");
  push_step st
    (step_ok 200 []
       "{\"access_token\":\"oa-at\",\"refresh_token\":\"oa-rt\",\"expires_in\":3600,\"id_token\":\"x.e30.y\"}");
  let r = connect st exec "openai" "chatgpt-headless" in
  let id = attempt_id_of r in
  show_status st exec "openai" id "status1";
  show_status st exec "openai" id "status2";
  show_status st exec "openai" id "status3";
  dump_all st

let sc_openai_headless_errors st exec =
  section "openai_headless_errors";
  push_step st (step_ok 500 [] "err");
  let _r1 = connect st exec "openai" "chatgpt-headless" in
  push_step st
    (step_ok 200 []
       "{\"device_auth_id\":\"da1\",\"user_code\":\"UC1\",\"interval\":\"5\"}");
  push_step st (step_ok 500 [] "{}");
  let r2 = connect st exec "openai" "chatgpt-headless" in
  show_status st exec "openai" (attempt_id_of r2) "status2";
  push_step st
    (step_ok 200 []
       "{\"device_auth_id\":\"da1\",\"user_code\":\"UC1\",\"interval\":\"5\"}");
  push_step st
    (step_ok 200 []
       "{\"authorization_code\":\"ac1\",\"code_verifier\":\"v1\"}");
  push_step st
    (step_ok 200 []
       "{\"access_token\":\"oa-at\",\"refresh_token\":\"oa-rt\",\"expires_in\":3600,\"id_token\":\"x.Y2xhaW1z.y\"}");
  let r3 = connect st exec "openai" "chatgpt-headless" in
  show_status st exec "openai" (attempt_id_of r3) "status3";
  dump_requests st;
  dump_saved st

let prebind port =
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt sock Unix.SO_REUSEADDR true;
  Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
  Unix.listen sock 8;
  sock

let sc_openai_browser st exec =
  section "openai_browser";
  push_step st
    (step_ok 200 []
       "{\"access_token\":\"oa-at\",\"refresh_token\":\"oa-rt\",\"expires_in\":3600,\"id_token\":\"x.e30.y\"}");
  let r = connect st exec "openai" "chatgpt-browser" in
  let id = attempt_id_of r in
  show_status st exec "openai" id "status0";
  inject st 0
    (callback_raw ("/auth/callback?code=ac9&state=" ^ !(st.gen_state)));
  show_status st exec "openai" id "status1";
  collect_response st 0;
  pkce_check st (attempt_url_of r);
  dump_all st

let sc_openai_browser_fallback st exec =
  section "openai_browser_fallback";
  let blocker = prebind 1455 in
  push_step st (step_err "cancel unreachable");
  push_step st (step_err "cancel unreachable");
  push_step st
    (step_ok 200 []
       "{\"access_token\":\"oa-at\",\"refresh_token\":\"oa-rt\",\"expires_in\":3600,\"id_token\":\"x.e30.y\"}");
  let r = connect st exec "openai" "chatgpt-browser" in
  let id = attempt_id_of r in
  let paste =
    "http://localhost:1457/auth/callback?code=ac7&state=" ^ !(st.gen_state)
  in
  complete_line exec "openai" id paste "complete";
  show_status st exec "openai" id "status1";
  pkce_check st (attempt_url_of r);
  dump_all st;
  Unix.close blocker

let sc_openai_browser_denied st exec =
  section "openai_browser_denied";
  let r = connect st exec "openai" "chatgpt-browser" in
  inject st 0
    (callback_raw
       ("/auth/callback?error=access_denied&state=" ^ !(st.gen_state)));
  show_status st exec "openai" (attempt_id_of r) "status1";
  collect_response st 0;
  dump_all st

let sc_openai_browser_badstate st exec =
  section "openai_browser_badstate";
  let r = connect st exec "openai" "chatgpt-browser" in
  inject st 0 (callback_raw "/auth/callback?code=ac9&state=wrong");
  show_status st exec "openai" (attempt_id_of r) "status1";
  collect_response st 0;
  dump_all st

let sc_gitlab_paste st exec =
  section "gitlab_paste";
  push_step st
    (step_ok 200 []
       "{\"access_token\":\"gl-at\",\"refresh_token\":\"gl-rt\",\"expires_in\":7200}");
  let r =
    connect_answer st exec "gitlab" "pkce"
      (answer1 "instanceUrl" "https://gitlab.com")
  in
  let id = attempt_id_of r in
  complete_line exec "gitlab" id
    "http://127.0.0.1:8080/callback?code=x&state=wrong" "complete_wrong";
  complete_line exec "gitlab" id "not a url" "complete_noturl";
  complete_line exec "gitlab" id
    ("http://127.0.0.1:8080/callback?code=abc&state=" ^ !(st.gen_state))
    "complete_ok";
  show_status st exec "gitlab" id "status1";
  pkce_check st (attempt_url_of r);
  dump_all st

let sc_gitlab_loopback st exec =
  section "gitlab_loopback";
  push_step st
    (step_ok 200 []
       "{\"access_token\":\"gl-at\",\"refresh_token\":\"gl-rt\",\"expires_in\":7200}");
  let r =
    connect_answer st exec "gitlab" "pkce"
      (answer1 "instanceUrl" "https://gitlab.com/group/sub")
  in
  inject st 0
    (callback_raw ("/callback?code=glc&state=" ^ !(st.gen_state)));
  show_status st exec "gitlab" (attempt_id_of r) "status1";
  collect_response st 0;
  dump_all st

let sc_gitlab_errors st exec =
  section "gitlab_errors";
  let _r1 =
    connect_answer st exec "gitlab" "pkce"
      (answer1 "instanceUrl" "https://git.example.com")
  in
  let _r2 =
    connect_answer st exec "gitlab" "pkce"
      (answer1 "instanceUrl" "not a url")
  in
  let ans =
    [ ("instanceUrl", Json.String "https://git.example.com");
      ("clientID", Json.String "custom-client") ]
  in
  push_step st
    (step_ok 400 []
       "{\"error\":\"invalid_grant\",\"error_description\":\"code expired\"}");
  let r3 = connect_answer st exec "gitlab" "pkce" ans in
  let id3 = attempt_id_of r3 in
  complete_line exec "gitlab" id3
    ("http://127.0.0.1:8080/callback?code=abc&state=" ^ !(st.gen_state))
    "complete3";
  show_status st exec "gitlab" id3 "status3";
  push_step st (step_ok 500 [] "{\"error\":\"server_error\"}");
  let r4 =
    connect_answer st exec "gitlab" "pkce"
      (answer1 "instanceUrl" "https://gitlab.com")
  in
  let id4 = attempt_id_of r4 in
  complete_line exec "gitlab" id4
    ("http://127.0.0.1:8080/callback?code=abc&state=" ^ !(st.gen_state))
    "complete4";
  show_status st exec "gitlab" id4 "status4";
  dump_requests st;
  dump_responses st

let sc_gitlab_port_in_use st exec =
  section "gitlab_port_in_use";
  let blocker = prebind 8080 in
  let _r =
    connect_answer st exec "gitlab" "pkce"
      (answer1 "instanceUrl" "https://gitlab.com")
  in
  dump_requests st;
  Unix.close blocker

let sc_poe st exec =
  section "poe";
  push_step st
    (step_ok 200 [] "{\"api_key\":\"poe-key\",\"api_key_expires_in\":3600}");
  let r = connect st exec "poe" "browser" in
  inject st 0
    (callback_raw ("/callback?code=poe-code&state=" ^ !(st.gen_state)));
  show_status st exec "poe" (attempt_id_of r) "status1";
  collect_response st 0;
  pkce_check st (attempt_url_of r);
  dump_all st

let sc_poe_errors st exec =
  section "poe_errors";
  push_step st
    (step_ok 400 []
       "{\"error\":\"invalid_grant\",\"error_description\":\"bad code\"}");
  let r1 = connect st exec "poe" "browser" in
  inject st 0
    (callback_raw ("/callback?code=poe-code&state=" ^ !(st.gen_state)));
  show_status st exec "poe" (attempt_id_of r1) "status1";
  collect_response st 0;
  let r2 = connect st exec "poe" "browser" in
  inject st 1
    (callback_raw
       ("/callback?error=access_denied&state=" ^ !(st.gen_state)));
  show_status st exec "poe" (attempt_id_of r2) "status2";
  collect_response st 1;
  push_step st (step_ok 200 [] "{\"nope\":true}");
  let r3 = connect st exec "poe" "browser" in
  let port3 = List.nth !(st.ports) 2 in
  complete_line exec "poe" (attempt_id_of r3)
    (Printf.sprintf "http://127.0.0.1:%d/callback?code=pc&state=%s" port3
       !(st.gen_state))
    "complete3";
  show_status st exec "poe" (attempt_id_of r3) "status3";
  dump_requests st;
  dump_responses st

let sc_snowflake st exec =
  section "snowflake";
  push_step st
    (step_ok 200 []
       "{\"access_token\":\"sf-at\",\"refresh_token\":\"sf-rt\",\"expires_in\":600}");
  let r =
    connect_answer st exec "snowflake-cortex" "browser"
      (answer1 "account" "myorg-myaccount")
  in
  let port = List.nth !(st.ports) 0 in
  complete_line exec "snowflake-cortex" (attempt_id_of r)
    (Printf.sprintf "http://127.0.0.1:%d/?code=sf-code&state=%s" port
       !(st.gen_state))
    "complete1";
  show_status st exec "snowflake-cortex" (attempt_id_of r) "status1";
  pkce_check st (attempt_url_of r);
  dump_all st

let sc_snowflake_errors st exec =
  section "snowflake_errors";
  let _r1 = connect st exec "snowflake-cortex" "browser" in
  push_step st (step_ok 200 [] "{\"access_token\":\"sf-at\"}");
  let ans =
    [ ("account",
       Json.String "https://MyOrg-MyAccount.snowflakecomputing.com/");
      ("role", Json.String "ANALYST") ]
  in
  let r2 = connect_answer st exec "snowflake-cortex" "browser" ans in
  inject st 0
    (callback_raw ("/?code=sf-code&state=" ^ !(st.gen_state)));
  show_status st exec "snowflake-cortex" (attempt_id_of r2) "status2";
  collect_response st 0;
  dump_requests st;
  dump_responses st

let google_quota_scope =
  "https://www.googleapis.com/auth/generative-language.peruserquota"

let google_id_token_claims =
  "{\"iss\":\"https://accounts.google.com\",\"aud\":\"{client_id}\",\"nonce\":\"{nonce}\",\"exp\":1700003600,\"email\":\"g@example.com\",\"sub\":\"g-sub-1\"}"

let google_tokens_body scope =
  Printf.sprintf
    "{\"access_token\":\"g-at\",\"refresh_token\":\"g-rt\",\"expires_in\":3600,\"scope\":\"%s\",\"id_token\":\"{jwt_plain}\"}"
    scope

let google_scope = "openid email profile " ^ google_quota_scope

let sc_google st exec =
  section "google";
  push_step st
    (step_jwt 200 [] (google_tokens_body google_scope) ""
       google_id_token_claims);
  push_step st (step_ok 200 [] "{\"access_token\":\"g-at2\",\"expires_in\":3600}");
  let r = connect st exec "google-ai-plan" "google" in
  inject st 0
    (callback_raw ("/oauth2callback?code=g-code&state=" ^ !(st.gen_state)));
  show_status st exec "google-ai-plan" (attempt_id_of r) "status1";
  collect_response st 0;
  pkce_check st (attempt_url_of r);
  dump_all st

let sc_google_nonce_retry st exec =
  section "google_nonce_retry";
  push_step st
    (step_ok 400 [ ("dpop-nonce", "nonce-42") ]
       "{\"error\":\"use_dpop_nonce\"}");
  push_step st
    (step_jwt 200 [ ("dpop-nonce", "nonce-43") ]
       (google_tokens_body google_scope) "" google_id_token_claims);
  push_step st (step_ok 200 [] "{\"access_token\":\"g-at2\",\"expires_in\":3600}");
  let r = connect st exec "google-ai-plan" "google" in
  inject st 0
    (callback_raw ("/oauth2callback?code=g-code&state=" ^ !(st.gen_state)));
  show_status st exec "google-ai-plan" (attempt_id_of r) "status1";
  collect_response st 0;
  dump_all st

let sc_google_iat_retry st exec =
  section "google_iat_retry";
  push_step st
    (step_ok 400 [ ("date", "Wed, 21 Oct 2015 07:28:00 GMT") ]
       "{\"error\":\"invalid_dpop_proof\"}");
  push_step st
    (step_jwt 200 [] (google_tokens_body google_scope) ""
       google_id_token_claims);
  push_step st (step_ok 200 [] "{\"access_token\":\"g-at2\",\"expires_in\":3600}");
  let r = connect st exec "google-ai-plan" "google" in
  inject st 0
    (callback_raw ("/oauth2callback?code=g-code&state=" ^ !(st.gen_state)));
  show_status st exec "google-ai-plan" (attempt_id_of r) "status1";
  collect_response st 0;
  dump_requests st;
  dump_saved st

let sc_google_errors st exec =
  section "google_errors";
  push_step st
    (step_ok 200 []
       "{\"access_token\":\"g-at\",\"expires_in\":3600,\"scope\":\"openid\"}");
  let r1 = connect st exec "google-ai-plan" "google" in
  inject st 0
    (callback_raw ("/oauth2callback?code=g-code&state=" ^ !(st.gen_state)));
  show_status st exec "google-ai-plan" (attempt_id_of r1) "status1";
  collect_response st 0;
  push_step st
    (step_jwt 200 [] (google_tokens_body "openid email") ""
       google_id_token_claims);
  let r2 = connect st exec "google-ai-plan" "google" in
  inject st 1
    (callback_raw ("/oauth2callback?code=g-code&state=" ^ !(st.gen_state)));
  show_status st exec "google-ai-plan" (attempt_id_of r2) "status2";
  collect_response st 1;
  push_step st
    (step_jwt 200 [] (google_tokens_body google_scope) ""
       "{\"iss\":\"https://evil.example.com\",\"aud\":\"{client_id}\",\"nonce\":\"{nonce}\",\"exp\":1700003600,\"sub\":\"s\"}");
  let r3 = connect st exec "google-ai-plan" "google" in
  inject st 2
    (callback_raw ("/oauth2callback?code=g-code&state=" ^ !(st.gen_state)));
  show_status st exec "google-ai-plan" (attempt_id_of r3) "status3";
  collect_response st 2;
  push_step st (step_ok 500 [] "{\"error\":\"server_error\"}");
  let r4 = connect st exec "google-ai-plan" "google" in
  inject st 3
    (callback_raw ("/oauth2callback?code=g-code&state=" ^ !(st.gen_state)));
  show_status st exec "google-ai-plan" (attempt_id_of r4) "status4";
  collect_response st 3;
  dump_storage st;
  dump_responses st

let sc_google_reconsent st exec =
  section "google_reconsent";
  st.storage := [ ("google-ai-plan-reconsent", Json.Bool true) ];
  let r = connect st exec "google-ai-plan" "google" in
  let id = attempt_id_of r in
  exec.Oauth_exec.oauth_cancel ~integration_id:"google-ai-plan"
    ~attempt_id:id;
  show_status st exec "google-ai-plan" id "status_after_cancel";
  dump_storage st

let chatgpt_claims aud exp =
  Printf.sprintf
    "{\"iss\":\"https://auth.openai.com\",\"sub\":\"cg-sub\",\"aud\":%s,\"nonce\":\"{nonce}\",\"exp\":%d,\"email\":\"cg@example.com\"}"
    aud exp

let chatgpt_tokens_body scope =
  Printf.sprintf
    "{\"access_token\":\"cg-at\",\"refresh_token\":\"cg-rt\",\"expires_in\":3600,\"scope\":\"%s\",\"id_token\":\"{jwt}\"}"
    scope

let chatgpt_scope =
  "openid profile email offline_access resource.invoke chatgpt.tokens.use.direct"

let sc_chatgpt st exec =
  section "chatgpt";
  push_step st
    (step_jwt 200 [] (chatgpt_tokens_body chatgpt_scope) "test-key-1"
       (chatgpt_claims "\"cg-client-1\"" 1700003600));
  push_step st (step_jwt 200 [] "{jwks}" "test-key-1" "");
  let r = connect st exec "openai" "chatgpt-token-sharing" in
  inject st 0
    (callback_raw
       ("/auth/callback?code=cg-code&client_id=cg-client-1&state="
       ^ !(st.gen_state)));
  show_status st exec "openai" (attempt_id_of r) "status1";
  collect_response st 0;
  pkce_check st (attempt_url_of r);
  dump_all st

let sc_chatgpt_aud_array st exec =
  section "chatgpt_aud_array";
  push_step st
    (step_jwt 200 [] (chatgpt_tokens_body chatgpt_scope) "test-key-1"
       (chatgpt_claims "[\"other\",\"cg-client-1\"]" 1700003600));
  push_step st (step_jwt 200 [] "{jwks}" "test-key-1" "");
  let r = connect st exec "openai" "chatgpt-token-sharing" in
  inject st 0
    (callback_raw
       ("/auth/callback?code=cg-code&client_id=cg-client-1&state="
       ^ !(st.gen_state)));
  show_status st exec "openai" (attempt_id_of r) "status1";
  collect_response st 0;
  dump_saved st

let sc_chatgpt_errors st exec =
  section "chatgpt_errors";
  push_step st
    (step_ok 200 []
       "{\"access_token\":\"cg-at\",\"refresh_token\":\"cg-rt\",\"scope\":\"openid\",\"id_token\":\"x.y.z\"}");
  let r1 = connect st exec "openai" "chatgpt-token-sharing" in
  inject st 0
    (callback_raw
       ("/auth/callback?code=cg-code&client_id=cg-client-1&state="
       ^ !(st.gen_state)));
  show_status st exec "openai" (attempt_id_of r1) "status1";
  collect_response st 0;
  push_step st
    (step_jwt 200 [] (chatgpt_tokens_body chatgpt_scope) "test-key-1"
       (chatgpt_claims "\"cg-client-1\"" 1700003600));
  push_step st (step_ok 500 [] "jwks down");
  let r2 = connect st exec "openai" "chatgpt-token-sharing" in
  inject st 1
    (callback_raw
       ("/auth/callback?code=cg-code&client_id=cg-client-1&state="
       ^ !(st.gen_state)));
  show_status st exec "openai" (attempt_id_of r2) "status2";
  collect_response st 1;
  push_step st
    (step_jwt 200 [] (chatgpt_tokens_body chatgpt_scope) "test-key-1"
       (chatgpt_claims "\"cg-client-1\"" 1699990000));
  push_step st (step_jwt 200 [] "{jwks}" "test-key-1" "");
  let r3 = connect st exec "openai" "chatgpt-token-sharing" in
  inject st 2
    (callback_raw
       ("/auth/callback?code=cg-code&client_id=cg-client-1&state="
       ^ !(st.gen_state)));
  show_status st exec "openai" (attempt_id_of r3) "status3";
  collect_response st 2;
  let r4 = connect st exec "openai" "chatgpt-token-sharing" in
  inject st 3
    (callback_raw ("/auth/callback?code=cg-code&state=" ^ !(st.gen_state)));
  show_status st exec "openai" (attempt_id_of r4) "status4";
  collect_response st 3;
  let r5 = connect st exec "openai" "chatgpt-token-sharing" in
  inject st 4
    (callback_raw
       ("/auth/callback?error=access_denied&state=" ^ !(st.gen_state)));
  show_status st exec "openai" (attempt_id_of r5) "status5";
  collect_response st 4;
  dump_responses st;
  dump_storage st

let chatgpt_reconnect_setup st =
  let meta =
    Some
      [ ("clientID", Json.String "cg-client-1");
        ("email", Json.String "cg@example.com") ]
  in
  st.active :=
    [ ( "openai",
        oauth_value "chatgpt-token-sharing" "old-rt" "old-at"
          (now0 + 3600000) meta ) ];
  st.storage :=
    [ ( "chatgpt-expired-clients",
        Json.Array [ Json.String "cg-client-1"; Json.String "other-client" ]
      ) ];
  push_step st
    (step_jwt 200 [] (chatgpt_tokens_body chatgpt_scope) "test-key-1"
       (chatgpt_claims "\"cg-client-1\"" 1700003600));
  push_step st (step_jwt 200 [] "{jwks}" "test-key-1" "")

let sc_chatgpt_reconnect st exec =
  section "chatgpt_reconnect";
  chatgpt_reconnect_setup st;
  let r = connect st exec "openai" "chatgpt-token-sharing" in
  inject st 0
    (callback_raw
       ("/auth/callback?code=cg-code&client_id=cg-client-1&state="
       ^ !(st.gen_state)));
  show_status st exec "openai" (attempt_id_of r) "status1";
  collect_response st 0;
  dump_storage st;
  dump_saved st

let sc_chatgpt_mismatch st exec =
  section "chatgpt_mismatch";
  let meta = Some [ ("clientID", Json.String "cg-client-1") ] in
  st.active :=
    [ ( "openai",
        oauth_value "chatgpt-token-sharing" "old-rt" "old-at"
          (now0 + 3600000) meta ) ];
  st.storage :=
    [ ("chatgpt-expired-clients", Json.Array [ Json.String "cg-client-1" ]) ];
  let r = connect st exec "openai" "chatgpt-token-sharing" in
  inject st 0
    (callback_raw
       ("/auth/callback?code=cg-code&client_id=different&state="
       ^ !(st.gen_state)));
  show_status st exec "openai" (attempt_id_of r) "status1";
  collect_response st 0;
  dump_responses st

let litellm_contract issuer methods =
  Printf.sprintf
    "{\"contract_version\":1,\"issuer\":\"%s\",\"code_challenge_methods_supported\":%s,\"authorization_endpoint\":\"https://litellm.example.com/oauth/authorize\",\"token_endpoint\":\"https://litellm.example.com/oauth/token\",\"registration_endpoint\":\"https://litellm.example.com/oauth/register\",\"revocation_endpoint\":\"https://litellm.example.com/oauth/revoke\",\"resource\":\"https://litellm.example.com/v1\"}"
    issuer methods

let sc_litellm st exec =
  section "litellm";
  push_step st
    (step_ok 200 []
       (litellm_contract "https://litellm.example.com" "[\"S256\"]"));
  push_step st (step_ok 201 [] "{\"client_id\":\"ll-client\"}");
  push_step st
    (step_ok 200 []
       "{\"access_token\":\"ll-at\",\"refresh_token\":\"ll-rt\",\"expires_in\":7200,\"user_id\":\"u-1\",\"team_id\":\"t-1\"}");
  push_step st
    (step_ok 200 [] "{\"team_info\":{\"team_alias\":\"Team One\"}}");
  let r =
    connect_answer st exec "litellm" "browser"
      (answer1 "baseURL" "https://litellm.example.com/v1")
  in
  inject st 0
    (callback_raw ("/callback?code=ll-code&state=" ^ !(st.gen_state)));
  show_status st exec "litellm" (attempt_id_of r) "status1";
  collect_response st 0;
  pkce_check st (attempt_url_of r);
  dump_all st

let sc_litellm_errors st exec =
  section "litellm_errors";
  let _r0 = connect st exec "litellm" "browser" in
  push_step st (step_ok 404 [] "nope");
  let _r1 =
    connect_answer st exec "litellm" "browser"
      (answer1 "baseURL" "https://litellm.example.com")
  in
  push_step st
    (step_ok 200 []
       "{\"contract_version\":2,\"issuer\":\"https://litellm.example.com\"}");
  let _r2 =
    connect_answer st exec "litellm" "browser"
      (answer1 "baseURL" "https://litellm.example.com")
  in
  push_step st
    (step_ok 200 []
       (litellm_contract "https://litellm.example.com" "[\"plain\"]"));
  let _r3 =
    connect_answer st exec "litellm" "browser"
      (answer1 "baseURL" "https://litellm.example.com")
  in
  push_step st
    (step_ok 200 []
       (litellm_contract "https://other.example.com" "[\"S256\"]"));
  let _r4 =
    connect_answer st exec "litellm" "browser"
      (answer1 "baseURL" "https://litellm.example.com")
  in
  let foreign =
    replace_all
      (litellm_contract "https://litellm.example.com" "[\"S256\"]")
      "https://litellm.example.com/oauth/token"
      "https://evil.example.com/token"
  in
  push_step st (step_ok 200 [] foreign);
  let _r5 =
    connect_answer st exec "litellm" "browser"
      (answer1 "baseURL" "https://litellm.example.com")
  in
  push_step st (step_err "dns fail");
  let _r6 =
    connect_answer st exec "litellm" "browser"
      (answer1 "baseURL" "https://litellm.example.com")
  in
  dump_requests st

let sc_litellm_reg_fail st exec =
  section "litellm_reg_fail";
  push_step st
    (step_ok 200 []
       (litellm_contract "https://litellm.example.com" "[\"S256\"]"));
  push_step st
    (step_ok 400 []
       "{\"error\":\"invalid_client_metadata\",\"error_description\":\"bad metadata\"}");
  let _r1 =
    connect_answer st exec "litellm" "browser"
      (answer1 "baseURL" "https://litellm.example.com")
  in
  push_step st
    (step_ok 200 []
       (litellm_contract "https://litellm.example.com" "[\"S256\"]"));
  push_step st (step_ok 201 [] "{}");
  let _r2 =
    connect_answer st exec "litellm" "browser"
      (answer1 "baseURL" "https://litellm.example.com")
  in
  dump_requests st

let sc_digitalocean st exec =
  section "digitalocean";
  let r = connect st exec "digitalocean" "browser" in
  let id = attempt_id_of r in
  inject st 0 (callback_raw "/auth/callback");
  show_status st exec "digitalocean" id "status1";
  collect_response st 0;
  let body =
    Printf.sprintf
      "{\"access_token\":\"do-token\",\"expires_in\":\"3600abc\",\"state\":\"%s\"}"
      !(st.gen_state)
  in
  inject st 0 (post_raw "/auth/token" body);
  show_status st exec "digitalocean" id "status2";
  collect_response st 0;
  dump_all st

let sc_digitalocean_errors st exec =
  section "digitalocean_errors";
  let blocker = prebind 1456 in
  let _r0 = connect st exec "digitalocean" "browser" in
  Unix.close blocker;
  let r1 = connect st exec "digitalocean" "browser" in
  let body1 = "{\"access_token\":\"do-token\",\"state\":\"wrong\"}" in
  inject st 0 (post_raw_no_ct "/auth/token" body1);
  show_status st exec "digitalocean" (attempt_id_of r1) "status1";
  collect_response st 0;
  let r2 = connect st exec "digitalocean" "browser" in
  let body2 =
    Printf.sprintf
      "{\"error_description\":\"user said no\",\"state\":\"%s\"}"
      !(st.gen_state)
  in
  inject st 1 (post_raw_no_ct "/auth/token" body2);
  show_status st exec "digitalocean" (attempt_id_of r2) "status2";
  collect_response st 1;
  let r3 = connect st exec "digitalocean" "browser" in
  let id3 = attempt_id_of r3 in
  inject st 2 (callback_raw "/nope");
  show_status st exec "digitalocean" id3 "status3";
  collect_response st 2;
  let body3 =
    Printf.sprintf
      "{\"access_token\":\"do-token\",\"expires_in\":\"abc\",\"state\":\"%s\"}"
      !(st.gen_state)
  in
  inject st 2 (post_raw_no_ct "/auth/token" body3);
  show_status st exec "digitalocean" id3 "status4";
  collect_response st 2;
  dump_responses st;
  dump_saved st

let console_steps st =
  push_step st
    (step_ok 200 []
       "{\"device_code\":\"dc1\",\"user_code\":\"UC-1\",\"verification_uri_complete\":\"/auth/device?code=UC-1\",\"interval\":5,\"expires_in\":600}");
  push_step st (step_ok 200 [] "{\"error\":\"authorization_pending\"}");
  push_step st (step_ok 200 [] "{\"error\":\"slow_down\"}");
  push_step st
    (step_ok 200 []
       "{\"access_token\":\"c-at\",\"refresh_token\":\"c-rt\",\"expires_in\":3600,\"org_id\":\"org-2\"}");
  push_step st
    (step_ok 200 [] "{\"id\":\"acc-1\",\"email\":\"c@example.com\"}");
  push_step st
    (step_ok 200 []
       "[{\"id\":\"org-1\",\"name\":\"Beta\"},{\"id\":\"org-2\",\"name\":\"Alpha\"}]")

let sc_console st exec =
  section "console";
  console_steps st;
  let r = connect st exec "opencode" "device" in
  let id = attempt_id_of r in
  show_status st exec "opencode" id "status1";
  st.now := !(st.now) + 5000;
  show_status st exec "opencode" id "status2";
  st.now := !(st.now) + 10000;
  show_status st exec "opencode" id "status3";
  dump_all st

let sc_console_errors st exec =
  section "console_errors";
  let _r0 =
    connect_answer st exec "opencode" "device"
      (answer1 "server" "ftp://bad.example.com")
  in
  push_step st
    (step_ok 200 []
       "{\"device_code\":\"dc1\",\"user_code\":\"UC-1\",\"verification_uri_complete\":\"https://console.example.com/auth/device?code=UC-1\",\"interval\":5,\"expires_in\":600}");
  push_step st (step_ok 200 [] "{\"error\":\"access_denied\"}");
  let r1 =
    connect_answer st exec "opencode" "device"
      (answer1 "server" "https://console.example.com/")
  in
  st.now := !(st.now) + 5000;
  show_status st exec "opencode" (attempt_id_of r1) "status1";
  push_step st
    (step_ok 200 []
       "{\"device_code\":\"dc1\",\"user_code\":\"UC-1\",\"verification_uri_complete\":\"/auth/device?code=UC-1\",\"interval\":5,\"expires_in\":600}");
  push_step st
    (step_ok 200 []
       "{\"access_token\":\"c-at\",\"refresh_token\":\"c-rt\",\"expires_in\":3600,\"org_id\":\"org-missing\"}");
  push_step st
    (step_ok 200 [] "{\"id\":\"acc-1\",\"email\":\"c@example.com\"}");
  push_step st
    (step_ok 200 [] "[{\"id\":\"org-1\",\"name\":\"Beta\"}]");
  let r2 = connect st exec "opencode" "device" in
  st.now := !(st.now) + 5000;
  show_status st exec "opencode" (attempt_id_of r2) "status2";
  push_step st (step_ok 200 [] "{\"device_code\":\"dc1\"}");
  let _r3 = connect st exec "opencode" "device" in
  dump_requests st;
  dump_saved st

let sc_executor_misc st exec =
  section "executor_misc";
  let _r0 = connect st exec "nope" "browser" in
  show_status st exec "xai" "con_missing" "status_missing";
  xai_device_step st 60 1;
  let r = connect st exec "xai" "device" in
  let id = attempt_id_of r in
  complete_line exec "xai" id "http://x/cb?code=1" "complete_nopaste";
  show_status st exec "gitlab" id "status_wrong_integration";
  exec.Oauth_exec.oauth_cancel ~integration_id:"xai" ~attempt_id:id;
  show_status st exec "xai" id "status_after_cancel";
  xai_device_step st 2 1;
  let r2 = connect st exec "xai" "device" in
  st.now := !(st.now) + 2500;
  show_status st exec "xai" (attempt_id_of r2) "status_expired";
  show_status st exec "xai" (attempt_id_of r2) "status_expired2";
  dump_requests st

let sc_label_override st exec =
  section "label_override";
  push_step st
    (step_ok 200 []
       "{\"access_token\":\"gl-at\",\"refresh_token\":\"gl-rt\",\"expires_in\":7200}");
  let r =
    exec.Oauth_exec.oauth_connect ~integration_id:"gitlab"
      ~method_id:"pkce"
      ~answer:(Some (answer1 "instanceUrl" "https://gitlab.com"))
      ~label:(Some "my-label")
  in
  show_attempt st r;
  let id = attempt_id_of r in
  complete_line exec "gitlab" id
    ("http://127.0.0.1:8080/callback?code=abc&state=" ^ !(st.gen_state))
    "complete1";
  show_status st exec "gitlab" id "status1";
  dump_saved st

let add_command st integration method_id argv =
  st.commands := !(st.commands) @ [ (integration, method_id, argv) ]

let cmd_connect_line st exec integration method_id =
  match
    exec.Oauth_exec.command_connect ~integration_id:integration ~method_id
  with
  | Ok attempt ->
      let argv =
        match
          List.find_opt
            (fun (i, m, _) -> i = integration && m = method_id)
            !(st.commands)
        with
        | Some (_, _, argv) -> argv
        | None -> []
      in
      st.cmd_log :=
        !(st.cmd_log) @ [ "spawn:" ^ String.concat " " argv ];
      ln "cmd_connect"
        (Printf.sprintf "ok|created=%s|expires=%s"
           (delta attempt.Auth_login.command_created_ms)
           (delta attempt.Auth_login.command_expires_ms));
      Ok attempt
  | Error msg ->
      ln "cmd_connect" ("err:" ^ msg);
      Error msg

let cmd_attempt_id_of = function
  | Ok attempt -> attempt.Auth_login.command_attempt_id
  | Error _ -> ""

let cmd_status_raw exec integration attempt_id =
  exec.Oauth_exec.command_status ~integration_id:integration ~attempt_id

let cmd_status_line st exec integration attempt_id tag =
  match cmd_status_raw exec integration attempt_id with
  | Error msg -> ln tag ("err:" ^ mask_attempt_id attempt_id msg)
  | Ok status ->
      (match status with
      | Auth_login.Command_expired ->
          st.cmd_log := !(st.cmd_log) @ [ "kill" ]
      | _ -> ());
      ln tag (cmd_status_str status)

let cmd_status_until_settled exec integration attempt_id tag =
  let rec loop tries =
    match cmd_status_raw exec integration attempt_id with
    | Ok (Auth_login.Command_pending _) when tries < 200 ->
        Unix.sleepf 0.01;
        loop (tries + 1)
    | other -> other
  in
  match loop 0 with
  | Error msg -> ln tag ("err:" ^ mask_attempt_id attempt_id msg)
  | Ok status -> ln tag (cmd_status_str status)

let sc_command st exec =
  section "command";
  add_command st "wellknown" "login"
    [ "/bin/sh"; "-c"; "echo progress >&2; sleep 0.2; echo secret-key" ];
  let r = cmd_connect_line st exec "wellknown" "login" in
  let id = cmd_attempt_id_of r in
  Unix.sleepf 0.05;
  cmd_status_line st exec "wellknown" id "cmd_status1";
  cmd_status_until_settled exec "wellknown" id "cmd_status2";
  cmd_status_line st exec "wellknown" id "cmd_status3";
  dump_saved st;
  dump_cmdlog st

let sc_command_errors st exec =
  section "command_errors";
  add_command st "wellknown" "fail"
    [ "/bin/sh"; "-c"; "echo nope >&2; exit 3" ];
  let r1 = cmd_connect_line st exec "wellknown" "fail" in
  cmd_status_until_settled exec "wellknown" (cmd_attempt_id_of r1)
    "cmd_status1";
  add_command st "wellknown" "failquiet" [ "/bin/sh"; "-c"; "exit 5" ];
  let r2 = cmd_connect_line st exec "wellknown" "failquiet" in
  cmd_status_until_settled exec "wellknown" (cmd_attempt_id_of r2)
    "cmd_status2";
  add_command st "wellknown" "empty" [ "/bin/true"; ""; "" ];
  let r3 = cmd_connect_line st exec "wellknown" "empty" in
  cmd_status_until_settled exec "wellknown" (cmd_attempt_id_of r3)
    "cmd_status3";
  let _r4 = cmd_connect_line st exec "wellknown" "missing" in
  cmd_status_line st exec "wellknown" "con_nope" "cmd_status_missing";
  add_command st "wellknown" "slow" [ "/bin/sh"; "-c"; "sleep 30" ];
  let r5 = cmd_connect_line st exec "wellknown" "slow" in
  let id5 = cmd_attempt_id_of r5 in
  cmd_status_line st exec "wellknown" id5 "cmd_status5";
  st.now := !(st.now) + 600001;
  cmd_status_line st exec "wellknown" id5 "cmd_status6";
  add_command st "wellknown" "cancelme" [ "/bin/sh"; "-c"; "sleep 30" ];
  let r6 = cmd_connect_line st exec "wellknown" "cancelme" in
  let id6 = cmd_attempt_id_of r6 in
  exec.Oauth_exec.command_cancel ~integration_id:"wellknown"
    ~attempt_id:id6;
  st.cmd_log := !(st.cmd_log) @ [ "kill" ];
  cmd_status_line st exec "wellknown" id6 "cmd_status7";
  dump_cmdlog st

let refresh_line st env integration value tag =
  match Oauth_exec.refresh_impl env ~integration_id:integration value with
  | None -> ln tag "none"
  | Some (Ok v) -> ln tag ("ok:" ^ show_cred st v)
  | Some (Error msg) -> ln tag ("err:" ^ msg)

let revoke_line env integration value tag =
  match Oauth_exec.revoke_impl env ~integration_id:integration value with
  | None -> ln tag "none"
  | Some (Ok ()) -> ln tag "true:"
  | Some (Error msg) -> ln tag ("false:" ^ msg)

let sc_refresh_dispatch st exec =
  section "refresh_dispatch";
  let env = make_env st in
  ignore exec;
  refresh_line st env "xai"
    (Credential.Key { key = "k1"; metadata = None })
    "refresh.key";
  refresh_line st env "github-copilot"
    (oauth_value "device" "r" "a" 0 None) "refresh.copilot";
  refresh_line st env "xai" (oauth_value "pkce" "r" "a" 0 None)
    "refresh.xai_wrong_method";
  push_step st
    (step_ok 200 []
       "{\"access_token\":\"at2\",\"refresh_token\":\"rt2\",\"expires_in\":3600}");
  refresh_line st env "xai"
    (oauth_value "device" "rt1" "at1" (now0 + 1000) None) "refresh.xai";
  push_step st (step_ok 500 [] "server boom");
  refresh_line st env "xai"
    (oauth_value "browser" "rt1" "at1" (now0 + 1000) None)
    "refresh.xai_err";
  push_step st
    (step_ok 200 [] "{\"access_token\":\"at3\",\"expires_in\":3600}");
  refresh_line st env "xai"
    (oauth_value "device" "rt1" "at1" (now0 + 1000) None)
    "refresh.xai_keep_refresh";
  dump_requests st

let sc_refresh_gitlab st exec =
  section "refresh_gitlab";
  let env = make_env st in
  ignore exec;
  let meta =
    Some
      [ ("instanceUrl", Json.String "https://gitlab.com");
        ("clientID", Json.String "gl-client") ]
  in
  let v = oauth_value "pkce" "gl-rt1" "gl-at1" (now0 + 1000) meta in
  push_step st
    (step_ok 200 []
       "{\"access_token\":\"gl-at2\",\"refresh_token\":\"gl-rt2\",\"expires_in\":7200}");
  refresh_line st env "gitlab" v "refresh.1";
  refresh_line st env "gitlab" v "refresh.2_cached";
  st.now := !(st.now) + 61000;
  push_step st
    (step_ok 400 []
       "{\"error\":\"invalid_grant\",\"error_description\":\"revoked\"}");
  refresh_line st env "gitlab" v "refresh.3_revoked";
  let v2 = oauth_value "pkce" "gl-rt9" "gl-at9" (now0 + 1000) None in
  push_step st
    (step_ok 200 []
       "{\"access_token\":\"gl-at3\",\"refresh_token\":\"gl-rt3\",\"expires_in\":7200}");
  refresh_line st env "gitlab" v2 "refresh.4_nometa";
  dump_requests st

let sc_refresh_others st exec =
  section "refresh_others";
  let env = make_env st in
  ignore exec;
  push_step st
    (step_ok 200 []
       "{\"access_token\":\"oa-at2\",\"refresh_token\":\"oa-rt2\",\"expires_in\":3600,\"id_token\":\"x.e30.y\"}");
  refresh_line st env "openai"
    (oauth_value "chatgpt-browser" "oa-rt1" "oa-at1" (now0 + 1000) None)
    "refresh.openai_legacy";
  push_step st
    (step_ok 200 []
       "{\"access_token\":\"sf-at2\",\"refresh_token\":\"sf-rt2\",\"expires_in\":600}");
  refresh_line st env "snowflake-cortex"
    (oauth_value "browser" "sf-rt1" "sf-at1" (now0 + 1000)
       (meta1 "account" "myorg-myaccount"))
    "refresh.snowflake";
  refresh_line st env "poe"
    (oauth_value "browser" "" "poe-key" (now0 + 3600000) None)
    "refresh.poe_valid";
  refresh_line st env "poe"
    (oauth_value "browser" "" "poe-key" (now0 - 1000) None)
    "refresh.poe_expired";
  dump_requests st

let sc_refresh_chatgpt st exec =
  section "refresh_chatgpt";
  let env = make_env st in
  ignore exec;
  let meta =
    Some
      [ ("clientID", Json.String "cg-client-1");
        ("email", Json.String "cg@example.com");
        ("scopes", Json.Array [ Json.String "openid" ]) ]
  in
  let v =
    oauth_value "chatgpt-token-sharing" "cg-rt1" "cg-at1" (now0 + 1000)
      meta
  in
  push_step st
    (step_ok 200 []
       "{\"access_token\":\"cg-at2\",\"refresh_token\":\"cg-rt2\",\"expires_in\":3600,\"scope\":\"openid profile\"}");
  refresh_line st env "openai" v "refresh.1";
  push_step st (step_ok 400 [] "{\"error\":\"invalid_grant\"}");
  refresh_line st env "openai" v "refresh.2_invalid_grant";
  dump_storage st;
  refresh_line st env "openai"
    (oauth_value "chatgpt-token-sharing" "cg-rt1" "cg-at1" (now0 + 1000)
       None)
    "refresh.3_nometa";
  dump_requests st

let google_meta_with_key () =
  match Oauth_exec.dpop_generate () with
  | Ok key ->
      Some
        [ ("dpopKey", Oauth_exec.dpop_key_to_json key);
          ("email", Json.String "g@example.com");
          ("sub", Json.String "g-sub-1") ]
  | Error _ ->
      Some
        [ ("email", Json.String "g@example.com");
          ("sub", Json.String "g-sub-1") ]

let sc_refresh_google st exec =
  section "refresh_google";
  let env = make_env st in
  ignore exec;
  let v =
    oauth_value "google" "g-rt1" "g-at1" (now0 + 1000)
      (google_meta_with_key ())
  in
  push_step st
    (step_ok 200 [ ("dpop-nonce", "nonce-7") ]
       "{\"access_token\":\"g-at2\",\"expires_in\":3600}");
  refresh_line st env "google-ai-plan" v "refresh.1";
  push_step st (step_ok 400 [] "{\"error\":\"invalid_grant\"}");
  refresh_line st env "google-ai-plan" v "refresh.2_invalid_grant";
  refresh_line st env "google-ai-plan"
    (oauth_value "google" "g-rt1" "g-at1" (now0 + 1000) None)
    "refresh.3_nokey";
  push_step st
    (step_ok 400 [ ("dpop-nonce", "nonce-8") ]
       "{\"error\":\"use_dpop_nonce\"}");
  push_step st
    (step_ok 200 []
       "{\"access_token\":\"g-at3\",\"refresh_token\":\"g-rt3\",\"expires_in\":1800}");
  refresh_line st env "google-ai-plan" v "refresh.4_nonce_retry";
  dump_requests st

let console_refresh_value () =
  oauth_value "device" "c-rt1" "c-at1" (now0 + 1000)
    (Some
       [ ("server", Json.String "https://opencode.ai/console");
         ("accountID", Json.String "acc-1");
         ("email", Json.String "c@example.com");
         ("orgID", Json.String "org-1");
         ("orgName", Json.String "Beta") ])

let litellm_meta () =
  Some
    [ ("baseURL", Json.String "https://litellm.example.com/v1");
      ("clientID", Json.String "ll-client");
      ("tokenEndpoint",
       Json.String "https://litellm.example.com/oauth/token");
      ("revocationEndpoint",
       Json.String "https://litellm.example.com/oauth/revoke");
      ("resource", Json.String "https://litellm.example.com/v1") ]

let sc_refresh_console_litellm st exec =
  section "refresh_console_litellm";
  let env = make_env st in
  ignore exec;
  let cv = console_refresh_value () in
  push_step st
    (step_ok 200 []
       "{\"access_token\":\"c-at2\",\"refresh_token\":\"c-rt2\",\"expires_in\":3600,\"org_id\":\"org-1\"}");
  refresh_line st env "opencode" cv "refresh.console.1";
  push_step st
    (step_ok 200 []
       "{\"access_token\":\"c-at3\",\"refresh_token\":\"c-rt3\",\"expires_in\":3600,\"org_id\":\"org-9\"}");
  refresh_line st env "opencode" cv "refresh.console.2_neworg";
  push_step st (step_ok 400 [] "{\"error\":\"invalid_grant\"}");
  refresh_line st env "opencode" cv "refresh.console.3_signed_out";
  let lv =
    oauth_value "browser" "ll-rt1" "ll-at1" (now0 + 1000) (litellm_meta ())
  in
  push_step st
    (step_ok 200 []
       "{\"access_token\":\"ll-at2\",\"refresh_token\":\"ll-rt2\",\"expires_in\":7200,\"user_id\":\"u-2\"}");
  refresh_line st env "litellm" lv "refresh.litellm.1";
  push_step st
    (step_ok 400 []
       "{\"error\":\"invalid_grant\",\"error_description\":\"gone\"}");
  refresh_line st env "litellm" lv "refresh.litellm.2";
  refresh_line st env "litellm"
    (oauth_value "browser" "ll-rt1" "ll-at1" (now0 + 1000) None)
    "refresh.litellm.3_nometa";
  dump_requests st

let sc_revoke st exec =
  section "revoke";
  let env = make_env st in
  ignore exec;
  revoke_line env "github-copilot"
    (oauth_value "device" "r" "a" 0 None) "revoke.copilot";
  revoke_line env "xai"
    (Credential.Key { key = "k"; metadata = None })
    "revoke.key";
  push_step st (step_ok 200 [] "");
  revoke_line env "xai" (oauth_value "device" "rt1" "at1" 0 None)
    "revoke.xai";
  push_step st (step_ok 400 [] "bad");
  revoke_line env "xai" (oauth_value "browser" "rt1" "at1" 0 None)
    "revoke.xai_fail";
  push_step st (step_ok 200 [] "");
  revoke_line env "gitlab"
    (oauth_value "pkce" "gl-rt" "gl-at" 0
       (meta1 "instanceUrl" "https://gitlab.com"))
    "revoke.gitlab";
  push_step st (step_ok 200 [] "");
  revoke_line env "google-ai-plan"
    (oauth_value "google" "g-rt" "g-at" 0 None) "revoke.google";
  push_step st (step_ok 400 [] "");
  revoke_line env "google-ai-plan"
    (oauth_value "google" "g-rt" "g-at" 0 None) "revoke.google_fail";
  push_step st (step_ok 200 [] "");
  revoke_line env "digitalocean"
    (oauth_value "browser" "" "do-token" 0 None) "revoke.do";
  push_step st (step_ok 200 [] "");
  revoke_line env "opencode"
    (oauth_value "device" "c-rt" "c-at" 0
       (meta1 "server" "https://opencode.ai/console"))
    "revoke.console";
  dump_requests st

let sc_revoke_chatgpt_litellm st exec =
  section "revoke_chatgpt_litellm";
  let env = make_env st in
  ignore exec;
  push_step st (step_ok 200 [] "");
  revoke_line env "openai"
    (oauth_value "chatgpt-token-sharing" "cg-rt" "cg-at" 0
       (meta1 "clientID" "cg-client-1"))
    "revoke.chatgpt";
  push_step st (step_ok 200 [] "");
  revoke_line env "litellm"
    (oauth_value "browser" "ll-rt" "ll-at" 0 (litellm_meta ()))
    "revoke.litellm";
  dump_requests st

let dump_store st =
  let entries = Credential.all st.store in
  List.iter
    (fun (entry : Credential.entry) ->
      ln
        ("store." ^ entry.id)
        (Printf.sprintf "%s|%s|active=%s|%s" entry.integration_id
           entry.label (bstr entry.active)
           (show_cred st entry.value)))
    entries;
  ln "store.count" (string_of_int (List.length entries))

let store1 st id integration label value =
  ignore
    (Credential.create st.store ~id ~label ~integration_id:integration
       value)

let resolve_line st env lock_dir id tag =
  let result =
    try
      Ok (Oauth_exec.resolve_credential env st.store ?lock_dir ~id ())
    with
    | Unix.Unix_error (e, _, _) -> Error (Unix.error_message e)
    | exn -> Error (Printexc.to_string exn)
  in
  match result with
  | Error msg -> ln tag (Printf.sprintf "err:%s|raised=true" msg)
  | Ok (Error error) ->
      ln tag
        (Printf.sprintf "err:%s|raised=false"
           (Oauth_refresh.error_message error))
  | Ok (Ok None) -> ln tag "ok:none"
  | Ok (Ok (Some v)) -> ln tag ("ok:" ^ show_cred st v)

let sc_resolve_basic st exec =
  section "resolve_basic";
  let env = make_env st in
  ignore exec;
  store1 st "id1" "xai" "default"
    (oauth_value "device" "rt1" "at1" (now0 + 3600000) None);
  resolve_line st env None "missing" "resolve.missing";
  resolve_line st env None "id1" "resolve.fresh";
  store1 st "id2" "wellknown" "default"
    (Credential.Key { key = "secret-key"; metadata = None });
  resolve_line st env None "id2" "resolve.key";
  store1 st "id3" "github-copilot" "default"
    (oauth_value "device" "gho" "gho" 0 None);
  resolve_line st env None "id3" "resolve.copilot_zero_exp";
  store1 st "id4" "unknown-int" "default"
    (oauth_value "device" "r" "a" (now0 - 1000) None);
  resolve_line st env None "id4" "resolve.unregistered_expired";
  dump_requests st;
  (* SLA dumps only store4 (its own OeStore); oracle store holds all
     rows, so print only the id4 row to mirror. *)
  (match Credential.get st.store "id4" with
  | Some entry ->
      ln "store.id4"
        (Printf.sprintf "%s|%s|active=%s|%s" entry.integration_id
           entry.label (bstr entry.active) (show_cred st entry.value))
  | None -> ());
  ln "store.count" "1"

let sc_resolve_refresh st exec =
  section "resolve_refresh";
  let env = make_env st in
  ignore exec;
  store1 st "id1" "xai" "default"
    (oauth_value "device" "rt1" "at1" (now0 + 60000) None);
  let lock_dir = Filename.concat st.fixdir "locks" in
  (try Unix.mkdir lock_dir 0o755 with _ -> ());
  push_step st
    (step_ok 200 []
       "{\"access_token\":\"at2\",\"refresh_token\":\"rt2\",\"expires_in\":3600}");
  resolve_line st env (Some lock_dir) "id1" "resolve.1";
  dump_store st;
  let lockfile =
    Filename.concat lock_dir (Oauth_refresh.lock_filename "id1")
  in
  if Sys.file_exists lockfile then
    ln "lock0" ("lockfile:" ^ Oauth_refresh.lock_filename "id1");
  resolve_line st env (Some lock_dir) "id1" "resolve.2_fresh_now";
  dump_requests st

let sc_resolve_errors st exec =
  section "resolve_errors";
  let env = make_env st in
  ignore exec;
  store1 st "id1" "xai" "default"
    (oauth_value "device" "rt1" "at1" (now0 + 60000) None);
  push_step st (step_ok 500 [] "boom");
  resolve_line st env None "id1" "resolve.refresh_err";
  dump_store st;
  let missing_dir = Filename.concat st.fixdir "no-such-locks" in
  resolve_line st env (Some missing_dir) "id1" "resolve.no_lock_dir";
  let slow =
    { (step_ok 200 []
         "{\"access_token\":\"at2\",\"refresh_token\":\"rt2\",\"expires_in\":3600}")
      with
      advance_ms = 31000
    }
  in
  push_step st slow;
  resolve_line st env None "id1" "resolve.timeout";
  dump_store st

let sc_resolve_changed st exec =
  section "resolve_changed";
  let env = make_env st in
  ignore exec;
  store1 st "id1" "xai" "default"
    (oauth_value "device" "rt1" "at1" (now0 + 60000) None);
  let step =
    { (step_ok 200 []
         "{\"access_token\":\"at2\",\"refresh_token\":\"rt2\",\"expires_in\":3600}")
      with
      mutate = true;
      mutate_id = "id1";
      mutate_access = "at-other";
      mutate_refresh = "rt-other"
    }
  in
  push_step st step;
  resolve_line st env None "id1" "resolve.1";
  dump_store st

let sc_remove st exec =
  section "remove";
  let env = make_env st in
  ignore exec;
  store1 st "id1" "xai" "default"
    (oauth_value "device" "rt1" "at1" (now0 + 3600000) None);
  push_step st (step_ok 200 [] "");
  ln "remove.1" (bstr (Oauth_exec.remove_credential env st.store ~id:"id1"));
  dump_store st;
  ln "remove.2_missing"
    (bstr (Oauth_exec.remove_credential env st.store ~id:"id1"));
  store1 st "id2" "wellknown" "default"
    (Credential.Key { key = "k"; metadata = None });
  ln "remove.3_key"
    (bstr (Oauth_exec.remove_credential env st.store ~id:"id2"));
  dump_store st;
  store1 st "id3" "xai" "default"
    (oauth_value "device" "rt1" "at1" (now0 + 3600000) None);
  push_step st (step_ok 500 [] "revoke boom");
  ln "remove.4_revoke_fails"
    (bstr (Oauth_exec.remove_credential env st.store ~id:"id3"));
  dump_store st;
  dump_requests st

let curl_step st raw exit_code =
  let log_prefix =
    match Sys.getenv_opt "OE_CURL_LOG" with
    | Some p -> p
    | None -> Filename.concat st.fixdir "curl"
  in
  let raw_path = log_prefix ^ ".raw" in
  let oc = open_out_bin raw_path in
  output_string oc raw;
  close_out oc;
  let exit_path = log_prefix ^ ".exit" in
  let oc = open_out_bin exit_path in
  output_string oc (string_of_int exit_code);
  close_out oc

let curl_line st req tag =
  match Oauth_exec.curl_transport req with
  | Error msg -> ln tag ("err:" ^ msg)
  | Ok resp ->
      ln tag ("status=" ^ string_of_int resp.Oauth_exec.status);
      ln (tag ^ ".headers") (show_headers st resp.Oauth_exec.headers);
      ln (tag ^ ".body") resp.Oauth_exec.body

let collect_curl_log st =
  let log_prefix =
    match Sys.getenv_opt "OE_CURL_LOG" with
    | Some p -> p
    | None -> Filename.concat st.fixdir "curl"
  in
  let argv_path = log_prefix ^ ".argv" in
  if Sys.file_exists argv_path then begin
    let ic = open_in_bin argv_path in
    let content = really_input_string ic (in_channel_length ic) in
    close_in ic;
    let invocations =
      String.split_on_char '\x1e' content
      |> List.filter (fun s -> s <> "")
    in
    List.iter
      (fun inv ->
        let args =
          String.split_on_char '\n' inv
          |> List.filter (fun s -> s <> "")
        in
        st.curl_log :=
          !(st.curl_log) @ [ "curl " ^ String.concat " " args ])
      invocations
  end

let sc_curl st exec =
  section "curl";
  ignore exec;
  let req meth url headers body : Oauth_exec.http_request =
    { meth; url; headers; body }
  in
  curl_step st
    "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nX-Test: yes\r\n\r\n{\"ok\":true}"
    0;
  curl_line st (req "GET" "https://example.com/a" [] "") "curl.get";
  curl_step st
    "HTTP/1.1 201 Created\r\nContent-Type: text/plain\r\n\r\ncreated-body"
    0;
  curl_line st
    (req "POST" "https://example.com/b"
       [ ("Authorization", "Bearer tok"); ("X-Custom", "v1") ]
       "{\"a\":1}")
    "curl.post_body";
  curl_step st "HTTP/1.1 204 No Content\r\n\r\n" 0;
  curl_line st (req "POST" "https://example.com/c" [] "") "curl.post_empty";
  curl_step st
    "HTTP/1.1 200 Connection established\r\nProxy-Agent: test\r\n\r\nHTTP/1.1 200 OK\r\nContent-Type: text/plain\r\n\r\nvia-proxy"
    0;
  curl_line st (req "GET" "https://example.com/d" [] "") "curl.connect";
  curl_step st "" 7;
  curl_line st (req "GET" "https://example.com/e" [] "") "curl.exit7";
  curl_step st "" 7;
  curl_line st (req "DELETE" "https://example.com/f" [] "")
    "curl.transport_err";
  curl_step st "garbage without headers" 0;
  curl_line st (req "PUT" "https://example.com/g" [] "put-body")
    "curl.garbage";
  collect_curl_log st;
  dump_curllog st

let run_scenario id =
  let st = new_state () in
  let env = make_env st in
  let exec = Oauth_exec.create env in
  (match id with
  | 1 -> sc_helpers st exec
  | 2 -> sc_dpop st exec
  | 3 -> sc_rs256 st exec
  | 4 -> sc_supported st exec
  | 5 -> sc_copilot st exec
  | 6 -> sc_copilot_enterprise st exec
  | 7 -> sc_copilot_denied st exec
  | 8 -> sc_copilot_errors st exec
  | 9 -> sc_copilot_save_fail st exec
  | 10 -> sc_xai st exec
  | 11 -> sc_xai_errors st exec
  | 12 -> sc_openai_headless st exec
  | 13 -> sc_openai_headless_errors st exec
  | 14 -> sc_openai_browser st exec
  | 15 -> sc_openai_browser_fallback st exec
  | 16 -> sc_openai_browser_denied st exec
  | 17 -> sc_openai_browser_badstate st exec
  | 18 -> sc_gitlab_paste st exec
  | 19 -> sc_gitlab_loopback st exec
  | 20 -> sc_gitlab_errors st exec
  | 21 -> sc_gitlab_port_in_use st exec
  | 22 -> sc_poe st exec
  | 23 -> sc_poe_errors st exec
  | 24 -> sc_snowflake st exec
  | 25 -> sc_snowflake_errors st exec
  | 26 -> sc_google st exec
  | 27 -> sc_google_nonce_retry st exec
  | 28 -> sc_google_iat_retry st exec
  | 29 -> sc_google_errors st exec
  | 30 -> sc_google_reconsent st exec
  | 31 -> sc_chatgpt st exec
  | 32 -> sc_chatgpt_aud_array st exec
  | 33 -> sc_chatgpt_errors st exec
  | 34 -> sc_chatgpt_reconnect st exec
  | 35 -> sc_chatgpt_mismatch st exec
  | 36 -> sc_litellm st exec
  | 37 -> sc_litellm_errors st exec
  | 38 -> sc_litellm_reg_fail st exec
  | 39 -> sc_digitalocean st exec
  | 40 -> sc_digitalocean_errors st exec
  | 41 -> sc_console st exec
  | 42 -> sc_console_errors st exec
  | 43 -> sc_executor_misc st exec
  | 44 -> sc_label_override st exec
  | 45 -> sc_command st exec
  | 46 -> sc_command_errors st exec
  | 47 -> sc_refresh_dispatch st exec
  | 48 -> sc_refresh_gitlab st exec
  | 49 -> sc_refresh_others st exec
  | 50 -> sc_refresh_chatgpt st exec
  | 51 -> sc_refresh_google st exec
  | 52 -> sc_refresh_console_litellm st exec
  | 53 -> sc_revoke st exec
  | 54 -> sc_revoke_chatgpt_litellm st exec
  | 55 -> sc_resolve_basic st exec
  | 56 -> sc_resolve_refresh st exec
  | 57 -> sc_resolve_errors st exec
  | 58 -> sc_resolve_changed st exec
  | 59 -> sc_remove st exec
  | 60 -> sc_curl st exec
  | _ -> ());
  Printf.printf "DONE\n%!"

let () =
  let id =
    if Array.length Sys.argv > 1 then
      Option.value (int_of_string_opt Sys.argv.(1)) ~default:0
    else 0
  in
  run_scenario id
