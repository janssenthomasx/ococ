(* Scripted Mcp_remote double for the identity differential:
   the pure surface lib/identity.ml calls, copied verbatim
   from lib/mcp_remote.ml; new_state/new_code_verifier return
   scripted entropy instead of /dev/urandom. *)

let test_state = ref "test-state"
let test_verifier = ref "test-verifier"


type url_parts = {
  scheme : string;
  authority : string;
  path : string;
  query : string option;
}

let parse_url url =
  match String.index_opt url ':' with
  | None -> None
  | Some colon ->
      let scheme = String.sub url 0 colon in
      let rest = String.sub url (colon + 1) (String.length url - colon - 1) in
      if String.length rest < 2 || String.sub rest 0 2 <> "//" then None
      else
        let rest = String.sub rest 2 (String.length rest - 2) in
        let authority_end =
          let rec find i =
            if i >= String.length rest then i
            else if rest.[i] = '/' || rest.[i] = '?' || rest.[i] = '#' then i
            else find (i + 1)
          in
          find 0
        in
        let authority = String.sub rest 0 authority_end in
        let tail =
          String.sub rest authority_end (String.length rest - authority_end)
        in
        let tail =
          match String.index_opt tail '#' with
          | Some i -> String.sub tail 0 i
          | None -> tail
        in
        let path, query =
          match String.index_opt tail '?' with
          | Some i ->
              ( String.sub tail 0 i,
                Some (String.sub tail (i + 1) (String.length tail - i - 1)) )
          | None -> (tail, None)
        in
        Some { scheme; authority; path; query }

let origin_of parts = parts.scheme ^ "://" ^ parts.authority

(* mcp/target.ts dialUrl: servers that bundle their own Code Mode
   expose raw tools when dialed with ?codemode=false, which is what
   ours wants. [None] dials the configured URL as is; the configured
   URL stays the OAuth identity. *)

let strip_trailing_slash text =
  let n = String.length text in
  if n > 0 && text.[n - 1] = '/' then String.sub text 0 (n - 1) else text

(* RFC 9728: the well-known suffix is inserted between origin and
   the resource path. *)

let authorization_server_metadata_urls issuer =
  match parse_url issuer with
  | None -> []
  | Some parts ->
      let path = if parts.path = "/" then "" else strip_trailing_slash parts.path in
      [
        origin_of parts ^ "/.well-known/oauth-authorization-server" ^ path;
        origin_of parts ^ "/.well-known/openid-configuration" ^ path;
        strip_trailing_slash issuer ^ "/.well-known/openid-configuration";
      ]

(* The resource named for the token request: the configured URL
   without fragment when the server publishes none; a published
   resource must cover it. *)

let url_encode text =
  let buf = Buffer.create (String.length text) in
  String.iter
    (fun c ->
      match c with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' | '~' ->
          Buffer.add_char buf c
      | c -> Buffer.add_string buf (Printf.sprintf "%%%02X" (Char.code c)))
    text;
  Buffer.contents buf

let form_encode fields =
  fields
  |> List.map (fun (key, value) -> url_encode key ^ "=" ^ url_encode value)
  |> String.concat "&"

let query_params url =
  match parse_url url with
  | Some { query = Some query; _ } ->
      query |> String.split_on_char '&'
      |> List.filter_map (fun pair ->
             match String.index_opt pair '=' with
             | Some i ->
                 Some
                   ( String.sub pair 0 i,
                     String.sub pair (i + 1) (String.length pair - i - 1) )
             | None -> Some (pair, ""))
  | _ -> []


let sha256 text =
  let k =
    [|
      0x428a2f98l; 0x71374491l; 0xb5c0fbcfl; 0xe9b5dba5l; 0x3956c25bl;
      0x59f111f1l; 0x923f82a4l; 0xab1c5ed5l; 0xd807aa98l; 0x12835b01l;
      0x243185bel; 0x550c7dc3l; 0x72be5d74l; 0x80deb1fel; 0x9bdc06a7l;
      0xc19bf174l; 0xe49b69c1l; 0xefbe4786l; 0x0fc19dc6l; 0x240ca1ccl;
      0x2de92c6fl; 0x4a7484aal; 0x5cb0a9dcl; 0x76f988dal; 0x983e5152l;
      0xa831c66dl; 0xb00327c8l; 0xbf597fc7l; 0xc6e00bf3l; 0xd5a79147l;
      0x06ca6351l; 0x14292967l; 0x27b70a85l; 0x2e1b2138l; 0x4d2c6dfcl;
      0x53380d13l; 0x650a7354l; 0x766a0abbl; 0x81c2c92el; 0x92722c85l;
      0xa2bfe8a1l; 0xa81a664bl; 0xc24b8b70l; 0xc76c51a3l; 0xd192e819l;
      0xd6990624l; 0xf40e3585l; 0x106aa070l; 0x19a4c116l; 0x1e376c08l;
      0x2748774cl; 0x34b0bcb5l; 0x391c0cb3l; 0x4ed8aa4al; 0x5b9cca4fl;
      0x682e6ff3l; 0x748f82eel; 0x78a5636fl; 0x84c87814l; 0x8cc70208l;
      0x90befffal; 0xa4506cebl; 0xbef9a3f7l; 0xc67178f2l;
    |]
  in
  let h =
    [|
      0x6a09e667l; 0xbb67ae85l; 0x3c6ef372l; 0xa54ff53al; 0x510e527fl;
      0x9b05688cl; 0x1f83d9abl; 0x5be0cd19l;
    |]
  in
  let ( +: ) = Int32.add in
  let rotr x n =
    Int32.logor (Int32.shift_right_logical x n) (Int32.shift_left x (32 - n))
  in
  let len = String.length text in
  let padded_len = ((len + 9 + 63) / 64) * 64 in
  let msg = Bytes.make padded_len '\000' in
  Bytes.blit_string text 0 msg 0 len;
  Bytes.set msg len '\128';
  let bits = Int64.mul (Int64.of_int len) 8L in
  for i = 0 to 7 do
    Bytes.set msg (padded_len - 1 - i)
      (Char.chr
         (Int64.to_int (Int64.logand (Int64.shift_right_logical bits (8 * i)) 0xffL)))
  done;
  let w = Array.make 64 0l in
  for block = 0 to padded_len / 64 - 1 do
    for i = 0 to 15 do
      let o = (block * 64) + (i * 4) in
      w.(i) <-
        Int32.logor
          (Int32.shift_left (Int32.of_int (Char.code (Bytes.get msg o))) 24)
          (Int32.logor
             (Int32.shift_left (Int32.of_int (Char.code (Bytes.get msg (o + 1)))) 16)
             (Int32.logor
                (Int32.shift_left (Int32.of_int (Char.code (Bytes.get msg (o + 2)))) 8)
                (Int32.of_int (Char.code (Bytes.get msg (o + 3))))))
    done;
    for i = 16 to 63 do
      let s0 =
        Int32.logxor (rotr w.(i - 15) 7)
          (Int32.logxor (rotr w.(i - 15) 18)
             (Int32.shift_right_logical w.(i - 15) 3))
      in
      let s1 =
        Int32.logxor (rotr w.(i - 2) 17)
          (Int32.logxor (rotr w.(i - 2) 19)
             (Int32.shift_right_logical w.(i - 2) 10))
      in
      w.(i) <- w.(i - 16) +: s0 +: w.(i - 7) +: s1
    done;
    let a = ref h.(0) and b = ref h.(1) and c = ref h.(2) and d = ref h.(3) in
    let e = ref h.(4) and f = ref h.(5) and g = ref h.(6) and hh = ref h.(7) in
    for i = 0 to 63 do
      let s1 = Int32.logxor (rotr !e 6) (Int32.logxor (rotr !e 11) (rotr !e 25)) in
      let ch =
        Int32.logxor (Int32.logand !e !f)
          (Int32.logand (Int32.lognot !e) !g)
      in
      let t1 = !hh +: s1 +: ch +: k.(i) +: w.(i) in
      let s0 = Int32.logxor (rotr !a 2) (Int32.logxor (rotr !a 13) (rotr !a 22)) in
      let maj =
        Int32.logxor (Int32.logand !a !b)
          (Int32.logxor (Int32.logand !a !c) (Int32.logand !b !c))
      in
      let t2 = s0 +: maj in
      hh := !g; g := !f; f := !e; e := !d +: t1;
      d := !c; c := !b; b := !a; a := t1 +: t2
    done;
    h.(0) <- h.(0) +: !a; h.(1) <- h.(1) +: !b;
    h.(2) <- h.(2) +: !c; h.(3) <- h.(3) +: !d;
    h.(4) <- h.(4) +: !e; h.(5) <- h.(5) +: !f;
    h.(6) <- h.(6) +: !g; h.(7) <- h.(7) +: !hh
  done;
  let out = Bytes.create 32 in
  Array.iteri
    (fun i value ->
      for j = 0 to 3 do
        Bytes.set out ((i * 4) + j)
          (Char.chr
             (Int32.to_int
                (Int32.logand
                   (Int32.shift_right_logical value (24 - (8 * j)))
                   0xffl)))
      done)
    h;
  Bytes.to_string out

let base64url text =
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"
  in
  let buf = Buffer.create ((String.length text + 2) / 3 * 4) in
  let n = String.length text in
  let rec loop i =
    if i < n then begin
      let a = Char.code text.[i] in
      let b = if i + 1 < n then Char.code text.[i + 1] else 0 in
      let c = if i + 2 < n then Char.code text.[i + 2] else 0 in
      Buffer.add_char buf alphabet.[a lsr 2];
      Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      if i + 1 < n then
        Buffer.add_char buf alphabet.[((b land 15) lsl 2) lor (c lsr 6)];
      if i + 2 < n then Buffer.add_char buf alphabet.[c land 63];
      loop (i + 3)
    end
  in
  loop 0;
  Buffer.contents buf

(* Standard padded base64, for HTTP Basic client authentication. *)
let base64_encode text =
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let buf = Buffer.create ((String.length text + 2) / 3 * 4) in
  let n = String.length text in
  let rec loop i =
    if i < n then begin
      let a = Char.code text.[i] in
      let b = if i + 1 < n then Char.code text.[i + 1] else 0 in
      let c = if i + 2 < n then Char.code text.[i + 2] else 0 in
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


let new_state () = !test_state
let new_code_verifier () = !test_verifier
let code_challenge verifier = base64url (sha256 verifier)


type server_metadata = {
  issuer : string option;
  authorization_endpoint : string option;
  token_endpoint : string option;
  registration_endpoint : string option;
  scopes_supported : string list;
  client_id_metadata_document_supported : bool;
  token_endpoint_auth_methods_supported : string list;
}

let string_field fields key =
  match List.assoc_opt key fields with
  | Some (Json.String text) -> Some text
  | _ -> None

let string_list_field fields key =
  match List.assoc_opt key fields with
  | Some (Json.Array items) ->
      List.filter_map (function Json.String text -> Some text | _ -> None) items
  | _ -> []

(* token_endpoint_auth_methods_supported absent (or not a string
   array) decodes as [], meaning "undeclared": it is not evidence
   that "none" is supported (the CIMD check below requires an
   explicit "none"), and token auth negotiation applies its
   undeclared default instead. The identity and MCP test fixtures
   both omit the field. *)
let decode_server_metadata = function
  | Json.Object fields ->
      Some
        {
          issuer = string_field fields "issuer";
          authorization_endpoint = string_field fields "authorization_endpoint";
          token_endpoint = string_field fields "token_endpoint";
          registration_endpoint = string_field fields "registration_endpoint";
          scopes_supported = string_list_field fields "scopes_supported";
          client_id_metadata_document_supported =
            (match List.assoc_opt "client_id_metadata_document_supported" fields with
             | Some (Json.Bool flag) -> flag
             | _ -> false);
          token_endpoint_auth_methods_supported =
            string_list_field fields "token_endpoint_auth_methods_supported";
        }
  | _ -> None

(* Discovery issuer validation (McpOAuth.discoverMetadata over the
   SDK's discoverAuthorizationServerMetadata): RFC 8414 section 3.3
   holds the metadata issuer to the authorization server URL it was
   discovered for. The SDK compares against that URL as parsed
   (hence the trailing slash URL parsing adds to an origin), and
   opencode's slashOnly retry additionally forgives one trailing
   slash the server adds to its own issuer, and nothing else: the
   MCP fixture's issuer "/" is accepted, "/other" is an issuer
   mismatch. Net effect, implemented here: normalize the expected
   URL the way URL parsing does (scheme/host case, default port,
   origin path), then compare with at most one trailing slash
   stripped from each side. The received issuer is compared as
   published, not normalized. *)
let strip_one_trailing_slash text =
  let n = String.length text in
  if n > 0 && text.[n - 1] = '/' then String.sub text 0 (n - 1) else text

let normalize_expected_issuer expected =
  match parse_url expected with
  | None -> expected
  | Some parts ->
      let scheme = String.lowercase_ascii parts.scheme in
      let authority = String.lowercase_ascii parts.authority in
      let authority =
        let suffix =
          match scheme with "https" -> ":443" | "http" -> ":80" | _ -> ""
        in
        if
          suffix <> ""
          && String.length authority > String.length suffix
          && String.sub authority
               (String.length authority - String.length suffix)
               (String.length suffix)
             = suffix
        then
          String.sub authority 0 (String.length authority - String.length suffix)
        else authority
      in
      let path = if parts.path = "/" then "" else parts.path in
      scheme ^ "://" ^ authority ^ path
      ^ match parts.query with Some query -> "?" ^ query | None -> ""

let issuer_matches ~expected ~received =
  strip_one_trailing_slash (normalize_expected_issuer expected)
  = strip_one_trailing_slash received

let validate_metadata_issuer ~expected metadata =
  match metadata.issuer with
  | Some received when issuer_matches ~expected ~received -> Ok ()
  | Some received ->
      Error
        (Printf.sprintf "Issuer mismatch: expected %s, received %s"
           (normalize_expected_issuer expected) received)
  | None ->
      Error
        (Printf.sprintf "Issuer mismatch: expected %s, received no issuer"
           (normalize_expected_issuer expected))


let authorization_url ~endpoint ~client_id ~redirect_uri ~scope ~state
    ~verifier ~resource =
  let params =
    [
      ("response_type", "code");
      ("client_id", client_id);
      ("redirect_uri", redirect_uri);
      ("state", state);
      ("code_challenge", code_challenge verifier);
      ("code_challenge_method", "S256");
    ]
    @ (match scope with Some scope -> [ ("scope", scope) ] | None -> [])
    @ match resource with Some resource -> [ ("resource", resource) ] | None -> []
  in
  let separator = if String.contains endpoint '?' then "&" else "?" in
  endpoint ^ separator ^ form_encode params

(* redirectToAuthorization guards the scheme and adds Google's
   access_type=offline when absent. *)
let prepare_authorization_url ~server_url url =
  match parse_url url with
  | Some parts when parts.scheme = "http" || parts.scheme = "https" ->
      let host =
        match String.index_opt parts.authority ':' with
        | Some i -> String.sub parts.authority 0 i
        | None -> parts.authority
      in
      if
        host = "accounts.google.com"
        && not (List.mem_assoc "access_type" (query_params url))
      then
        Ok
          (url
          ^ (if String.contains url '?' then "&" else "?")
          ^ "access_type=offline")
      else Ok url
  | Some parts ->
      Error
        (Printf.sprintf
           "MCP server \"%s\" returned a %s: authorization URL; only http and https are supported"
           server_url parts.scheme)
  | None ->
      Error
        (Printf.sprintf
           "MCP server \"%s\" returned an invalid authorization URL" server_url)


type token_auth_method =
  | Client_secret_basic
  | Client_secret_post
  | Token_auth_none

let token_auth_method_name = function
  | Client_secret_basic -> "client_secret_basic"
  | Client_secret_post -> "client_secret_post"
  | Token_auth_none -> "none"

let token_auth_method_of_name = function
  | "client_secret_basic" -> Some Client_secret_basic
  | "client_secret_post" -> Some Client_secret_post
  | "none" -> Some Token_auth_none
  | _ -> None

let select_token_auth_method ~supported ~registered_method ~client_secret =
  match client_secret with
  | None | Some "" -> Token_auth_none
  | Some _ -> (
      match Option.bind registered_method token_auth_method_of_name with
      | Some method_ -> method_
      | None ->
          if List.mem "client_secret_basic" supported then
            Client_secret_basic
          else if List.mem "client_secret_post" supported then
            Client_secret_post
          else if supported <> [] && List.mem "none" supported then
            Token_auth_none
          else Client_secret_post)

(* The headers and body fields that authenticate the client.
   Basic carries the credentials in the Authorization header only
   (推定: client_id is not repeated in the body), each part
   percent-encoded before base64 as RFC 6749 section 2.3.1
   requires; post and none put client_id (and the secret) in the
   body and send no header. *)
let token_client_auth ~supported ~registered_method ~client_id ~client_secret =
  match
    select_token_auth_method ~supported ~registered_method ~client_secret
  with
  | Client_secret_basic ->
      let secret = Option.value ~default:"" client_secret in
      ( [ ( "Authorization",
            "Basic "
            ^ base64_encode (url_encode client_id ^ ":" ^ url_encode secret) )
        ],
        [] )
  | Client_secret_post ->
      ( [],
        [ ("client_id", client_id);
          ("client_secret", Option.value ~default:"" client_secret) ] )
  | Token_auth_none -> ([], [ ("client_id", client_id) ])


type oauth_error = { code : string; message : string; uri : string option }

let parse_oauth_error body =
  let server_error =
    { code = "server_error"; message = "server_error"; uri = None }
  in
  match Json.parse body with
  | Ok (Json.Object fields) -> (
      match string_field fields "error" with
      | Some code when code <> "" ->
          {
            code;
            message =
              (match string_field fields "error_description" with
               | Some description when description <> "" -> description
               | _ -> code);
            uri = string_field fields "error_uri";
          }
      | _ -> server_error)
  | _ -> server_error

(* toCredential: expires 0 means no lifetime; metadata keeps what a
   refresh or the next login reads. *)
