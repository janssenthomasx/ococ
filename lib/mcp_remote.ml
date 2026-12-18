let () = Sys.set_signal Sys.sigpipe Sys.Signal_ignore

(* MCP remote (streamable HTTP) transport and OAuth, mirroring
   opencode:
   - transport: core/src/mcp/client.ts opens a
     StreamableHTTPClientTransport with the configured headers and
     an auth provider; the legacy session id minted by the server
     (Mcp-Session-Id) is held by the transport, a 404 (without a
     JSON-RPC method-not-found body) or the 400 texts of a restarted
     single-session server mean the session expired, termination is
     an explicit DELETE bounded by TERMINATE_TIMEOUT (1000ms), and a
     401 the provider cannot recover from ends in needs_auth while a
     403 for more scope only fails the one request.
   - OAuth: core/src/mcp/oauth.ts. A connection never starts a
     login: it presents the selected credential's access token,
     refreshes ahead of expiry (30s) only with saved discovery, and
     on 401 refreshes once; a refresh rejected with invalid_grant /
     invalid_client / unauthorized_client after a 401 signs the
     credential out, ahead of expiry it only marks the refresh
     token spent. Login (authorize) discovers the authorization
     server (RFC 9728 protected-resource metadata, then RFC 8414 /
     OpenID metadata, or a configured auth_server_metadata_url),
     registers a client (static client_id, CIMD, or dynamic
     registration with both loopback redirect spellings), opens the
     authorization URL with PKCE S256 and a random state, and
     exchanges the callback code; the stored credential metadata
     keeps serverUrl/tokenType/scope/issuer/discovery/client.
   - CLI text: cli/src/commands/handlers/mcp/auth.ts and logout.ts.

   The 2026-07-28 revision mirrors client.ts: auto probes
   server/discover (5s capped by startup; an unanswered probe, a
   5xx or a method-not-found answer falls back to legacy
   initialize with what is left of the startup timeout), modern
   requests carry the protocol envelope and no session id, input
   arrives as input_required results answered and retried, and
   list changes arrive on a subscriptions/listen stream that
   reopens with backoff and relists. Legacy notifications arrive
   on the standalone GET stream. Requests stream through the engine so
   server-initiated elicitation is answered while the response is
   still open.

   HTTP goes through Http_engine (sqrequest, curl fallback) like
   provider_transport: headers (including the bearer token) travel
   on stdin / in a curl config pipe, never argv. The OAuth flow is a state
   machine over injected steps so it can be driven by mocks; the
   browser/loopback listener wiring is the caller's. *)

(* ---------- errors ---------- *)

type challenge = {
  resource_metadata_url : string option;
  scope : string option;
}

type error =
  | Needs_auth of { server : string; message : string; challenge : challenge }
  | Session_expired of { server : string }
  | Request_interrupted of { server : string }
  | Reply_lost of { server : string }
  | Http of { status : int; message : string }
  | Rpc of string
  | Rpc_code of { code : int; message : string }
  | Transport of string

type connect_error = { error : error; refusal : Mcp.connect_refusal option }

let error_to_string = function
  | Needs_auth { message; _ } -> message
  | Session_expired { server } ->
      Printf.sprintf "MCP server session expired: %s" server
  | Request_interrupted { server } ->
      Printf.sprintf
        "MCP request to %s was interrupted when the connection was replaced"
        server
  | Reply_lost { server } ->
      Printf.sprintf
        "MCP request to %s lost its reply: the response stream ended and \
         could not be resumed"
        server
  | Http { status; message } -> Printf.sprintf "HTTP %d: %s" status message
  | Rpc message -> message
  | Rpc_code { message; _ } -> message
  | Transport message -> message

let status_of_error = function
  | Needs_auth { message; _ } -> Mcp.Needs_auth message
  | error -> Mcp.Failed (error_to_string error)

let requires_authorization url =
  Printf.sprintf "MCP server \"%s\" requires user authorization" url

(* ---------- WWW-Authenticate ---------- *)

let parse_www_authenticate value =
  let params = ref [] in
  let n = String.length value in
  let i = ref 0 in
  let skip () =
    while !i < n && (value.[!i] = ' ' || value.[!i] = ',' || value.[!i] = '\t')
    do
      incr i
    done
  in
  skip ();
  (* scheme *)
  while !i < n && value.[!i] <> ' ' && value.[!i] <> '\t' do
    incr i
  done;
  let rec loop () =
    skip ();
    if !i < n then begin
      let start = !i in
      while !i < n && value.[!i] <> '=' && value.[!i] <> ',' do
        incr i
      done;
      if !i < n && value.[!i] = '=' then begin
        let key =
          String.lowercase_ascii (String.trim (String.sub value start (!i - start)))
        in
        incr i;
        skip ();
        let v =
          if !i < n && value.[!i] = '"' then begin
            incr i;
            let buf = Buffer.create 32 in
            while !i < n && value.[!i] <> '"' do
              if value.[!i] = '\\' && !i + 1 < n then incr i;
              Buffer.add_char buf value.[!i];
              incr i
            done;
            if !i < n then incr i;
            Buffer.contents buf
          end
          else begin
            let start = !i in
            while !i < n && value.[!i] <> ',' && value.[!i] <> ' ' do
              incr i
            done;
            String.sub value start (!i - start)
          end
        in
        params := (key, v) :: !params;
        loop ()
      end
    end
  in
  loop ();
  {
    resource_metadata_url = List.assoc_opt "resource_metadata" !params;
    scope = List.assoc_opt "scope" !params;
  }

let challenge_of_headers headers =
  match
    List.find_opt
      (fun (name, _) -> String.lowercase_ascii name = "www-authenticate")
      headers
  with
  | Some (_, value) -> parse_www_authenticate value
  | None -> { resource_metadata_url = None; scope = None }

(* ---------- URL helpers ---------- *)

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
let hostname_of authority =
  let hostport =
    match String.rindex_opt authority '@' with
    | Some at ->
        String.sub authority (at + 1) (String.length authority - at - 1)
    | None -> authority
  in
  if String.length hostport > 0 && hostport.[0] = '[' then
    match String.index_opt hostport ']' with
    | Some close -> String.sub hostport 0 (close + 1)
    | None -> hostport
  else
    match String.index_opt hostport ':' with
    | Some colon -> String.sub hostport 0 colon
    | None -> hostport

(* These servers reject any unknown query parameter and have no Code
   Mode of their own, so adding ?codemode=false only costs a failed
   request before the retry at the configured URL. *)
let rejects_unknown_query hostname =
  let ends_with suffix =
    String.length hostname >= String.length suffix
    && String.sub hostname
         (String.length hostname - String.length suffix)
         (String.length suffix)
       = suffix
  in
  (* Google Workspace MCP (gmailmcp, drivemcp, calendarmcp, ...)
     returns 404. *)
  ends_with ".googleapis.com"
  (* Zoho MCP gateways (zohomcp.com, zohomcp.eu, ...) return 400. *)
  || (let labels = String.split_on_char '.' hostname in
      match labels with
      | "zohomcp" :: rest -> rest <> []
      | _ :: "zohomcp" :: rest -> rest <> []
      | _ -> false)
  (* Dropbox MCP returns 429, which the configured-URL retry does
     not cover. *)
  || hostname = "mcp.dropbox.com"
  (* Loopback servers run on this machine (Figma Desktop's Dev Mode
     MCP returns 404), so they are not hosted Code Mode servers. *)
  || hostname = "localhost" || hostname = "[::1]"
  || (match String.split_on_char '.' hostname with
      | [ "127"; a; b; c ] ->
          List.for_all
            (fun part ->
              part <> ""
              && String.for_all (fun ch -> ch >= '0' && ch <= '9') part)
            [ a; b; c ]
      | _ -> false)

let dial_url ~codemode url =
  if codemode = Some false then None
  else
    match parse_url url with
    | None -> None
    | Some parts ->
        if
          (match parts.query with Some q -> List.exists (fun pair -> pair = "codemode" || (String.length pair > 9 && String.sub pair 0 9 = "codemode=")) (String.split_on_char '&' q) | None -> false)
          || rejects_unknown_query (hostname_of parts.authority)
        then None
        else
          let base, fragment =
            match String.index_opt url '#' with
            | Some i ->
                ( String.sub url 0 i,
                  String.sub url i (String.length url - i) )
            | None -> (url, "")
          in
          Some
            (base
            ^ (if String.contains base '?' then "&" else "?")
            ^ "codemode=false" ^ fragment)

(* Some servers echo the ?codemode=false a connection dialed with
   back as their protected resource. Drops only that parameter, so a
   refresh names the same resource the login did. *)
let without_dial_params ~resource ~configured =
  match (parse_url resource, parse_url configured) with
  | Some resource_parts, Some configured_parts
    when origin_of resource_parts = origin_of configured_parts
         && resource_parts.path = configured_parts.path
         && (match configured_parts.query with Some q -> not (List.exists (fun pair -> pair = "codemode" || (String.length pair > 9 && String.sub pair 0 9 = "codemode=")) (String.split_on_char '&' q)) | None -> true) ->
      let kept =
        match resource_parts.query with
        | None -> []
        | Some query ->
            query |> String.split_on_char '&'
            |> List.filter_map (fun pair ->
                   match String.index_opt pair '=' with
                   | Some i ->
                       let key = String.sub pair 0 i in
                       if key = "codemode" then None
                       else
                         Some
                           ( key,
                             String.sub pair (i + 1)
                               (String.length pair - i - 1) )
                   | None -> if pair = "codemode" then None else Some (pair, ""))
      in
      origin_of resource_parts ^ resource_parts.path
      ^
      (match kept with
       | [] -> ""
       | pairs ->
           "?"
           ^ String.concat "&"
               (List.map (fun (key, value) -> key ^ "=" ^ value) pairs))
  | _ -> resource


let strip_trailing_slash text =
  let n = String.length text in
  if n > 0 && text.[n - 1] = '/' then String.sub text 0 (n - 1) else text

(* RFC 9728: the well-known suffix is inserted between origin and
   the resource path. *)
let protected_resource_metadata_url url =
  match parse_url url with
  | None -> None
  | Some parts ->
      let path = if parts.path = "/" then "" else parts.path in
      Some (origin_of parts ^ "/.well-known/oauth-protected-resource" ^ path)

(* RFC 8414 / OpenID Connect discovery candidates for an issuer. *)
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
let select_resource ~configured ~published =
  let identity =
    match String.index_opt configured '#' with
    | Some i -> String.sub configured 0 i
    | None -> configured
  in
  match published with
  | None -> Ok identity
  | Some resource ->
      (* A resource echoing the dialed ?codemode=false covers the
         configured identity once that parameter is dropped. *)
      let stripped = without_dial_params ~resource ~configured:identity in
      let covers =
        stripped = identity
        || (String.length identity > String.length stripped
           && String.sub identity 0 (String.length stripped) = stripped
           && identity.[String.length stripped] = '/')
      in
      if covers then Ok stripped
      else
        Error
          (Printf.sprintf "Protected resource %s does not cover %s" resource
             identity)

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

let percent_decode text =
  let buf = Buffer.create (String.length text) in
  let rec loop i =
    if i < String.length text then
      if text.[i] = '%' && i + 2 < String.length text then
        match int_of_string_opt ("0x" ^ String.sub text (i + 1) 2) with
        | Some code ->
            Buffer.add_char buf (Char.chr code);
            loop (i + 3)
        | None ->
            Buffer.add_char buf text.[i];
            loop (i + 1)
      else if text.[i] = '+' then begin
        Buffer.add_char buf ' ';
        loop (i + 1)
      end
      else begin
        Buffer.add_char buf text.[i];
        loop (i + 1)
      end
  in
  loop 0;
  Buffer.contents buf

(* ---------- SHA-256 / base64url / PKCE ---------- *)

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

let random_bytes count =
  let ic = open_in_bin "/dev/urandom" in
  let bytes = Bytes.create count in
  really_input ic bytes 0 count;
  close_in ic;
  Bytes.to_string bytes

(* state is 32 random bytes, base64url (oauth.ts authorize). *)
let new_state () = base64url (random_bytes 32)
let new_code_verifier () = base64url (random_bytes 32)
let code_challenge verifier = base64url (sha256 verifier)

(* ---------- OAuth discovery / metadata ---------- *)

let client_metadata_url = "https://opencode.ai/oauth/opencode/client.json"
let refresh_ahead_ms = 30_000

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

type resource_metadata = {
  resource : string option;
  authorization_servers : string list;
  scopes_supported : string list;
}

let decode_resource_metadata = function
  | Json.Object fields ->
      Some
        {
          resource = string_field fields "resource";
          authorization_servers =
            string_list_field fields "authorization_servers";
          scopes_supported = string_list_field fields "scopes_supported";
        }
  | _ -> None

type discovery = {
  authorization_server : string;
  metadata : server_metadata option;
  resource : string option;
}

(* CIMD needs the server to advertise it and accept public clients,
   and a configured client_id / redirect_uri always wins. *)
let registration_kind ~oauth ~metadata =
  let configured =
    match oauth with
    | Mcp.Oauth_config config -> config
    | Mcp.Oauth_default | Mcp.Oauth_disabled ->
        {
          Mcp.client_id = None;
          client_secret = None;
          scope = None;
          callback_port = None;
          redirect_uri = None;
          auth_server_metadata_url = None;
        }
  in
  if configured.client_id <> None then `Static
  else if
    configured.redirect_uri = None
    &&
    match metadata with
    | Some metadata ->
        metadata.client_id_metadata_document_supported
        && List.mem "none" metadata.token_endpoint_auth_methods_supported
    | None -> false
  then `Cimd
  else `Dynamic

(* provider() clientMetadata *)
let client_metadata ~redirect_uris ~scope ~has_secret =
  Json.Object
    ([
       ( "redirect_uris",
         Json.Array (List.map (fun uri -> Json.String uri) redirect_uris) );
       ("client_name", Json.String "opencode");
       ("client_uri", Json.String "https://opencode.ai");
       ( "logo_uri",
         Json.String "https://opencode.ai/web-app-manifest-512x512.png" );
       ( "grant_types",
         Json.Array [ Json.String "authorization_code"; Json.String "refresh_token" ] );
       ("response_types", Json.Array [ Json.String "code" ]);
       ( "token_endpoint_auth_method",
         Json.String (if has_secret then "client_secret_post" else "none") );
     ]
    @ match scope with
      | Some scope -> [ ("scope", Json.String scope) ]
      | None -> [])

type client_information = {
  client_id : string;
  client_secret : string option;
  redirect_uris : string list option;
  raw : Json.t;
}

let decode_client_information = function
  | Json.Object fields as raw -> (
      match string_field fields "client_id" with
      | Some client_id ->
          Some
            {
              client_id;
              client_secret = string_field fields "client_secret";
              redirect_uris =
                (match List.assoc_opt "redirect_uris" fields with
                 | Some (Json.Array _) ->
                     Some (string_list_field fields "redirect_uris")
                 | _ -> None);
              raw;
            }
      | None -> None)
  | _ -> None

(* A client without registered redirect URIs (CIMD) is not tied to
   one port; otherwise every redirect of this login must be listed. *)
let covers_redirects client registered =
  match client.redirect_uris with
  | None -> true
  | Some uris -> List.for_all (fun uri -> List.mem uri uris) registered

let loopback_redirects ~port ~path =
  [
    Printf.sprintf "http://127.0.0.1:%d%s" port path;
    Printf.sprintf "http://localhost:%d%s" port path;
  ]

(* ---------- authorization request / callback ---------- *)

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

type callback =
  | Callback_code of { code : string; iss : string option; host : string option }
  | Callback_wait (* no OAuth parameters: keep waiting *)
  | Callback_cancelled
  | Callback_error of string

let parse_callback ~state ~host url =
  let params =
    query_params url
    |> List.map (fun (key, value) -> (key, percent_decode value))
  in
  let get key = List.assoc_opt key params in
  match get "error_description" with
  | Some description -> Callback_error description
  | None -> (
      match get "error" with
      | Some error ->
          if error = "access_denied" && get "state" = Some state then
            Callback_cancelled
          else Callback_error error
      | None -> (
          match (get "state", get "code") with
          | None, None -> Callback_wait
          | Some returned, _ when returned <> state ->
              Callback_error "OAuth state mismatch"
          | _, None -> Callback_error "Missing authorization code"
          | _, Some code ->
              Callback_code { code; iss = get "iss"; host }))

(* ---------- token exchange / refresh ---------- *)

type tokens = {
  access_token : string;
  refresh_token : string option;
  expires_in : int option;
  scope : string option;
  token_type : string option;
  issuer : string option;
}

let decode_tokens = function
  | Json.Object fields -> (
      match string_field fields "access_token" with
      | Some access_token ->
          Ok
            {
              access_token;
              refresh_token = string_field fields "refresh_token";
              expires_in =
                (match List.assoc_opt "expires_in" fields with
                 | Some value -> Json.as_int value
                 | None -> None);
              scope = string_field fields "scope";
              token_type = string_field fields "token_type";
              issuer = string_field fields "issuer";
            }
      | None -> Error "OAuth token response did not include an access_token")
  | _ -> Error "OAuth token response was not an object"

(* Token-endpoint client authentication, as the SDK's
   exchangeAuthorization / refreshAuthorization negotiate it from
   the metadata's token_endpoint_auth_methods_supported. The
   originals pass the SDK a client_information of just client_id
   plus client_secret when configured (identity oidc.ts client();
   mcp/oauth.ts provider() also declares
   token_endpoint_auth_method client_secret_post / none in the
   registration metadata), and neither fixture declares
   token_endpoint_auth_methods_supported or uses a secret, so the
   secret cases are inferred (推定):
   - no secret (or an empty one, which oidc.ts client() drops):
     "none", the body carries client_id only;
   - a method the registration settled on
     (token_endpoint_auth_method in the stored client information)
     wins over negotiation, since the server registered the client
     for that method -- this keeps a dynamically registered
     client_secret_post client on post even when basic is also
     advertised;
   - otherwise, with a secret, client_secret_basic is preferred
     when advertised (推定: RFC 6749's recommended method), then
     client_secret_post, then "none" when that is all the server
     advertises (the secret is then not sent);
   - when the server declares no methods, or none this client can
     use (e.g. only private_key_jwt), the fallback is
     client_secret_post (推定: the SDK's backwards-compatible
     default, matching the method oauth.ts registers and this
     replica's previous behavior; RFC 8414's own default of basic
     is not assumed). *)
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

let registered_token_auth_method client =
  match client.raw with
  | Json.Object fields -> string_field fields "token_endpoint_auth_method"
  | _ -> None

(* A full token request: grant fields (without client auth) plus
   the negotiated client authentication. Returns (headers, body);
   callers must send both, since basic lives in the header. *)
let token_request ~supported ~client fields =
  let headers, auth_fields =
    token_client_auth ~supported
      ~registered_method:(registered_token_auth_method client)
      ~client_id:client.client_id ~client_secret:client.client_secret
  in
  (headers, form_encode (fields @ auth_fields))

(* Body-only form for callers that cannot send the auth header
   yet: negotiation is limited to what a body can express, so a
   secret goes as client_secret_post (or "none" without one),
   exactly as before. Callers with discovery metadata should use
   token_request so basic is available. *)
let token_request_body ~grant ~client ~redirect_uri ~code ~verifier
    ~refresh_token ~scope ~resource =
  let _, auth_fields =
    token_client_auth ~supported:[] ~registered_method:None
      ~client_id:client.client_id ~client_secret:client.client_secret
  in
  let fields =
    [ ("grant_type", grant) ]
    @ auth_fields
    @ (match code with Some code -> [ ("code", code) ] | None -> [])
    @ (match redirect_uri with
       | Some uri -> [ ("redirect_uri", uri) ]
       | None -> [])
    @ (match verifier with
       | Some verifier -> [ ("code_verifier", verifier) ]
       | None -> [])
    @ (match refresh_token with
       | Some token -> [ ("refresh_token", token) ]
       | None -> [])
    @ (match scope with Some scope -> [ ("scope", scope) ] | None -> [])
    @ match resource with
      | Some resource -> [ ("resource", resource) ]
      | None -> []
  in
  form_encode fields

(* A token endpoint error response as the SDK's OAuthError
   (parseErrorResponse): the code is the body's "error", the
   message its error_description. 推定 from the fixtures: a body
   that is not an OAuth error object (the MCP fixture's HTML 400)
   yields code server_error, and a description, when present, is
   the message (the invalid_client row's page shows it); without
   one the message is the code itself. *)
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
let credential_of_tokens ~method_id ~server_url ~tokens ~client ~discovery
    ~requested_scope ~now_ms =
  let expires =
    match tokens.expires_in with
    | Some seconds when seconds <> 0 -> now_ms + (seconds * 1000)
    | _ -> 0
  in
  let scope =
    match tokens.scope with Some _ as scope -> scope | None -> requested_scope
  in
  let metadata =
      ([ ("serverUrl", Json.String server_url) ]
      @ (match tokens.token_type with
         | Some token_type -> [ ("tokenType", Json.String token_type) ]
         | None -> [])
      @ (match scope with
         | Some scope -> [ ("scope", Json.String scope) ]
         | None -> [])
      @ (match tokens.issuer with
         | Some issuer -> [ ("issuer", Json.String issuer) ]
         | None -> [])
      @ (match discovery with
         | Some discovery ->
             [
               ( "discovery",
                 Json.Object
                   [
                     ( "authorizationServer",
                       Json.String discovery.authorization_server );
                     ( "resource",
                       Json.String
                         (Option.value ~default:server_url discovery.resource) );
                   ] );
             ]
         | None -> [])
      @ match client with
        | Some client -> [ ("client", client.raw) ]
        | None -> [])
  in
  Credential.OAuth
    {
      method_id;
      access = tokens.access_token;
      refresh = Option.value ~default:"" tokens.refresh_token;
      expires;
      metadata = Some metadata;
    }

let metadata_field credential key =
  match credential with
  | Credential.OAuth { metadata = Some fields; _ } ->
      List.assoc_opt key fields
  | _ -> None

let client_from_credential credential =
  match metadata_field credential "client" with
  | Some raw -> decode_client_information raw
  | None -> None

let discovery_from_credential credential =
  match metadata_field credential "discovery" with
  | Some (Json.Object fields) -> (
      match string_field fields "authorizationServer" with
      | Some authorization_server ->
          Some
            {
              authorization_server;
              metadata = None;
              resource = string_field fields "resource";
            }
      | None -> None)
  | _ -> None

(* Refresh rejections: only a new login helps. *)
let refresh_rejected code =
  List.mem code [ "invalid_grant"; "invalid_client"; "unauthorized_client" ]

type refresh_decision =
  | Present of string option
  | Refresh_ahead
  | Needs_login

(* connectProvider token(): refresh ahead only when a refresh token
   exists, it is not spent, discovery was saved, and expiry is due
   within REFRESH_AHEAD. *)
let token_decision ~now_ms ~spent credential =
  match credential with
  | Some
      (Credential.OAuth { access; refresh; _ } as value) ->
      if
        refresh <> "" && Some refresh <> spent
        && discovery_from_credential value <> None
        && Credential.expiring ~margin_ms:refresh_ahead_ms ~now_ms value
      then Refresh_ahead
      else Present (Some access)
  | _ -> Present None

(* onUnauthorized: no refresh token ends in needs_auth; a rejected
   refresh after a 401 signs out, a transient failure keeps the
   credential. *)
type unauthorized_outcome =
  | Retry_with_new_token
  | Sign_out_and_needs_auth
  | Keep_and_fail of string

let unauthorized_outcome ~has_refresh ~refresh_result =
  if not has_refresh then Sign_out_and_needs_auth
  else
    match refresh_result with
    | Ok () -> Retry_with_new_token
    | Error code when refresh_rejected code -> Sign_out_and_needs_auth
    | Error code ->
        Keep_and_fail
          (Printf.sprintf "Could not refresh the OAuth token: %s" code)

(* ---------- authorize flow (state machine over injected steps) ---------- *)

type authorize_steps = {
  discover : unit -> (discovery, string) result;
  register : discovery -> (client_information, string) result;
  open_url : string -> (unit, string) result;
  wait_callback : unit -> (callback, string) result;
  exchange :
    discovery ->
    client_information ->
    code:string ->
    redirect_uri:string ->
    verifier:string ->
    (tokens, string) result;
}

type authorize_result = {
  url : string;
  instructions : string;
  credential : Credential.value;
}

let authorize_instructions name =
  Printf.sprintf
    "Authorize %s in your browser. This window will close automatically." name

let run_authorize ~name ~server_url ~method_id ~scope ~redirect_uri ~state
    ~verifier ~now_ms steps =
  match steps.discover () with
  | Error _ as error -> error
  | Ok discovery -> (
      match steps.register discovery with
      | Error _ as error -> error
      | Ok client -> (
          let endpoint =
            match discovery.metadata with
            | Some { authorization_endpoint = Some endpoint; _ } -> endpoint
            | _ -> discovery.authorization_server ^ "/authorize"
          in
          let resource =
            match select_resource ~configured:server_url
                    ~published:discovery.resource with
            | Ok resource -> Some resource
            | Error _ -> None
          in
          let url =
            authorization_url ~endpoint ~client_id:client.client_id
              ~redirect_uri ~scope ~state ~verifier ~resource
          in
          match prepare_authorization_url ~server_url url with
          | Error _ as error -> error
          | Ok url -> (
              match steps.open_url url with
              | Error _ as error -> error
              | Ok () -> (
                  let rec wait () =
                    match steps.wait_callback () with
                    | Error _ as error -> error
                    | Ok Callback_wait -> wait ()
                    | Ok Callback_cancelled ->
                        Error "OAuth authorization was cancelled"
                    | Ok (Callback_error message) -> Error message
                    | Ok (Callback_code { code; _ }) -> (
                        match
                          steps.exchange discovery client ~code ~redirect_uri
                            ~verifier
                        with
                        | Error _ as error -> error
                        | Ok tokens ->
                            Ok
                              {
                                url;
                                instructions = authorize_instructions name;
                                credential =
                                  credential_of_tokens ~method_id ~server_url
                                    ~tokens ~client:(Some client)
                                    ~discovery:(Some discovery)
                                    ~requested_scope:scope ~now_ms;
                              })
                  in
                  wait ()))))

(* ---------- mcp auth / logout CLI text ---------- *)

let auth_intro = "Authenticate an MCP server"
let auth_no_servers = "No OAuth-capable MCP servers configured"

let auth_example_info =
  "Remote MCP servers support OAuth by default. Add one with `opencode mcp add` or in opencode.json:\n\n  \"mcp\": {\n    \"servers\": {\n      \"my-server\": {\n        \"type\": \"remote\",\n        \"url\": \"https://example.com/mcp\"\n      }\n    }\n  }"

let auth_not_found name = Printf.sprintf "MCP server not found: %s" name

let auth_not_oauth_capable name =
  Printf.sprintf "MCP server \"%s\" is not an OAuth-capable remote server" name

let auth_expired name =
  Printf.sprintf "%s has expired credentials. Re-authenticating..." name

let auth_already_valid name =
  Printf.sprintf "%s already has valid credentials. Re-authenticate?" name

let auth_pass_name =
  "Pass an MCP server name when running without an interactive terminal"

let status_hint = function
  | Mcp.Needs_auth _ -> Some "needs authentication"
  | Mcp.Failed _ -> Some "failed"
  | Mcp.Disabled -> Some "disabled"
  | Mcp.Connected | Mcp.Pending -> None

type auth_choice = {
  integration_id : string;
  label : string;
  connected : bool;
  hint : string option;
}

(* mcpAuthChoices: only servers whose integration offers an oauth
   method, sorted by label then id. *)
let auth_choices servers =
  servers
  |> List.filter (fun (_, _, oauth_capable, _) -> oauth_capable)
  |> List.map (fun (name, integration_id, _, (status, connected)) ->
         { integration_id; label = name; connected; hint = status_hint status })
  |> List.sort (fun a b ->
         match String.compare a.label b.label with
         | 0 -> String.compare a.integration_id b.integration_id
         | order -> order)

let logout_no_credentials name =
  Printf.sprintf "No stored credentials for %s" name

let logout_removed name =
  Printf.sprintf "Removed OAuth credentials for %s" name

(* identityProvider refusal text *)
let identity_refused ~server ~identity =
  Printf.sprintf
    "MCP server \"%s\" refused the %s token. Sign in to %s again in /connect."
    server identity identity

(* ---------- streamable HTTP transport ---------- *)

type auth_provider = {
  token : unit -> string option;
  on_unauthorized : challenge -> (unit, string) result;
}

let anonymous_provider =
  { token = (fun () -> None); on_unauthorized = (fun _ -> Error "no credential") }

type http_response = {
  status : int;
  headers : (string * string) list;
  body : string;
}

(* One HTTP request through Http_engine. Headers go on stdin
   (sqrequest) or in a config pipe (curl) so the bearer <redacted>
   never reaches argv; the body goes on stdin. No redirects:
   MCP endpoints answer directly, as curl did. *)
let http_request ?(curl_path = "curl") ~method_name ~url ~headers ~body
    ~timeout_ms () =
  let curl_argv config =
    [
      curl_path; "-sS"; "-N"; "--no-buffer"; "-i"; "-X"; method_name;
      "-K"; config; "--data-binary"; "@-"; url;
    ]
  in
  match
    Http_engine.request ~curl_path ~method_:method_name ~url ~headers
      ~body:(Some body) ~redirects:0 ~curl_argv
      ~deadline:(Unix.gettimeofday () +. (float_of_int timeout_ms /. 1000.0))
      ()
  with
  | Error message -> Error (Transport message)
  | Ok collected ->
      if collected.timed_out then
        Error
          (Transport
             (Printf.sprintf "MCP request timed out after %dms" timeout_ms))
      else
        match collected.status with
        | Unix.WEXITED 0 ->
            let raw = collected.raw in
        (* Skip interim 1xx header blocks. *)
        let rec split raw =
          match String.index_opt raw '\n' with
          | None -> None
          | Some _ -> (
              let header_end =
                let rec find i =
                  if i + 3 < String.length raw
                     && String.sub raw i 4 = "\r\n\r\n"
                  then Some (i, 4)
                  else if
                    i + 1 < String.length raw
                    && String.sub raw i 2 = "\n\n"
                  then Some (i, 2)
                  else if i < String.length raw then find (i + 1)
                  else None
                in
                find 0
              in
              match header_end with
              | None -> None
              | Some (index, sep) ->
                  let head = String.sub raw 0 index in
                  let body =
                    String.sub raw (index + sep)
                      (String.length raw - index - sep)
                  in
                  let lines =
                    head |> String.split_on_char '\n'
                    |> List.map String.trim
                  in
                  (match lines with
                   | status_line :: header_lines ->
                       let code =
                         match String.split_on_char ' ' status_line with
                         | _ :: code :: _ -> int_of_string_opt code
                         | _ -> None
                       in
                       (match code with
                        | Some code when code >= 100 && code < 200 ->
                            split body
                        | Some code ->
                            let headers =
                              header_lines
                              |> List.filter_map (fun line ->
                                     match String.index_opt line ':' with
                                     | Some i ->
                                         Some
                                           ( String.lowercase_ascii
                                               (String.trim
                                                  (String.sub line 0 i)),
                                             String.trim
                                               (String.sub line (i + 1)
                                                  (String.length line
                                                 - i - 1)) )
                                     | None -> None)
                            in
                            Some { status = code; headers; body }
                        | None -> None)
                   | [] -> None))
        in
        (match split raw with
         | Some response -> Ok response
         | None -> Error (Transport "Invalid HTTP response from MCP server"))
        | Unix.WEXITED code ->
            let detail = String.trim collected.stderr in
            Error
              (Transport
                 (if detail = "" then
                    Printf.sprintf "curl exited with code %d" code
                  else detail))
        | Unix.WSIGNALED _ | Unix.WSTOPPED _ ->
            Error (Transport "Connection lost while reading the response")

type client = {
  name : string;
  directory : string;
  version : string;
  roots : bool;
  config : Mcp.remote;
  (* The URL actually dialed (?codemode=false added), when it
     differs from the configured URL, which stays the identity. *)
  mutable dial_url : string option;
  provider : auth_provider;
  mutable session_id : string option;
  mutable next_id : int;
  mutable progress_counter : int;
  mutable protocol_version : string option;
  mutable modern : bool;
  mutable instructions : string option;
  mutable server_info : Json.t option;
  mutable capabilities : Json.t option;
  mutable client_capabilities : Json.t;
  mutable closed : bool;
  mutable session_reported : bool;
  mutable elicitation : Mcp.elicitation_handler option;
  mutable on_tools_changed : (unit -> unit) option;
  mutable on_prompts_changed : (unit -> unit) option;
  mutable on_resources_changed : (unit -> unit) option;
  mutable stream_pids : int list;
  mutable listen_kinds : string list;
  mutable listen_backoff_ms : int;
  mutable listen_generation : int;
  mutable get_stream_started : bool;
  mutable declare_events : bool;
  mutable declare_skills : bool;
  mutable declare_apps : bool;
  mutable event_types : (string, Mcp.known_event) Hashtbl.t;
  mutable event_streams : (int, Mcp.event_stream) Hashtbl.t;
  mutable listed_tools : Mcp.tool list;
  mutable on_session_expired : (unit -> unit) option;
}

let terminate_timeout_ms = 1_000

let client_url client =
  Option.value client.dial_url ~default:client.config.url

let request_headers client =
  let base =
    [
      ("accept", "application/json, text/event-stream");
      ("content-type", "application/json");
    ]
    @ (match client.session_id with
       | Some id when not client.modern -> [ ("mcp-session-id", id) ]
       | _ -> [])
    @ (match client.protocol_version with
       | Some version -> [ ("mcp-protocol-version", version) ]
       | None -> [])
    @ Option.value ~default:[] client.config.headers
  in
  match client.provider.token () with
  | Some token -> base @ [ ("authorization", "Bearer " ^ token) ]
  | None -> base

let is_method_not_found body =
  match Json.parse body with
  | Ok (Json.Object fields) -> (
      match List.assoc_opt "error" fields with
      | Some (Json.Object error) -> (
          match List.assoc_opt "code" error with
          | Some value -> Json.as_int value = Some (-32601)
          | None -> false)
      | _ -> false)
  | _ -> false

let contains text needle =
  let n = String.length text and m = String.length needle in
  let rec loop i =
    i + m <= n && (String.sub text i m = needle || loop (i + 1))
  in
  m = 0 || loop 0

(* client.ts failure(): session expiry only counts once a session id
   is held; a 403 scope refusal fails the one request. *)
let classify_failure client response =
  if response.status = 401 then
    Needs_auth
      {
        server = client.name;
        message = requires_authorization client.config.url;
        challenge = challenge_of_headers response.headers;
      }
  else if
    client.session_id <> None
    && ((response.status = 404 && not (is_method_not_found response.body))
       || (response.status = 400
          && (contains response.body "Bad Request: Server not initialized"
             || contains response.body "No valid session ID provided")))
  then begin
    let first = not client.session_reported in
    client.session_reported <- true;
    if first then Option.iter (fun callback -> callback ()) client.on_session_expired;
    Session_expired { server = client.name }
  end
  else
    Http
      {
        status = response.status;
        message =
          (let body = String.trim response.body in
           if body = "" then
             Printf.sprintf "MCP request failed with HTTP %d" response.status
           else body);
      }

(* A response body is one JSON message or an SSE stream of them. *)
let messages_of_response response =
  let content_type =
    List.assoc_opt "content-type" response.headers
    |> Option.value ~default:""
    |> String.lowercase_ascii
  in
  if contains content_type "text/event-stream" then
    let parser = Stream.create () in
    let payloads = Stream.feed parser response.body @ Stream.finish parser in
    List.filter_map
      (fun payload ->
        match Json.parse payload with Ok value -> Some value | Error _ -> None)
      payloads
  else
    match Json.parse (String.trim response.body) with
    | Ok value -> [ value ]
    | Error _ -> []

let post client ~timeout_ms body =
  let attempt () =
    http_request ~method_name:"POST" ~url:(client_url client)
      ~headers:(request_headers client) ~body ~timeout_ms ()
  in
  match attempt () with
  | Error _ as error -> error
  | Ok response when response.status = 401 -> (
      (* One refresh-and-retry; a connection never starts a login. *)
      let challenge = challenge_of_headers response.headers in
      match client.provider.on_unauthorized challenge with
      | Error _ -> Error (classify_failure client response)
      | Ok () -> (
          match attempt () with
          | Error _ as error -> error
          | Ok retry ->
              if retry.status >= 400 then Error (classify_failure client retry)
              else Ok retry))
  | Ok response ->
      if response.status >= 400 then Error (classify_failure client response)
      else Ok response

let capture_session client response =
  if not client.modern then
    match List.assoc_opt "mcp-session-id" response.headers with
    | Some id when id <> "" -> client.session_id <- Some id
    | _ -> ()

let notify client ~timeout_ms method_name params =
  let body =
    Json.to_string
      (Json.Object
         [
           ("jsonrpc", Json.String "2.0");
           ("method", Json.String method_name);
           ("params", params);
         ])
  in
  match post client ~timeout_ms body with
  | Ok response ->
      capture_session client response;
      Ok ()
  | Error _ as error -> error

(* The 2026-07-28 protocol envelope, as in Mcp.with_envelope. *)
let with_envelope client params =
  let fields = match params with Json.Object fields -> fields | _ -> [] in
  let existing =
    match List.assoc_opt "_meta" fields with
    | Some (Json.Object meta) -> meta
    | _ -> []
  in
  let envelope =
    [
      ( "io.modelcontextprotocol/protocolVersion",
        Json.String Mcp.modern_protocol_version );
      ( "io.modelcontextprotocol/clientInfo",
        Json.Object
          [
            ("name", Json.String "opencode");
            ("version", Json.String client.version);
          ] );
      ("io.modelcontextprotocol/clientCapabilities", client.client_capabilities);
    ]
  in
  Json.Object
    (List.filter (fun (key, _) -> key <> "_meta") fields
    @ [ ("_meta", Json.Object (envelope @ existing)) ])

let changed_callback client = function
  | "tools" -> client.on_tools_changed
  | "prompts" -> client.on_prompts_changed
  | "resources" -> client.on_resources_changed
  | _ -> None

(* Answer server-initiated requests that arrive in a response or
   notification stream (ping, roots/list, elicitation/create);
   elicitation asks on its own thread so the stream keeps
   flowing. List-changed, subscriptions-acknowledged and
   elicitation-complete notifications reach their callbacks. *)
let events_relist_hook : (client -> unit) ref = ref (fun _ -> ())

let answer_server_request client ~timeout_ms message =
  let post_json value = ignore (post client ~timeout_ms (Json.to_string value)) in
  let reply id result =
    post_json
      (Json.Object
         [ ("jsonrpc", Json.String "2.0"); ("id", id); ("result", result) ])
  in
  let reply_error id message =
    post_json
      (Json.Object
         [
           ("jsonrpc", Json.String "2.0");
           ("id", id);
           ( "error",
             Json.Object
               [
                 ("code", Json.Number "-32601");
                 ("message", Json.String message);
               ] );
         ])
  in
  match message with
  | Json.Object fields -> (
      match (List.assoc_opt "id" fields, List.assoc_opt "method" fields) with
      | Some id, Some (Json.String "ping") -> reply id (Json.Object [])
      | Some id, Some (Json.String "roots/list") ->
          if client.roots then
            reply id
              (Json.Object
                 [
                   ( "roots",
                     Json.Array
                       [
                         Json.Object
                           [ ("uri", Json.String (Mcp.file_uri client.directory)) ];
                       ] );
                 ])
          else reply_error id "Method not found: roots/list"
      | Some id, Some (Json.String "elicitation/create") -> (
          match client.elicitation with
          | Some handler ->
              let params =
                Option.value ~default:(Json.Object [])
                  (List.assoc_opt "params" fields)
              in
              ignore
                (Thread.create
                   (fun () ->
                     try
                       reply id
                         (Mcp.handle_elicitation ~server:client.name handler
                            params)
                     with exn ->
                       post_json
                         (Json.Object
                            [
                              ("jsonrpc", Json.String "2.0");
                              ("id", id);
                              ( "error",
                                Json.Object
                                  [
                                    ("code", Json.Number "-32603");
                                    ( "message",
                                      Json.String (Printexc.to_string exn) );
                                  ] );
                            ]))
                   ())
          | None -> reply_error id "Method not found: elicitation/create")
      | Some id, Some (Json.String method_name) ->
          reply_error id ("Method not found: " ^ method_name)
      | None, Some (Json.String "notifications/elicitation/complete") -> (
          match (client.elicitation, List.assoc_opt "params" fields) with
          | Some handler, Some (Json.Object params) -> (
              match Mcp.string_field params "elicitationId" with
              | Some elicitation_id ->
                  handler.complete ~server:client.name ~elicitation_id
              | None -> ())
          | _ -> ())
      | None, Some (Json.String "notifications/events/list_changed") ->
          ignore
            (Thread.create
               (fun () ->
                 if client.declare_events && client.modern then
                   !events_relist_hook client)
               ())
      | None, Some (Json.String method_name)
        when String.length method_name > 21
             && String.sub method_name 0 21 = "notifications/events/" -> (
          match
            Mcp.decode_event_notification method_name
              (Option.value ~default:(Json.Object [])
                 (List.assoc_opt "params" fields))
          with
          | Some (subscription, `Message (message, heartbeat)) -> (
              match int_of_string_opt subscription with
              | Some id -> (
                  match Hashtbl.find_opt client.event_streams id with
                  | Some stream ->
                      (match heartbeat with
                       | Some heartbeat ->
                           stream.Mcp.silence_ms <- heartbeat * 3
                       | None -> ());
                      Mcp.deliver_event stream message
                  | None -> ())
              | None -> ())
          | Some (subscription, `Terminated error) -> (
              match int_of_string_opt subscription with
              | Some id -> (
                  match Hashtbl.find_opt client.event_streams id with
                  | Some stream ->
                      stream.Mcp.terminated <- Some error;
                      stream.Mcp.last_heard <- Unix.gettimeofday ();
                      Mcp.poke_event_stream stream
                  | None -> ())
              | None -> ())
          | None -> ())
      | None, Some (Json.String "notifications/subscriptions/acknowledged") ->
          client.listen_backoff_ms <- 1_000
      | None, Some (Json.String "notifications/tools/list_changed") ->
          Option.iter
            (fun callback -> ignore (Thread.create callback ()))
            client.on_tools_changed
      | None, Some (Json.String "notifications/prompts/list_changed") ->
          Option.iter
            (fun callback -> ignore (Thread.create callback ()))
            client.on_prompts_changed
      | None, Some (Json.String "notifications/resources/list_changed") ->
          Option.iter
            (fun callback -> ignore (Thread.create callback ()))
            client.on_resources_changed
      | _ -> ())
  | _ -> ()

(* ---------- streaming engine ---------- *)

type stream = { pid : int; out : Unix.file_descr }

(* Spawn the HTTP engine for a request whose response is read
   incrementally: headers on stdin/config pipe (token never in
   argv), body on stdin for POST. *)
let spawn_stream ?(extra_headers = []) client ~method_name ~body =
  let headers = request_headers client @ extra_headers in
  let curl_argv config =
    [ "curl"; "-sS"; "-N"; "--no-buffer"; "-i"; "-X"; method_name; "-K";
      config ]
    @ (if method_name = "POST" then [ "--data-binary"; "@-" ] else [])
    @ [ client_url client ]
  in
  match
    Http_engine.spawn ~method_:method_name ~url:(client_url client) ~headers
      ~body:(Some body) ~redirects:0 ~curl_argv ()
  with
  | Error message -> Error (Transport message)
  | Ok spawned ->
      (* stderr is discarded on the streaming path (was /dev/null):
         close our end; the child's writes go to the unlinked temp
         file and are never read back. *)
      Unix.close spawned.err_fd;
      Ok { pid = spawned.pid; out = spawned.out }

let kill_stream stream =
  (try Unix.kill stream.pid Sys.sigkill with _ -> ());
  (try ignore (Unix.waitpid [] stream.pid) with _ -> ());
  (try Unix.close stream.out with _ -> ())

(* Incremental HTTP response reader over an engine stream: interim
   1xx blocks skipped, then SSE events or a whole JSON body. *)
type reader = {
  stream : stream;
  mutable buffer : string;
  mutable headers : (int * (string * string) list) option;
  mutable eof : bool;
}

let reader_fill reader ~deadline =
  if reader.eof then `Eof
  else
    let remaining = deadline -. Unix.gettimeofday () in
    if remaining <= 0.0 then `Timeout
    else
      match Unix.select [ reader.stream.out ] [] [] remaining with
      | [], _, _ -> `Timeout
      | _ -> (
          let chunk = Bytes.create 8192 in
          match Unix.read reader.stream.out chunk 0 (Bytes.length chunk) with
          | 0 ->
              reader.eof <- true;
              `Eof
          | count ->
              reader.buffer <-
                reader.buffer ^ Bytes.sub_string chunk 0 count;
              `Data
          | exception _ ->
              reader.eof <- true;
              `Eof)

let header_block buffer =
  let rec find i =
    if i + 3 < String.length buffer && String.sub buffer i 4 = "\r\n\r\n" then
      Some (i, 4)
    else if i + 1 < String.length buffer && String.sub buffer i 2 = "\n\n" then
      Some (i, 2)
    else if i < String.length buffer then find (i + 1)
    else None
  in
  match find 0 with
  | None -> None
  | Some (index, sep) ->
      let head = String.sub buffer 0 index in
      let rest =
        String.sub buffer (index + sep) (String.length buffer - index - sep)
      in
      let lines =
        head |> String.split_on_char '\n' |> List.map String.trim
      in
      (match lines with
       | status_line :: header_lines -> (
           match String.split_on_char ' ' status_line with
           | _ :: code :: _ -> (
               match int_of_string_opt code with
               | Some code ->
                   let headers =
                     header_lines
                     |> List.filter_map (fun line ->
                            match String.index_opt line ':' with
                            | Some i ->
                                Some
                                  ( String.lowercase_ascii
                                      (String.trim (String.sub line 0 i)),
                                    String.trim
                                      (String.sub line (i + 1)
                                         (String.length line - i - 1)) )
                            | None -> None)
                   in
                   Some (code, headers, rest)
               | None -> None)
           | _ -> None)
       | [] -> None)

(* Wait for the response head. *)
let reader_head reader ~deadline =
  let rec loop () =
    match reader.headers with
    | Some head -> Ok head
    | None -> (
        match header_block reader.buffer with
        | Some (code, _headers, rest) when code >= 100 && code < 200 ->
            reader.buffer <- rest;
            loop ()
        | Some (code, headers, rest) ->
            reader.buffer <- rest;
            reader.headers <- Some (code, headers);
            Ok (code, headers)
        | None -> (
            match reader_fill reader ~deadline with
            | `Data -> loop ()
            | `Timeout -> Error `Timeout
            | `Eof -> Error `Eof))
  in
  loop ()

(* Next SSE event payload, or the rest of a JSON body at EOF. *)
let reader_event reader ~deadline =
  let rec loop () =
    let buffer = reader.buffer in
    let rec find i =
      if i + 1 < String.length buffer && String.sub buffer i 2 = "\n\n" then
        Some (i, 2)
      else if
        i + 3 < String.length buffer && String.sub buffer i 4 = "\r\n\r\n"
      then Some (i, 4)
      else if i < String.length buffer then find (i + 1)
      else None
    in
    match find 0 with
    | Some (index, sep) ->
        let block = String.sub buffer 0 index in
        reader.buffer <-
          String.sub buffer (index + sep) (String.length buffer - index - sep);
        let data =
          block |> String.split_on_char '\n'
          |> List.filter_map (fun line ->
                 let line = String.trim line in
                 if String.length line >= 5 && String.sub line 0 5 = "data:"
                 then
                   Some
                     (String.trim
                        (String.sub line 5 (String.length line - 5)))
                 else None)
          |> String.concat "\n"
        in
        if data = "" then loop () else Ok (Some data)
    | None -> (
        match reader_fill reader ~deadline with
        | `Data -> loop ()
        | `Timeout -> Error `Timeout
        | `Eof ->
            let rest = String.trim reader.buffer in
            reader.buffer <- "";
            if rest = "" then Ok None
            else
              (* A trailing event without its blank line, or a JSON
                 body: strip SSE data: prefixes when present. *)
              let data =
                rest |> String.split_on_char '\n'
                |> List.map (fun line ->
                       let line = String.trim line in
                       if
                         String.length line >= 5
                         && String.sub line 0 5 = "data:"
                       then
                         String.trim
                           (String.sub line 5 (String.length line - 5))
                       else line)
                |> String.concat "\n"
              in
              Ok (Some data))
  in
  loop ()

let rpc_error_of fields =
  match List.assoc_opt "error" fields with
  | Some (Json.Object error) ->
      let message =
        match string_field error "message" with
        | Some text -> text
        | None -> Json.to_string (Json.Object error)
      in
      Some
        (match List.assoc_opt "code" error with
         | Some value -> (
             match Json.as_int value with
             | Some code -> Rpc_code { code; message }
             | None -> Rpc message)
         | None -> Rpc message)
  | _ -> None

(* One request, streamed: server-initiated requests and
   notifications in the response are dispatched as they arrive,
   so an elicitation can be answered while the server holds the
   response open. A 401 refreshes once and retries. *)
let request ?(headers = []) client ~timeout_ms method_name params =
  if client.session_reported && method_name <> "server/discover" then
    Error (Request_interrupted { server = client.name })
  else begin
  let id = client.next_id in
  client.next_id <- id + 1;
  let params =
    if client.modern || method_name = "server/discover" then
      with_envelope client params
    else params
  in
  let body =
    Json.to_string
      (Json.Object
         [
           ("jsonrpc", Json.String "2.0");
           ("id", Json.Number (string_of_int id));
           ("method", Json.String method_name);
           ("params", params);
         ])
  in
  let deadline = Unix.gettimeofday () +. (float_of_int timeout_ms /. 1000.0) in
  let timeout_error () =
    Error
      (Transport
         (Printf.sprintf "MCP request %s timed out after %dms" method_name
            timeout_ms))
  in
  let rec attempt refreshed =
    match spawn_stream ~extra_headers:headers client ~method_name:"POST" ~body with
    | Error _ as error -> error
    | Ok stream ->
        let reader =
          { stream; buffer = ""; headers = None; eof = false }
        in
        (match reader_head reader ~deadline with
         | Error `Timeout ->
             kill_stream stream;
             timeout_error ()
         | Error `Eof ->
             kill_stream stream;
             Error
               (Transport
                  (Printf.sprintf "MCP server %s returned no response to %s"
                     client.name method_name))
         | Ok (status, headers) ->
             capture_session client { status; headers; body = "" };
             if status = 401 && not refreshed then begin
               kill_stream stream;
               let challenge = challenge_of_headers headers in
               match client.provider.on_unauthorized challenge with
               | Error _ ->
                   Error
                     (classify_failure client { status; headers; body = "" })
               | Ok () -> attempt true
             end
             else if status >= 400 then begin
               (* Drain the error body for classification. *)
               let collected = ref [] in
               let rec collect () =
                 match reader_event reader ~deadline with
                 | Ok (Some data) ->
                     collected := data :: !collected;
                     collect ()
                 | _ -> ()
               in
               collect ();
               kill_stream stream;
               Error
                 (classify_failure client
                    {
                      status;
                      headers;
                      body = String.concat "\n" (List.rev !collected);
                    })
             end
             else begin
               let rec await () =
                 match reader_event reader ~deadline with
                 | Error `Timeout ->
                     kill_stream stream;
                     timeout_error ()
                 | Ok None ->
                     kill_stream stream;
                     if client.session_reported then
                       Error (Request_interrupted { server = client.name })
                     else Error (Reply_lost { server = client.name })
                 | Ok (Some data) -> (
                     match Json.parse data with
                     | Ok (Json.Object fields as message) -> (
                         match List.assoc_opt "id" fields with
                         | Some value
                           when Json.as_int value = Some id
                                && not (List.mem_assoc "method" fields) ->
                             kill_stream stream;
                             (match rpc_error_of fields with
                              | Some error -> Error error
                              | None ->
                                  Ok
                                    (Option.value ~default:Json.Null
                                       (List.assoc_opt "result" fields)))
                         | _ ->
                             if List.mem_assoc "method" fields then
                               answer_server_request client ~timeout_ms
                                 message;
                             await ())
                     | _ -> await ())
               in
               await ()
             end)
  in
  attempt false
  end

(* A modern request that can come back asking for input: answer
   inputRequests and retry with inputResponses + requestState,
   as in Mcp.request_input. *)
let request_input ?elicitation client ~timeout_ms method_name params =
  let rec attempt params =
    match request client ~timeout_ms method_name params with
    | Error _ as error -> error
    | Ok (Json.Object fields as result) -> (
        match Mcp.string_field fields "resultType" with
        | Some "input_required" ->
            let requests =
              match List.assoc_opt "inputRequests" fields with
              | Some (Json.Object requests) -> requests
              | _ -> []
            in
            let answer (key, request) =
              match request with
              | Json.Object request_fields -> (
                  let request_params =
                    Option.value ~default:(Json.Object [])
                      (List.assoc_opt "params" request_fields)
                  in
                  match Mcp.string_field request_fields "method" with
                  | Some "elicitation/create" -> (
                      match
                        match elicitation with
                        | Some _ as handler -> handler
                        | None -> client.elicitation
                      with
                      | Some handler ->
                          Ok
                            ( key,
                              Mcp.handle_elicitation ~server:client.name
                                handler request_params )
                      | None ->
                          Error (Rpc "Method not found: elicitation/create"))
                  | Some "roots/list" ->
                      if client.roots then
                        Ok
                          ( key,
                            Json.Object
                              [
                                ( "roots",
                                  Json.Array
                                    [
                                      Json.Object
                                        [
                                          ( "uri",
                                            Json.String
                                              (Mcp.file_uri client.directory)
                                          );
                                        ];
                                    ] );
                              ] )
                      else Error (Rpc "Method not found: roots/list")
                  | Some other -> Error (Rpc ("Method not found: " ^ other))
                  | None -> Error (Rpc "Method not found"))
              | _ -> Error (Rpc "Method not found")
            in
            let rec collect acc = function
              | [] -> Ok (List.rev acc)
              | request :: rest -> (
                  match answer request with
                  | Ok response -> collect (response :: acc) rest
                  | Error _ as error -> error)
            in
            (match collect [] requests with
             | Error _ as error -> error
             | Ok responses ->
                 let base =
                   match params with Json.Object fields -> fields | _ -> []
                 in
                 let retry =
                   Json.Object
                     (List.filter
                        (fun (key, _) ->
                          key <> "inputResponses" && key <> "requestState")
                        base
                     @ [ ("inputResponses", Json.Object responses) ]
                     @
                     match List.assoc_opt "requestState" fields with
                     | Some state -> [ ("requestState", state) ]
                     | None -> [])
                 in
                 attempt retry)
        | _ -> Ok result)
    | Ok result -> Ok result
  in
  attempt params

(* ---------- notification streams ---------- *)

(* subscriptions/listen (modern) and the standalone GET stream
   (legacy) run on their own threads; a listen the server ends
   or drops reopens with backoff and relists, a refusal (JSON-RPC
   error or HTTP refusal) is not retried. *)
let rec listen_loop client generation =
  if (not client.closed) && client.listen_generation = generation then begin
    let id = client.next_id in
    client.next_id <- id + 1;
    let body =
      Json.to_string
        (Json.Object
           [
             ("jsonrpc", Json.String "2.0");
             ("id", Json.Number (string_of_int id));
             ("method", Json.String "subscriptions/listen");
             ( "params",
               with_envelope client
                 (Json.Object
                    [
                      ( "notifications",
                        Json.Object
                          (List.map
                             (fun kind -> (kind ^ "ListChanged", Json.Bool true))
                             client.listen_kinds) );
                    ]) );
           ])
    in
    let outcome =
      match spawn_stream client ~method_name:"POST" ~body with
      | Error _ -> `Dropped
      | Ok stream ->
          client.stream_pids <- stream.pid :: client.stream_pids;
          let reader = { stream; buffer = ""; headers = None; eof = false } in
          let deadline = Unix.gettimeofday () +. 86_400.0 in
          let rec read () =
            match reader_event reader ~deadline with
            | Ok (Some data) -> (
                match Json.parse data with
                | Ok (Json.Object fields as message) ->
                    if
                      Json.as_int
                        (Option.value ~default:Json.Null
                           (List.assoc_opt "id" fields))
                      = Some id
                      && not (List.mem_assoc "method" fields)
                    then
                      if List.mem_assoc "error" fields then `Refused
                      else `Closed
                    else begin
                      if List.mem_assoc "method" fields then
                        answer_server_request client ~timeout_ms:30_000
                          message;
                      read ()
                    end
                | _ -> read ())
            | _ -> `Dropped
          in
          let outcome =
            match reader_head reader ~deadline with
            | Ok (status, _) when status >= 400 -> `Refused
            | Ok _ -> read ()
            | Error _ -> `Dropped
          in
          kill_stream stream;
          client.stream_pids <-
            List.filter (fun pid -> pid <> stream.pid) client.stream_pids;
          outcome
    in
    match outcome with
    | `Refused -> client.listen_kinds <- []
    | `Closed | `Dropped ->
        if (not client.closed) && client.listen_generation = generation then begin
          let backoff = client.listen_backoff_ms in
          client.listen_backoff_ms <- min 30_000 (backoff * 2);
          Thread.delay
            (float_of_int backoff *. (0.8 +. Random.float 0.4) /. 1000.0);
          if (not client.closed) && client.listen_generation = generation then begin
            List.iter
              (fun kind ->
                Option.iter (fun callback -> callback ())
                  (changed_callback client kind))
              client.listen_kinds;
            listen_loop client generation
          end
        end
  end

let start_listen client =
  let kinds =
    match client.capabilities with
    | Some (Json.Object capabilities) ->
        List.filter
          (fun kind ->
            match List.assoc_opt kind capabilities with
            | Some (Json.Object fields) ->
                List.assoc_opt "listChanged" fields = Some (Json.Bool true)
            | _ -> false)
          [ "tools"; "prompts"; "resources" ]
    | _ -> []
  in
  let kinds =
    if
      client.declare_events && client.modern
      && (match Mcp.extension_settings client.capabilities Mcp.events_extension with
          | Some (Json.Object fields) ->
              List.assoc_opt "listChanged" fields = Some (Json.Bool true)
          | _ -> false)
    then kinds @ [ "events" ]
    else kinds
  in
  client.listen_kinds <- kinds;
  client.listen_generation <- client.listen_generation + 1;
  if kinds <> [] then
    ignore (Thread.create (fun () -> listen_loop client client.listen_generation) ())

(* Legacy standalone GET stream for server notifications and
   requests. A 405/404 means the server offers none. *)
let start_get_stream client =
  if not client.get_stream_started then begin
    client.get_stream_started <- true;
    ignore
      (Thread.create
         (fun () ->
           let rec loop backoff =
             if not client.closed then begin
               let outcome =
                 match spawn_stream client ~method_name:"GET" ~body:"" with
                 | Error _ -> `Dropped
                 | Ok stream ->
                     client.stream_pids <- stream.pid :: client.stream_pids;
                     let reader =
                       { stream; buffer = ""; headers = None; eof = false }
                     in
                     let deadline = Unix.gettimeofday () +. 86_400.0 in
                     let rec read () =
                       match reader_event reader ~deadline with
                       | Ok (Some data) -> (
                           match Json.parse data with
                           | Ok message ->
                               answer_server_request client
                                 ~timeout_ms:30_000 message;
                               read ()
                           | Error _ -> read ())
                       | _ -> `Dropped
                     in
                     let outcome =
                       match reader_head reader ~deadline with
                       | Ok (status, _) when status = 405 || status = 404 ->
                           `Refused
                       | Ok (status, _) when status >= 400 -> `Dropped
                       | Ok _ -> read ()
                       | Error _ -> `Dropped
                     in
                     kill_stream stream;
                     client.stream_pids <-
                       List.filter (fun pid -> pid <> stream.pid)
                         client.stream_pids;
                     outcome
               in
               match outcome with
               | `Refused -> ()
               | `Dropped ->
                   if not client.closed then begin
                     Thread.delay (float_of_int backoff /. 1000.0);
                     loop (min 30_000 (backoff * 2))
                   end
             end
           in
           loop 1_000)
         ())
  end

let initialize ~timeout_ms client =
  let params =
    Json.Object
      [
        ("protocolVersion", Json.String Mcp.legacy_protocol_version);
        ("capabilities", client.client_capabilities);
        ( "clientInfo",
          Json.Object
            [
              ("name", Json.String "opencode");
              ("version", Json.String client.version);
            ] );
      ]
  in
  match request client ~timeout_ms "initialize" params with
  | Error _ as error -> error
  | Ok result ->
      (match result with
       | Json.Object fields ->
           client.protocol_version <-
             (match string_field fields "protocolVersion" with
              | Some _ as version -> version
              | None -> Some Mcp.legacy_protocol_version);
           client.server_info <- List.assoc_opt "serverInfo" fields;
           client.capabilities <- List.assoc_opt "capabilities" fields;
           client.instructions <-
             Mcp.trimmed (string_field fields "instructions")
       | _ -> ());
      (match notify client ~timeout_ms "notifications/initialized" (Json.Object []) with
       | Ok () ->
           start_get_stream client;
           Ok ()
       | Error _ as error -> error)

let discover ~timeout_ms client =
  match request client ~timeout_ms "server/discover" (Json.Object []) with
  | Error _ as error -> error
  | Ok (Json.Object fields) ->
      let supported =
        match List.assoc_opt "supportedVersions" fields with
        | Some (Json.Array items) ->
            List.filter_map
              (function Json.String text -> Some text | _ -> None)
              items
        | _ -> []
      in
      if not (List.mem Mcp.modern_protocol_version supported) then
        Error
          (Rpc
             (Printf.sprintf
                "Unsupported protocol version: %s; the server supports %s. \
                 Set \"protocol\" for this server to one of those or to \
                 \"legacy\"."
                Mcp.modern_protocol_version (String.concat ", " supported)))
      else begin
        client.modern <- true;
        client.protocol_version <- Some Mcp.modern_protocol_version;
        client.session_id <- None;
        client.capabilities <- List.assoc_opt "capabilities" fields;
        client.instructions <-
          Mcp.trimmed (string_field fields "instructions");
        client.server_info <-
          (match List.assoc_opt "_meta" fields with
           | Some (Json.Object meta) ->
               List.assoc_opt "io.modelcontextprotocol/serverInfo" meta
           | _ -> None);
        Ok ()
      end
  | Ok _ ->
      Error (Rpc ("Invalid server/discover result from MCP server " ^ client.name))

let refusal_of_error = function
  | Needs_auth _ -> None
  | Http { status = 404 | 410; _ } -> Some Mcp.Refusal_missing
  | Http { status; _ } when status >= 400 && status < 500 -> Some Mcp.Refusal_answered
  | Rpc_code _ | Rpc _ -> Some Mcp.Refusal_answered
  | _ -> None

(* client.ts retrying(): transient HTTP/network failures get two
   more attempts, 250ms then 1s, inside the caller's deadline. *)
let is_transient = function
  | Http { status; _ } ->
      status = 408 || status = 429 || (status >= 500 && status <> 501)
  | Transport _ -> true
  | _ -> false

let retrying ~timeout_ms operation =
  let deadline = Unix.gettimeofday () +. (float_of_int timeout_ms /. 1000.0) in
  let rec attempt delays =
    match operation () with
    | Error error when is_transient error -> (
        match delays with
        | [] -> Error error
        | delay :: rest ->
            let wait = float_of_int delay /. 1000.0 in
            if Unix.gettimeofday () +. wait >= deadline then Error error
            else begin
              Unix.sleepf wait;
              attempt rest
            end)
    | result -> result
  in
  attempt [ 250; 1000 ]

let connect_remote_ex ?(version = "unknown") ?(provider = anonymous_provider)
    ?elicitation ?on_tools_changed ?on_prompts_changed ?on_resources_changed
    ?on_session_expired ?(events = true) ?(skills = true) ?(apps = false)
    ?(roots = true) ~directory ~name ~global_timeout (config : Mcp.remote) =
  if config.disabled = Some true then
    Error { error = Transport "disabled"; refusal = None }
  else
    let client =
      {
        name;
        directory;
        version;
        roots;
        config;
        dial_url = dial_url ~codemode:config.codemode config.url;
        provider;
        session_id = None;
        next_id = 1;
        progress_counter = 0;
        protocol_version = None;
        modern = false;
        instructions = None;
        server_info = None;
        capabilities = None;
        client_capabilities =
          Mcp.client_capabilities ~events ~skills ~apps
            ~elicitation:(elicitation <> None) ~roots ();
        closed = false;
        session_reported = false;
        elicitation;
        on_tools_changed;
        on_prompts_changed;
        on_resources_changed;
        stream_pids = [];
        listen_kinds = [];
        listen_backoff_ms = 1_000;
        listen_generation = 0;
        get_stream_started = false;
        declare_events = events;
        declare_skills = skills;
        declare_apps = apps;
        event_types = Hashtbl.create 8;
        event_streams = Hashtbl.create 4;
        listed_tools = [];
        on_session_expired;
      }
    in
    let timeout = Mcp.resolve_timeout global_timeout config.timeout in
    let startup =
      Option.value ~default:Mcp.default_startup_timeout timeout.startup
    in
    let protocol = Option.value ~default:Mcp.Auto config.protocol in
    let fail error = Error { error; refusal = refusal_of_error error } in
    let legacy timeout_ms =
      match initialize ~timeout_ms client with
      | Ok () -> Ok client
      | Error error -> fail error
    in
    let modern () =
      start_listen client;
      Ok client
    in
    let dispatch () =
      match protocol with
      | Mcp.Legacy -> legacy startup
    | Mcp.V2026_07_28 -> (
        match discover ~timeout_ms:startup client with
        | Ok () -> modern ()
        | Error error -> fail error)
    | Mcp.Auto -> (
        (* Probe first; an unanswered probe, a 5xx answer or a
           method-not-found falls back to legacy initialize with
           what is left of the startup timeout (client.ts). *)
        let started = Unix.gettimeofday () in
        let probe = min Mcp.probe_timeout_ms startup in
        match discover ~timeout_ms:probe client with
        | Ok () -> modern ()
        | Error (Needs_auth _ as error) -> fail error
        | Error error ->
            let fallback =
              match error with
              | Rpc_code { code = -32601; _ } -> true
              | Rpc message ->
                  contains message "Unsupported protocol version"
              | Http { status; _ } -> status >= 500
              | Transport message -> contains message "timed out"
              | _ -> false
            in
            if not fallback then fail error
            else
              let elapsed =
                int_of_float ((Unix.gettimeofday () -. started) *. 1000.0)
              in
              let remaining = startup - elapsed in
              if remaining <= 0 then fail error else legacy remaining)
    in
    (* Connect is retrying() in the original: transient failures
       get two more attempts inside the startup deadline. *)
    let deadline = Unix.gettimeofday () +. (float_of_int startup /. 1000.0) in
    (* Servers that reject unknown query params get one retry at
       the configured URL (client.ts negotiate catch). *)
    let dispatch () =
      match dispatch () with
      | Error { error = Http { status; _ }; _ }
        when client.dial_url <> None && (status = 400 || status = 404) ->
          client.dial_url <- None;
          client.session_id <- None;
          client.session_reported <- false;
          dispatch ()
      | result -> result
    in
    let rec attempt delays =
      match dispatch () with
      | Error { error; _ } as failure when is_transient error -> (
          match delays with
          | [] -> failure
          | delay :: rest ->
              let wait = float_of_int delay /. 1000.0 in
              if Unix.gettimeofday () +. wait >= deadline then failure
              else begin
                Unix.sleepf wait;
                client.session_id <- None;
                client.session_reported <- false;
                attempt rest
              end)
      | result -> result
    in
    attempt [ 250; 1000 ]

let connect_remote ?version ?provider ?elicitation ?on_tools_changed
    ?on_prompts_changed ?on_resources_changed ?on_session_expired ?events
    ?skills ?apps ?roots ~directory ~name ~global_timeout config =
  Result.map_error
    (fun (failure : connect_error) -> failure.error)
    (connect_remote_ex ?version ?provider ?elicitation ?on_tools_changed
       ?on_prompts_changed ?on_resources_changed ?on_session_expired ?events
       ?skills ?apps ?roots ~directory ~name ~global_timeout config)

let instructions client = client.instructions

let server_title client =
  match client.server_info with
  | Some (Json.Object fields) -> Mcp.trimmed (string_field fields "title")
  | _ -> None

let advertised client capability =
  match client.capabilities with
  | Some (Json.Object fields) -> List.mem_assoc capability fields
  | _ -> true

let tools_list ?(codemode = true) ~timeout_ms client =
  if not (advertised client "tools") then Ok []
  else
    let rec page cursor acc =
      let params =
        match cursor with
        | Some cursor -> Json.Object [ ("cursor", Json.String cursor) ]
        | None -> Json.Object []
      in
      match request client ~timeout_ms "tools/list" params with
      | Error _ as error -> error
      | Ok (Json.Object fields) ->
          let tools =
            match List.assoc_opt "tools" fields with
            | Some (Json.Array items) ->
                List.filter_map
                  (Mcp.decode_tool ~server:client.name ~codemode)
                  items
            | _ -> []
          in
          let acc = acc @ tools in
          (match string_field fields "nextCursor" with
           | Some cursor when cursor <> "" -> page (Some cursor) acc
           | _ ->
               client.listed_tools <- acc;
               Ok acc)
      | Ok _ ->
          client.listed_tools <- acc;
          Ok acc
    in
    retrying ~timeout_ms (fun () -> page None [])

let tools_call ?elicitation ?session_id ~timeout_ms client ~name ~arguments =
  client.progress_counter <- client.progress_counter + 1;
  let params =
    Json.Object
      [
        ("name", Json.String name);
        ("arguments", Option.value ~default:(Json.Object []) arguments);
        ( "_meta",
          Json.Object
            ((match session_id with
              | Some session_id ->
                  [ ("ai.opencode/sessionID", Json.String session_id) ]
              | None -> [])
            @ [
                ( "progressToken",
                  Json.Number (string_of_int client.progress_counter) );
              ]) );
      ]
  in
  let call () =
    let headers =
      match
        List.find_opt
          (fun (tool : Mcp.tool) -> tool.name = name)
          client.listed_tools
      with
      | Some tool ->
          (match Mcp.header_params tool.input_schema with
           | Ok params ->
               Mcp.param_headers params
                 (Option.value ~default:(Json.Object []) arguments)
           | Error _ -> [])
      | None -> []
    in
    (* request_input has no header channel; mirror through a
       direct request when headers are present and no elicitation
       round-trip is expected, else the plain path. *)
    if headers = [] then
      request_input ?elicitation client ~timeout_ms "tools/call" params
    else request ~headers client ~timeout_ms "tools/call" params
  in
  let outcome =
    match call () with
    | Error (Rpc_code { code; _ })
      when client.modern && code = Mcp.header_mismatch_code -> (
        match tools_list ~timeout_ms client with
        | Ok _ -> call ()
        | Error _ as error -> error)
    | result -> result
  in
  match outcome with
  | Error _ as error -> error
  | Ok (Json.Object fields) ->
      let blocks =
        match List.assoc_opt "content" fields with
        | Some (Json.Array items) -> items
        | _ -> []
      in
      Ok
        {
          Mcp.is_error =
            (match List.assoc_opt "isError" fields with
             | Some (Json.Bool flag) -> flag
             | _ -> false);
          content = Mcp.decode_content blocks;
          blocks;
          structured = List.assoc_opt "structuredContent" fields;
          meta =
            (match List.assoc_opt "_meta" fields with
             | Some (Json.Object _ as value) -> Some value
             | _ -> None);
        }
  | Ok _ ->
      Ok
        {
          Mcp.is_error = false;
          content = [];
          blocks = [];
          structured = None;
          meta = None;
        }

(* Terminate first (DELETE with the session id, bounded), then
   close; failures are ignored like the original finalizer. *)
let close client =
  if not client.closed then begin
    client.closed <- true;
    client.listen_generation <- client.listen_generation + 1;
    client.listen_kinds <- [];
    List.iter
      (fun pid -> try Unix.kill pid Sys.sigkill with _ -> ())
      client.stream_pids;
    client.stream_pids <- [];
    match client.session_id with
    | Some _ when not client.session_reported ->
        ignore
          (http_request ~method_name:"DELETE" ~url:(client_url client)
             ~headers:(request_headers client) ~body:""
             ~timeout_ms:terminate_timeout_ms ())
    | _ -> ()
  end

(* ---------- prompts / resources catalog ---------- *)

let catalog_list ~capability ~method_name ~key ~decode ~timeout_ms client =
  if not (advertised client capability) then Ok []
  else
    let rec page cursor acc =
      let params =
        match cursor with
        | Some cursor -> Json.Object [ ("cursor", Json.String cursor) ]
        | None -> Json.Object []
      in
      match request client ~timeout_ms method_name params with
      | Error _ as error -> error
      | Ok (Json.Object fields) ->
          let items =
            match List.assoc_opt key fields with
            | Some (Json.Array items) ->
                List.filter_map (decode ~server:client.name) items
            | _ -> []
          in
          let acc = acc @ items in
          (match string_field fields "nextCursor" with
           | Some cursor when cursor <> "" -> page (Some cursor) acc
           | _ -> Ok acc)
      | Ok _ -> Ok acc
    in
    retrying ~timeout_ms (fun () -> page None [])

let prompts_list ~timeout_ms client =
  catalog_list ~capability:"prompts" ~method_name:"prompts/list"
    ~key:"prompts" ~decode:Mcp.decode_prompt ~timeout_ms client

let resources_list ~timeout_ms client =
  catalog_list ~capability:"resources" ~method_name:"resources/list"
    ~key:"resources" ~decode:Mcp.decode_resource ~timeout_ms client

let resource_templates_list ~timeout_ms client =
  catalog_list ~capability:"resources"
    ~method_name:"resources/templates/list" ~key:"resourceTemplates"
    ~decode:Mcp.decode_resource_template ~timeout_ms client

let prompt_get ?elicitation ~timeout_ms client ~name ~args =
  let params =
    Json.Object
      [
        ("name", Json.String name);
        ( "arguments",
          Json.Object
            (List.map (fun (key, value) -> (key, Json.String value)) args) );
      ]
  in
  match request_input ?elicitation client ~timeout_ms "prompts/get" params with
  | Error _ as error -> error
  | Ok (Json.Object fields as raw) ->
      Ok
        {
          Mcp.description = string_field fields "description";
          messages =
            (match List.assoc_opt "messages" fields with
             | Some (Json.Array items) ->
                 List.filter_map
                   (function
                     | Json.Object message -> (
                         match
                           ( string_field message "role",
                             List.assoc_opt "content" message )
                         with
                         | Some role, Some content ->
                             Some { Mcp.role; content }
                         | _ -> None)
                     | _ -> None)
                   items
             | _ -> []);
          raw;
        }
  | Ok raw -> Ok { Mcp.description = None; messages = []; raw }

let read_resource ?elicitation ~timeout_ms client ~uri =
  if not (advertised client "resources") then Ok None
  else
    match
      retrying ~timeout_ms (fun () ->
          request_input ?elicitation client ~timeout_ms "resources/read"
            (Json.Object [ ("uri", Json.String uri) ]))
    with
    | Error _ as error -> error
    | Ok (Json.Object fields) ->
        Ok
          (Some
             {
               Mcp.server = client.name;
               uri;
               contents =
                 (match List.assoc_opt "contents" fields with
                  | Some (Json.Array items) ->
                      List.filter_map Mcp.decode_resource_part items
                  | _ -> []);
             })
    | Ok _ -> Ok (Some { Mcp.server = client.name; uri; contents = [] })

(* ---------- MCP Events / Skills on a remote connection ---------- *)

let events_offered client =
  client.declare_events && client.modern
  && Mcp.extension_offered client.capabilities Mcp.events_extension

let skills_offered client =
  client.declare_skills && advertised client "resources"
  && Mcp.extension_offered client.capabilities Mcp.skills_extension

let events_list ~timeout_ms client =
  if not (events_offered client) then
    Error (Rpc ("MCP server " ^ client.name ^ " offers no events"))
  else
    retrying ~timeout_ms (fun () ->
        let rec page index cursor acc =
          if index >= 100 then Ok acc
          else
            let params =
              match cursor with
              | Some cursor -> Json.Object [ ("cursor", Json.String cursor) ]
              | None -> Json.Object []
            in
            match request client ~timeout_ms "events/list" params with
            | Error _ as error -> error
            | Ok (Json.Object fields) ->
                let items =
                  match List.assoc_opt "events" fields with
                  | Some (Json.Array items) -> items
                  | _ -> []
                in
                let acc = acc @ items in
                (match string_field fields "nextCursor" with
                 | Some cursor -> page (index + 1) (Some cursor) acc
                 | None -> Ok acc)
            | Ok _ -> Ok acc
        in
        match page 0 None [] with
        | Error _ as error -> error
        | Ok raw ->
            let known = Hashtbl.create 8 in
            List.iter
              (fun entry ->
                match Mcp.decode_event_type entry with
                | Some event_type -> (
                    match Mcp.known_event_of event_type with
                    | Some known_entry ->
                        Hashtbl.replace known event_type.Mcp.name known_entry
                    | None -> ())
                | None -> ())
              raw;
            client.event_types <- known;
            Ok
              (Hashtbl.fold
                 (fun _ entry acc -> entry.Mcp.event_type :: acc)
                 known []
              |> List.sort (fun (a : Mcp.event_type) (b : Mcp.event_type) ->
                     String.compare a.name b.name)))

let () =
  events_relist_hook :=
    fun client -> ignore (events_list ~timeout_ms:30_000 client)

let events_check ~timeout_ms client ~name ~arguments =
  let known =
    match Hashtbl.find_opt client.event_types name with
    | Some _ as known -> known
    | None -> (
        match events_list ~timeout_ms client with
        | Ok _ -> Hashtbl.find_opt client.event_types name
        | Error _ -> None)
  in
  match known with
  | Some known when List.mem "push" known.Mcp.event_type.delivery ->
      if
        known.Mcp.arguments_match
          (Option.value ~default:(Json.Object []) arguments)
      then Ok ()
      else
        Error
          (Mcp.Event_rejected
             {
               code = -32602;
               message =
                 Printf.sprintf
                   "Arguments for %s do not match its inputSchema" name;
             })
  | _ ->
      Error
        (Mcp.Event_rejected
           {
             code = -32023;
             message =
               Printf.sprintf "No push event type %s on MCP server %s" name
                 client.name;
           })

let events_stream ~timeout_ms client ~name ?arguments ?cursor ?max_age_ms
    ~on_message () =
  match events_check ~timeout_ms client ~name ~arguments with
  | Error _ as error -> error
  | Ok () ->
      let params =
        Json.Object
          ([ ("name", Json.String name) ]
          @ (match arguments with
             | Some arguments -> [ ("arguments", arguments) ]
             | None -> [])
          @ (match cursor with
             | Some (Some cursor) -> [ ("cursor", Json.String cursor) ]
             | Some None -> [ ("cursor", Json.Null) ]
             | None -> [])
          @
          match (cursor, max_age_ms) with
          | Some (Some _), None -> [ ("maxAgeMs", Json.Number "3600000") ]
          | _, Some max_age ->
              [ ("maxAgeMs", Json.Number (string_of_int max_age)) ]
          | _ -> [])
      in
      let headers =
        match Hashtbl.find_opt client.event_types name with
        | Some known ->
            (match Mcp.header_params known.Mcp.event_type.input_schema with
             | Ok params ->
                 Mcp.param_headers params
                   (Option.value ~default:(Json.Object []) arguments)
             | Error _ -> [])
        | None -> []
      in
      let rec attempt retried =
        let id = client.next_id in
        (* request() allocates its own id; pre-register under the
           id it will take so notifications route here. *)
        let stream = Mcp.create_event_stream name in
        Hashtbl.replace client.event_streams id stream;
        let outcome = ref None in
        let worker =
          Thread.create
            (fun () ->
              outcome :=
                Some
                  (request ~headers client ~timeout_ms "events/stream" params);
              Mcp.poke_event_stream stream)
            ()
        in
        let finish result =
          Hashtbl.remove client.event_streams id;
          (try Unix.close stream.Mcp.wake_r with _ -> ());
          (try Unix.close stream.Mcp.wake_w with _ -> ());
          result
        in
        let rec loop () =
          let messages =
            Mutex.lock stream.Mcp.queue_mutex;
            let drained = ref [] in
            while not (Queue.is_empty stream.Mcp.queue) do
              drained := Queue.pop stream.Mcp.queue :: !drained
            done;
            Mutex.unlock stream.Mcp.queue_mutex;
            List.rev !drained
          in
          List.iter
            (fun message ->
              match message with
              | Mcp.Event_event { name = event_name; data; _ } ->
                  let known = Hashtbl.find_opt client.event_types name in
                  if
                    event_name = name
                    && Option.fold ~none:false
                         ~some:(fun known -> known.Mcp.data_match data)
                         known
                  then on_message message
              | _ -> on_message message)
            messages;
          match stream.Mcp.terminated with
          | Some error ->
              ignore (Thread.join worker);
              finish (Error (Mcp.Event_terminated error))
          | None -> (
              match !outcome with
              | Some (Ok _) ->
                  ignore (Thread.join worker);
                  finish (Ok ())
              | Some (Error error) -> (
                  ignore (Thread.join worker);
                  match error with
                  | Rpc_code { code; _ }
                    when (not retried) && code = Mcp.header_mismatch_code -> (
                      ignore (finish (Ok ()));
                      match events_list ~timeout_ms client with
                      | Ok _ -> attempt true
                      | Error error ->
                          Error (Mcp.Event_failed (error_to_string error)))
                  | Rpc_code { code; message }
                    when List.mem code [ -32601; -32602; -32023; -32024; -32026 ] ->
                      finish (Error (Mcp.Event_rejected { code; message }))
                  | error ->
                      finish
                        (Error (Mcp.Event_failed (error_to_string error))))
              | None ->
                  let silence_deadline =
                    stream.Mcp.last_heard
                    +. (float_of_int stream.Mcp.silence_ms /. 1000.0)
                  in
                  let remaining = silence_deadline -. Unix.gettimeofday () in
                  if remaining <= 0.0 then
                    finish
                      (Error
                         (Mcp.Event_failed
                            (Printf.sprintf
                               "MCP server %s stopped sending event stream heartbeats"
                               client.name)))
                  else begin
                    (match Unix.select [ stream.Mcp.wake_r ] [] [] remaining with
                     | [ _ ], _, _ ->
                         let chunk = Bytes.create 64 in
                         ignore (Unix.read stream.Mcp.wake_r chunk 0 64)
                     | _ -> ());
                    loop ()
                  end)
        in
        loop ()
      in
      attempt false

let skills_list ~timeout_ms client =
  if not (skills_offered client) then
    Error (Rpc ("MCP server " ^ client.name ^ " does not offer skills"))
  else
    retrying ~timeout_ms (fun () ->
        match request client ~timeout_ms "skills/list" (Json.Object []) with
        | Error _ as error -> error
        | Ok (Json.Object fields) ->
            Ok
              (match List.assoc_opt "skills" fields with
               | Some (Json.Array items) -> Mcp.decode_skills items
               | _ -> [])
        | Ok _ -> Ok [])

let skills_get ~timeout_ms client ~uri =
  if not (skills_offered client) then
    Error (Rpc ("MCP server " ^ client.name ^ " does not offer skills"))
  else
    match
      request client ~timeout_ms "skills/get"
        (Json.Object [ ("uri", Json.String uri) ])
    with
    | Error _ as error -> error
    | Ok (Json.Object fields as result) -> (
        let entry =
          match List.assoc_opt "skill" fields with
          | Some entry -> entry
          | None -> result
        in
        match Mcp.decode_skill entry with
        | Some skill -> Ok skill
        | None -> Error (Rpc ("Invalid MCP skill entry for " ^ uri)))
    | Ok _ -> Error (Rpc ("Invalid MCP skill entry for " ^ uri))

let skills_read ~timeout_ms client (skill : Mcp.skill) ?ref () =
  let uri = Mcp.skill_file_uri skill ref in
  match read_resource ~timeout_ms client ~uri with
  | Error error -> Error (`Failed (error_to_string error))
  | Ok None ->
      Error (`Failed ("MCP server " ^ client.name ^ " offers no resources"))
  | Ok (Some content) -> (
      let file =
        List.find_map
          (function
            | Mcp.Resource_text { uri = part_uri; text; _ }
              when part_uri = uri ->
                Some { Mcp.uri; text = Some text; blob = None }
            | Mcp.Resource_blob { uri = part_uri; blob; _ }
              when part_uri = uri ->
                Some { Mcp.uri; text = None; blob = Some blob }
            | _ -> None)
          content.Mcp.contents
      in
      match file with
      | None -> Error (`Failed ("MCP skill file " ^ uri ^ " was not served"))
      | Some file -> (
          match Mcp.verify_skill_file skill ~uri file with
          | Ok file -> Ok file
          | Error mismatch -> Error (`Mismatch mismatch)))
