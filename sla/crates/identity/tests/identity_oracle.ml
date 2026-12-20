(* Oracle for the identity differential: drives the real
   lib/identity.ml against scripted Oauth_exec/Mcp_remote
   doubles (pure parts copied verbatim from the real
   modules) and real command execution. Prints canonical
   lines the SLA harness must reproduce byte-for-byte. *)

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if c = '\n' then Buffer.add_string buf "\\n"
      else if c = '\r' then Buffer.add_string buf "\\r"
      else if c = '\t' then Buffer.add_string buf "\\t"
      else if c = '\\' then Buffer.add_string buf "\\\\"
      else if code >= 32 && code < 127 then Buffer.add_char buf c
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" code))
    s;
  Buffer.contents buf

let line parts = print_endline (String.concat "|" parts)
let bstr b = if b then "true" else "false"
let istr = string_of_int

let rec json_canon = function
  | Json.Null -> "null"
  | Json.Bool b -> "b:" ^ bstr b
  | Json.Number raw -> "n:" ^ raw
  | Json.String s -> "s:" ^ esc s
  | Json.Array items -> "a:[" ^ String.concat "," (List.map json_canon items) ^ "]"
  | Json.Object fields ->
      "o:{"
      ^ String.concat ","
          (List.map (fun (k, v) -> esc k ^ "=" ^ json_canon v) fields)
      ^ "}"

let meta_canon = function
  | None -> "none"
  | Some fields ->
      String.concat ";" (List.map (fun (k, v) -> esc k ^ "=" ^ json_canon v) fields)

let value_canon = function
  | Credential.Key { key; metadata } ->
      "key|" ^ esc key ^ "|" ^ meta_canon metadata
  | Credential.OAuth { method_id; refresh; access; expires; metadata } ->
      "oauth|" ^ esc method_id ^ "|" ^ esc refresh ^ "|" ^ esc access ^ "|"
      ^ istr expires ^ "|" ^ meta_canon metadata
  | Credential.External { method_id; metadata } ->
      "external|" ^ esc method_id ^ "|" ^ meta_canon metadata

let opt_canon f = function None -> "none" | Some v -> f v

let info_canon = function
  | None -> "none"
  | Some (Identity.Oidc o) ->
      "oidc|" ^ esc o.name ^ "|" ^ esc o.issuer ^ "|" ^ esc o.client_id
      ^ "|secret=" ^ opt_canon esc o.client_secret
      ^ "|scope=" ^ opt_canon esc o.scope
      ^ "|token="
      ^ (match o.token with
         | None -> "none"
         | Some Identity.Access -> "access"
         | Some Identity.Id -> "id")
      ^ "|port=" ^ opt_canon istr o.callback_port
      ^ "|redirect=" ^ opt_canon esc o.redirect_uri
  | Some (Identity.Command c) ->
      "command|" ^ esc c.command_name ^ "|"
      ^ String.concat "," (List.map esc c.argv)

let error_canon = function
  | Identity.Not_found id -> "not_found|" ^ esc id
  | Identity.Sign_in_required { identity; name; reason } ->
      "sign_in|" ^ esc identity ^ "|" ^ esc name ^ "|reason="
      ^ opt_canon esc reason
  | Identity.Token_error { identity; name; detail } ->
      "token|" ^ esc identity ^ "|" ^ esc name ^ "|" ^ esc detail

let show_token_result tag = function
  | Ok token -> line [ tag; "ok"; esc token ]
  | Error e ->
      line [ tag; "error"; error_canon e ];
      line [ tag ^ ".msg"; esc (Identity.error_message e) ]

let show_req_log tag =
  List.iteri
    (fun i (r : Oauth_exec.http_request) ->
      line
        [ tag ^ ".req" ^ istr i; r.meth; esc r.url;
          String.concat ";" (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) r.headers);
          esc r.body ])
    !Oauth_exec.req_log

let show_respond_log tag =
  List.iteri
    (fun i (status, ct, body) ->
      line [ tag ^ ".resp" ^ istr i; istr status; esc ct; istr (String.length body); esc body ])
    !Oauth_exec.respond_log

let show_logs tag =
  show_req_log tag;
  show_respond_log tag;
  line [ tag ^ ".nowcalls"; istr !Oauth_exec.now_calls ];
  line [ tag ^ ".closes"; istr !Oauth_exec.close_count ];
  List.iteri
    (fun i (host, port) -> line [ tag ^ ".listen" ^ istr i; esc host; istr port ])
    !Oauth_exec.listen_log

let resp status body : (Oauth_exec.http_response, string) result =
  Ok { Oauth_exec.status; headers = []; body }

let err_resp message : (Oauth_exec.http_response, string) result = Error message

let setup ~transport ~now ~listen ~poll =
  Oauth_exec.reset ();
  Oauth_exec.transport_queue := transport;
  Oauth_exec.now_queue := now;
  Oauth_exec.listen_queue := listen;
  Oauth_exec.poll_queue := poll;
  Mcp_remote.test_state := "test-state";
  Mcp_remote.test_verifier := "test-verifier";
  Oauth_exec.make_env ()

let oidc ?(name = "Acme") ?(issuer = "https://idp.example")
    ?(client_id = "client-1") ?client_secret ?scope ?token ?callback_port
    ?redirect_uri () : Identity.oidc =
  { name; issuer; client_id; client_secret; scope; token; callback_port; redirect_uri }

let meta_body ?(issuer = "https://idp.example")
    ?(auth_ep = "https://idp.example/authorize")
    ?(token_ep = "https://idp.example/token")
    ?(methods = [ "client_secret_basic"; "client_secret_post" ]) () =
  let methods_json =
    String.concat "," (List.map (fun m -> "\"" ^ m ^ "\"") methods)
  in
  Printf.sprintf
    "{\"issuer\":\"%s\",\"authorization_endpoint\":\"%s\",\"token_endpoint\":\"%s\",\"token_endpoint_auth_methods_supported\":[%s]}"
    issuer auth_ep token_ep methods_json

let jwt payload =
  "eyJhbGciOiJub25lIn0." ^ Mcp_remote.base64url payload ^ ".sig"

let oauth_value ?(method_id = "oidc") ?(refresh = "rtok") ?(access = "atok")
    ?(expires = 0) ?(metadata = None) () =
  Credential.OAuth { method_id; refresh; access; expires; metadata }

let std_meta ?(issuer = "https://idp.example") ?(client_id = "client-1") extra =
  Some
    ([ ("issuer", Json.String issuer); ("client_id", Json.String client_id) ]
     @ extra)

(* --- constants and Mcp_remote helpers --- *)

let const_cases () =
  line [ "const.method_id"; Identity.method_id ];
  line [ "const.integration"; Identity.integration_id "acme" ];
  line [ "const.refresh_ahead"; istr Identity.refresh_ahead_ms ];
  line [ "const.command_ttl"; istr Identity.command_ttl_ms ];
  line [ "const.command_timeout"; istr Identity.command_timeout_ms ];
  line [ "const.default_scope"; Identity.default_scope ];
  line [ "const.unknown_lifetime"; istr Identity.unknown_lifetime_ms ];
  let urls = Mcp_remote.authorization_server_metadata_urls "https://idp.example/tenant/" in
  List.iteri (fun i u -> line [ "mcp.urls" ^ istr i; esc u ]) urls;
  let urls2 = Mcp_remote.authorization_server_metadata_urls "not a url" in
  line [ "mcp.urls_bad"; istr (List.length urls2) ];
  let u1 =
    Mcp_remote.authorization_url ~endpoint:"https://idp.example/authorize"
      ~client_id:"client-1" ~redirect_uri:"http://127.0.0.1:8080/cb"
      ~scope:(Some "openid profile") ~state:"st" ~verifier:"verifier-1"
      ~resource:None
  in
  line [ "mcp.auth_url"; esc u1 ];
  let u2 =
    Mcp_remote.authorization_url ~endpoint:"https://idp.example/authorize?x=1"
      ~client_id:"c&=" ~redirect_uri:"http://127.0.0.1/cb" ~scope:None
      ~state:"s t" ~verifier:"" ~resource:(Some "https://res.example")
  in
  line [ "mcp.auth_url2"; esc u2 ];
  let prep tag server url =
    match Mcp_remote.prepare_authorization_url ~server_url:server url with
    | Ok u -> line [ tag; "ok"; esc u ]
    | Error e -> line [ tag; "error"; esc e ]
  in
  prep "mcp.prep.google" "https://accounts.google.com"
    "https://accounts.google.com/o/oauth2/auth?client_id=x";
  prep "mcp.prep.google_has" "https://accounts.google.com"
    "https://accounts.google.com/auth?access_type=online";
  prep "mcp.prep.google_noq" "https://accounts.google.com"
    "https://accounts.google.com/auth";
  prep "mcp.prep.evil" "https://accounts.google.com.evil.com"
    "https://accounts.google.com.evil.com/auth";
  prep "mcp.prep.ftp" "ftp://idp.example" "ftp://idp.example/auth";
  prep "mcp.prep.bare" "x" "notaurl";
  prep "mcp.prep.empty_scheme" "x" "://x";
  prep "mcp.prep.port" "https://accounts.google.com:443"
    "https://accounts.google.com:443/auth";
  let auth_case tag supported secret =
    let headers, fields =
      Mcp_remote.token_client_auth ~supported ~registered_method:None
        ~client_id:"cid" ~client_secret:secret
    in
    line
      [ tag;
        String.concat ";" (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) headers);
        String.concat ";" (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) fields) ]
  in
  auth_case "mcp.auth.basic" [ "client_secret_basic" ] (Some "s&c=r et");
  auth_case "mcp.auth.post" [ "client_secret_post" ] (Some "pw");
  auth_case "mcp.auth.none_only" [ "none" ] (Some "pw");
  auth_case "mcp.auth.undeclared" [] (Some "pw");
  auth_case "mcp.auth.pk" [ "private_key_jwt" ] (Some "pw");
  auth_case "mcp.auth.nosecret" [ "client_secret_basic" ] None;
  auth_case "mcp.auth.emptysecret" [ "client_secret_basic" ] (Some "");
  let oe tag body =
    let e = Mcp_remote.parse_oauth_error body in
    line [ tag; esc e.code; esc e.message; opt_canon esc e.uri ]
  in
  oe "mcp.oe.full"
    "{\"error\":\"invalid_grant\",\"error_description\":\"bad grant\",\"error_uri\":\"https://e.example\"}";
  oe "mcp.oe.nodesc" "{\"error\":\"invalid_client\"}";
  oe "mcp.oe.emptydesc" "{\"error\":\"invalid_client\",\"error_description\":\"\"}";
  oe "mcp.oe.emptycode" "{\"error\":\"\"}";
  oe "mcp.oe.html" "<html>bad</html>";
  oe "mcp.oe.array" "[]";
  let val_case tag expected meta_json =
    match Json.parse meta_json with
    | Ok json -> (
        match Mcp_remote.decode_server_metadata json with
        | Some m -> (
            match Mcp_remote.validate_metadata_issuer ~expected m with
            | Ok () -> line [ tag; "ok" ]
            | Error e -> line [ tag; "error"; esc e ])
        | None -> line [ tag; "nodecode" ])
    | Error _ -> line [ tag; "noparse" ]
  in
  val_case "mcp.val.slash" "https://idp.example" "{\"issuer\":\"https://idp.example/\"}";
  val_case "mcp.val.case" "https://idp.example" "{\"issuer\":\"https://IDP.EXAMPLE\"}";
  val_case "mcp.val.port" "https://idp.example:443" "{\"issuer\":\"https://idp.example\"}";
  val_case "mcp.val.missing" "https://idp.example" "{}";
  val_case "mcp.val.query" "https://idp.example?x=1" "{\"issuer\":\"https://idp.example?x=1\"}";
  val_case "mcp.val.httpport" "http://idp.example:80/a" "{\"issuer\":\"http://idp.example/a/\"}";
  let qp tag url =
    line
      [ tag;
        String.concat ";"
          (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) (Oauth_exec.query_params url)) ]
  in
  qp "idx.qp.basic" "http://x/cb?a=1&b=two+words&c=%41%zz&d";
  qp "idx.qp.fragment" "http://x/cb#state=s&code=c";
  qp "idx.qp.query_frag" "http://x/cb?a=1#frag";
  qp "idx.qp.empty" "http://x/cb?";
  qp "idx.qp.none" "http://x/cb";
  let pasted tag text =
    match Oauth_exec.pasted ~state:"test-state" text with
    | Error e -> line [ tag; "error"; esc e ]
    | Ok (`Provider_error (params, error)) ->
        line
          [ tag; "provider_error"; esc error;
            String.concat ";" (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) params) ]
    | Ok (`Code (params, code)) ->
        line
          [ tag; "code"; esc code;
            String.concat ";" (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) params) ]
  in
  pasted "idx.pasted.nourl" "hello";
  pasted "idx.pasted.wrongstate" "http://x/cb?state=no&code=c";
  pasted "idx.pasted.code" "http://x/cb?state=test-state&code=c1&iss=https%3A%2F%2Fidp.example";
  pasted "idx.pasted.err" "http://x/cb?state=test-state&error=access_denied&error_description=Nope";
  pasted "idx.pasted.errempty" "http://x/cb?state=test-state&error=access_denied&error_description=";
  pasted "idx.pasted.frag" "http://x/cb#state=test-state&code=c";
  pasted "idx.pasted.nocode" "http://x/cb?state=test-state";
  pasted "idx.pasted.trim" "  http://x/cb?state=test-state&code=c2  ";
  line [ "idx.b64"; esc (Oauth_exec.base64url_decode "eyJleHAiOjF9==") ];
  line [ "idx.b64.std"; esc (Oauth_exec.base64url_decode "aGVsbG8+/w==") ];
  line [ "idx.b64.bad"; esc (Oauth_exec.base64url_decode "!!!") ];
  line [ "idx.b64.partial"; esc (Oauth_exec.base64url_decode "YQ") ]

(* --- config decoding --- *)

let info_case tag text =
  match Json.parse text with
  | Ok json -> line [ tag; info_canon (Identity.info_of_json json) ]
  | Error _ -> line [ tag; "noparse" ]

let info_cases () =
  info_case "info.oidc_full"
    "{\"type\":\"oidc\",\"name\":\"Acme\",\"issuer\":\"https://idp.example\",\"client_id\":\"c1\",\"client_secret\":\"shh\",\"scope\":\"openid email\",\"token\":\"id\",\"callback_port\":8080,\"redirect_uri\":\"http://127.0.0.1:8080/cb\"}";
  info_case "info.oidc_min"
    "{\"type\":\"oidc\",\"name\":\"A\",\"issuer\":\"i\",\"client_id\":\"c\"}";
  info_case "info.token_access"
    "{\"type\":\"oidc\",\"name\":\"A\",\"issuer\":\"i\",\"client_id\":\"c\",\"token\":\"access\"}";
  info_case "info.token_other"
    "{\"type\":\"oidc\",\"name\":\"A\",\"issuer\":\"i\",\"client_id\":\"c\",\"token\":\"ID\"}";
  info_case "info.port0"
    "{\"type\":\"oidc\",\"name\":\"A\",\"issuer\":\"i\",\"client_id\":\"c\",\"callback_port\":0}";
  info_case "info.port65535"
    "{\"type\":\"oidc\",\"name\":\"A\",\"issuer\":\"i\",\"client_id\":\"c\",\"callback_port\":65535}";
  info_case "info.port65536"
    "{\"type\":\"oidc\",\"name\":\"A\",\"issuer\":\"i\",\"client_id\":\"c\",\"callback_port\":65536}";
  info_case "info.portfloat"
    "{\"type\":\"oidc\",\"name\":\"A\",\"issuer\":\"i\",\"client_id\":\"c\",\"callback_port\":8080.5}";
  info_case "info.portexp"
    "{\"type\":\"oidc\",\"name\":\"A\",\"issuer\":\"i\",\"client_id\":\"c\",\"callback_port\":1e2}";
  info_case "info.portstr"
    "{\"type\":\"oidc\",\"name\":\"A\",\"issuer\":\"i\",\"client_id\":\"c\",\"callback_port\":\"8080\"}";
  info_case "info.missing_issuer"
    "{\"type\":\"oidc\",\"name\":\"A\",\"client_id\":\"c\"}";
  info_case "info.name_num"
    "{\"type\":\"oidc\",\"name\":5,\"issuer\":\"i\",\"client_id\":\"c\"}";
  info_case "info.dup_name"
    "{\"type\":\"oidc\",\"name\":\"first\",\"name\":\"second\",\"issuer\":\"i\",\"client_id\":\"c\"}";
  info_case "info.command"
    "{\"type\":\"command\",\"name\":\"Cmd\",\"command\":[\"/bin/echo\",\"hi\"]}";
  info_case "info.command_empty"
    "{\"type\":\"command\",\"name\":\"Cmd\",\"command\":[]}";
  info_case "info.command_mixed"
    "{\"type\":\"command\",\"name\":\"Cmd\",\"command\":[\"a\",1]}";
  info_case "info.command_notarray"
    "{\"type\":\"command\",\"name\":\"Cmd\",\"command\":\"echo\"}";
  info_case "info.command_noname" "{\"type\":\"command\",\"command\":[\"a\"]}";
  info_case "info.type_other" "{\"type\":\"saml\",\"name\":\"A\"}";
  info_case "info.type_missing" "{\"name\":\"A\"}";
  info_case "info.array" "[1,2]";
  info_case "info.string" "\"oidc\"";
  let conf tag docs =
    let parsed =
      List.map
        (fun d -> match Json.parse d with Ok j -> j | Error _ -> Json.Null)
        docs
    in
    let result = Identity.configured parsed in
    line
      [ tag;
        String.concat ";"
          (List.map (fun (id, info) -> esc id ^ "=" ^ Identity.name_of info) result) ]
  in
  conf "conf.override"
    [ "{\"a\":{\"type\":\"oidc\",\"name\":\"A1\",\"issuer\":\"i\",\"client_id\":\"c\"},\"b\":{\"type\":\"command\",\"name\":\"B1\",\"command\":[\"x\"]}}";
      "{\"a\":{\"type\":\"oidc\",\"name\":\"A2\",\"issuer\":\"i\",\"client_id\":\"c\"},\"c\":{\"type\":\"nope\"}}";
      "{\"b\":{\"type\":\"command\",\"name\":\"B2\",\"command\":[\"y\"]}}" ];
  conf "conf.nonobject" [ "42"; "{\"a\":{\"type\":\"command\",\"name\":\"A\",\"command\":[]}}" ];
  conf "conf.dupkey"
    [ "{\"a\":{\"type\":\"command\",\"name\":\"A1\",\"command\":[]},\"a\":{\"type\":\"command\",\"name\":\"A2\",\"command\":[]}}" ];
  conf "conf.empty" [];
  conf "conf.order"
    [ "{\"x\":{\"type\":\"command\",\"name\":\"X\",\"command\":[]},\"y\":{\"type\":\"command\",\"name\":\"Y\",\"command\":[]},\"z\":{\"type\":\"command\",\"name\":\"Z\",\"command\":[]}}" ]

(* --- errors, headers, ownership --- *)

let header_cases () =
  let show_err tag e =
    line [ tag; error_canon e ];
    line [ tag ^ ".msg"; esc (Identity.error_message e) ]
  in
  show_err "err.not_found" (Identity.Not_found "acme");
  show_err "err.signin_reason"
    (Identity.Sign_in_required
       { identity = "acme"; name = "Acme"; reason = Some "The sign-in expired" });
  show_err "err.signin_plain"
    (Identity.Sign_in_required { identity = "acme"; name = "Acme"; reason = None });
  show_err "err.token"
    (Identity.Token_error { identity = "acme"; name = "Acme"; detail = "boom" });
  let ref_case tag headers =
    line [ tag; String.concat "," (List.map esc (Identity.referenced headers)) ]
  in
  ref_case "ref.basic" [ ("A", "Bearer {identity:acme}") ];
  ref_case "ref.multi"
    [ ("A", "{identity:a} and {identity:b}"); ("B", "{identity:a} again {identity:c}") ];
  ref_case "ref.empty_id" [ ("A", "{identity:}") ];
  ref_case "ref.unterminated" [ ("A", "{identity:abc") ];
  ref_case "ref.exact_end" [ ("A", "{identity:x}") ];
  ref_case "ref.nested" [ ("A", "{identity:{identity:x}}") ];
  ref_case "ref.brace_in_id" [ ("A", "{identity:a{b}c}") ];
  ref_case "ref.none" [ ("A", "plain"); ("B", "{other:x}") ];
  ref_case "ref.empty" [];
  let fill_case tag tokens value =
    line [ tag; esc (Identity.fill_value tokens value) ]
  in
  fill_case "fill.basic" [ ("a", "TA") ] "{identity:a}-{identity:b}-{identity:a}";
  fill_case "fill.partial" [ ("a", "TA") ] "x{identity:a";
  fill_case "fill.empty_id" [ ("a", "TA") ] "{identity:}";
  fill_case "fill.plain" [] "nothing";
  fill_case "fill.adjacent" [ ("a", "1"); ("b", "2") ] "{identity:a}{identity:b}";
  let bearer_case tag headers token =
    line
      [ tag;
        String.concat ";"
          (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) (Identity.bearer headers token)) ]
  in
  bearer_case "bearer.replace"
    [ ("Authorization", "old"); ("authorization", "older"); ("X", "1");
      ("AUTHORIZATION", "x"); (" Authorization", "spaced") ]
    "tok";
  bearer_case "bearer.empty" [] "tok";
  let reqh_case tag identity token headers filled =
    line
      [ tag;
        String.concat ";"
          (List.map
             (fun (k, v) -> esc k ^ "=" ^ esc v)
             (Identity.request_headers ~identity ~token ~headers ~filled)) ]
  in
  reqh_case "reqh.referenced" "acme" "tok"
    [ ("A", "{identity:acme}") ] [ ("A", "filled") ];
  reqh_case "reqh.bearer" "acme" "tok"
    [ ("A", "{identity:other}") ] [ ("A", "filled") ];
  let idp = oidc () in
  let owns_case tag value = line [ tag; bstr (Identity.owns idp value) ] in
  owns_case "owns.ok" (oauth_value ~metadata:(std_meta []) ());
  owns_case "owns.slashes"
    (oauth_value ~metadata:(std_meta ~issuer:"https://idp.example///" []) ());
  owns_case "owns.client"
    (oauth_value ~metadata:(std_meta ~client_id:"other" []) ());
  owns_case "owns.method"
    (oauth_value ~method_id:"other" ~metadata:(std_meta []) ());
  owns_case "owns.nometa" (oauth_value ());
  owns_case "owns.noissuer"
    (oauth_value ~metadata:(Some [ ("client_id", Json.String "client-1") ]) ());
  owns_case "owns.issuernum"
    (oauth_value
       ~metadata:
         (Some
            [ ("issuer", Json.Number "5"); ("client_id", Json.String "client-1") ])
       ());
  owns_case "owns.key" (Credential.Key { key = "k"; metadata = None });
  owns_case "owns.external"
    (Credential.External { method_id = "oidc"; metadata = std_meta [] });
  let inv_case tag value =
    line [ tag; value_canon (Identity.invalidated value) ];
    line [ tag ^ ".rejected"; bstr (Identity.rejected value) ];
    line [ tag ^ ".inv_rejected"; bstr (Identity.rejected (Identity.invalidated value)) ]
  in
  inv_case "inv.oauth" (oauth_value ~metadata:(std_meta []) ());
  inv_case "inv.nometa" (oauth_value ());
  inv_case "inv.dup_rejected"
    (oauth_value
       ~metadata:
         (std_meta
            [ ("rejected", Json.Bool false); ("rejected", Json.Bool true) ])
       ());
  inv_case "inv.rejected_false"
    (oauth_value ~metadata:(std_meta [ ("rejected", Json.Bool false) ]) ());
  inv_case "inv.rejected_str"
    (oauth_value ~metadata:(std_meta [ ("rejected", Json.String "yes") ]) ());
  inv_case "inv.key" (Credential.Key { key = "k"; metadata = None })

(* --- claims, sign-in --- *)

let claims_cases () =
  let claims_case tag token =
    (match Identity.claims token with
     | None -> line [ tag; "none" ]
     | Some c ->
         line
           [ tag;
             "exp="
             ^ (match c.exp with
                | None -> "none"
                | Some f -> Printf.sprintf "%016Lx" (Int64.bits_of_float f));
             "email=" ^ opt_canon esc c.email;
             "pref=" ^ opt_canon esc c.preferred_username;
             "name=" ^ opt_canon esc c.claim_name ]);
    line [ tag ^ ".expiry"; opt_canon istr (Identity.expiry token) ]
  in
  claims_case "claims.full"
    (jwt "{\"exp\":2000000000,\"email\":\"a@b.c\",\"preferred_username\":\"pu\",\"name\":\"Nm\"}");
  claims_case "claims.exp_float" (jwt "{\"exp\":2000000000.5}");
  claims_case "claims.exp_frac" (jwt "{\"exp\":123.4567}");
  claims_case "claims.exp_small" (jwt "{\"exp\":0.0009}");
  claims_case "claims.exp_neg" (jwt "{\"exp\":-1.5}");
  claims_case "claims.exp_sci" (jwt "{\"exp\":1e3}");
  claims_case "claims.exp_huge" (jwt "{\"exp\":1e15}");
  claims_case "claims.exp_str" (jwt "{\"exp\":\"2000\"}");
  claims_case "claims.no_exp" (jwt "{\"email\":\"x@y.z\"}");
  claims_case "claims.array" (jwt "[1,2]");
  claims_case "claims.badjson" (jwt "{oops");
  claims_case "claims.one_part" "onlyone";
  claims_case "claims.empty_payload" "a..c";
  claims_case "claims.short_payload" "a.b";
  claims_case "claims.padded" ("h." ^ Mcp_remote.base64url "{\"exp\":1}" ^ "==.s");
  claims_case "claims.empty" "";
  let idp = oidc () in
  let idp_id = oidc ~token:Identity.Id () in
  let si tag id identity required =
    let s = Identity.sign_in ~id ~identity ~required in
    line
      [ tag; esc s.sign_in_method_id; esc s.sign_in_label;
        esc s.identity_integration_id; esc s.identity_name;
        (match s.required with
         | None -> "none"
         | Some (status, message) -> esc status ^ ":" ^ esc message) ]
  in
  si "signin.required" "acme" idp true;
  si "signin.optional" "acme" idp false;
  let status_case tag identity credential =
    line
      [ tag;
        (match Identity.sign_in_status identity credential with
         | None -> "none"
         | Some (status, message) -> esc status ^ ":" ^ esc message);
        esc (Identity.sign_in_label identity credential) ]
  in
  let good_id_token =
    jwt "{\"exp\":2000000000,\"email\":\"a@b.c\",\"preferred_username\":\"pu\",\"name\":\"Nm\"}"
  in
  status_case "status.ok" idp (oauth_value ~metadata:(std_meta []) ());
  status_case "status.rejected" idp
    (oauth_value ~metadata:(std_meta [ ("rejected", Json.Bool true) ]) ());
  status_case "status.id_missing" idp_id (oauth_value ~metadata:(std_meta []) ());
  status_case "status.id_ok" idp_id
    (oauth_value ~metadata:(std_meta [ ("idToken", Json.String good_id_token) ]) ());
  status_case "status.wrong" idp
    (oauth_value ~metadata:(std_meta ~issuer:"https://other.example" []) ());
  status_case "status.key" idp (Credential.Key { key = "k"; metadata = None });
  status_case "status.label_pref" idp
    (oauth_value
       ~metadata:
         (std_meta
            [ ("idToken", Json.String (jwt "{\"preferred_username\":\"pu\",\"name\":\"Nm\"}")) ])
       ());
  status_case "status.label_name" idp
    (oauth_value
       ~metadata:
         (std_meta [ ("idToken", Json.String (jwt "{\"name\":\"Nm\"}")) ])
       ());
  status_case "status.label_bad" idp
    (oauth_value ~metadata:(std_meta [ ("idToken", Json.String "x") ]) ());
  status_case "status.label_empty_claims" idp
    (oauth_value ~metadata:(std_meta [ ("idToken", Json.String (jwt "{}")) ]) ())

(* --- loopback redirect --- *)

let loopback_cases () =
  let case tag identity =
    match Identity.loopback_redirect identity with
    | Error e -> line [ tag; "error"; esc e ]
    | Ok None -> line [ tag; "none" ]
    | Ok (Some (host, port, path)) ->
        line [ tag; "some"; esc host; istr port; esc path ]
  in
  case "loop.none" (oidc ());
  case "loop.ok" (oidc ~redirect_uri:"http://127.0.0.1:8080/cb" ());
  case "loop.localhost" (oidc ~redirect_uri:"http://localhost:9090/auth/callback" ());
  case "loop.nopath" (oidc ~redirect_uri:"http://127.0.0.1:8080" ());
  case "loop.query" (oidc ~redirect_uri:"http://127.0.0.1:8080/cb?x=1" ());
  case "loop.https" (oidc ~redirect_uri:"https://127.0.0.1:8080/cb" ());
  case "loop.upper_scheme" (oidc ~redirect_uri:"HTTP://127.0.0.1:8080/cb" ());
  case "loop.host" (oidc ~redirect_uri:"http://example.com:8080/cb" ());
  case "loop.noport" (oidc ~redirect_uri:"http://127.0.0.1/cb" ());
  case "loop.emptyport" (oidc ~redirect_uri:"http://127.0.0.1:/cb" ());
  case "loop.hexport" (oidc ~redirect_uri:"http://127.0.0.1:0x1F90/cb" ());
  case "loop.plusport" (oidc ~redirect_uri:"http://127.0.0.1:+8080/cb" ());
  case "loop.junkport" (oidc ~redirect_uri:"http://127.0.0.1:8080x/cb" ());
  case "loop.negport" (oidc ~redirect_uri:"http://127.0.0.1:-1/cb" ());
  case "loop.minport"
    (oidc ~redirect_uri:"http://127.0.0.1:-4611686018427387904/cb" ());
  case "loop.bigport"
    (oidc ~redirect_uri:"http://127.0.0.1:99999999999999999999999/cb" ());
  case "loop.userinfo" (oidc ~redirect_uri:"http://user@127.0.0.1:8080/cb" ());
  case "loop.ipv6" (oidc ~redirect_uri:"http://[::1]:8080/cb" ());
  case "loop.noscheme" (oidc ~redirect_uri:"127.0.0.1:8080/cb" ());
  case "loop.oneslash" (oidc ~redirect_uri:"http:/127.0.0.1:8080/cb" ());
  case "loop.port_match"
    (oidc ~callback_port:8080 ~redirect_uri:"http://127.0.0.1:8080/cb" ());
  case "loop.port_mismatch"
    (oidc ~callback_port:9090 ~redirect_uri:"http://127.0.0.1:8080/cb" ())

(* --- discovery, tokens, refresh --- *)

let metadata_canon (m : Mcp_remote.server_metadata) =
  String.concat "|"
    [ "issuer=" ^ opt_canon esc m.issuer;
      "auth=" ^ opt_canon esc m.authorization_endpoint;
      "token=" ^ opt_canon esc m.token_endpoint;
      "reg=" ^ opt_canon esc m.registration_endpoint;
      "scopes=" ^ String.concat "," (List.map esc m.scopes_supported);
      "cimd=" ^ bstr m.client_id_metadata_document_supported;
      "methods=" ^ String.concat "," (List.map esc m.token_endpoint_auth_methods_supported) ]

let discover_cases () =
  let case tag identity transport =
    let env = setup ~transport ~now:[] ~listen:[] ~poll:[] in
    (match Identity.discover env identity with
     | Ok m -> line [ tag; "ok"; metadata_canon m ]
     | Error e -> line [ tag; "error"; esc e ]);
    show_req_log tag
  in
  case "disc.first" (oidc ()) [ resp 200 (meta_body ()) ];
  case "disc.second" (oidc ()) [ resp 404 "no"; resp 200 (meta_body ()) ];
  case "disc.err_parse_ok" (oidc ~issuer:"https://idp.example/tenant/" ())
    [ err_resp "conn refused"; resp 200 "{oops";
      resp 200 (meta_body ~issuer:"https://idp.example/tenant" ()) ];
  case "disc.missing_token" (oidc ())
    [ resp 200 "{\"issuer\":\"https://idp.example\",\"authorization_endpoint\":\"https://idp.example/a\"}";
      resp 200 "{\"issuer\":\"https://idp.example\",\"token_endpoint\":\"https://idp.example/t\"}";
      resp 200 (meta_body ()) ];
  case "disc.mismatch" (oidc ())
    [ resp 200 (meta_body ~issuer:"https://evil.example" ()); resp 200 (meta_body ()) ];
  case "disc.slash_ok" (oidc ())
    [ resp 200 (meta_body ~issuer:"https://idp.example/" ()) ];
  case "disc.no_issuer" (oidc ())
    [ resp 200
        "{\"authorization_endpoint\":\"https://idp.example/a\",\"token_endpoint\":\"https://idp.example/t\"}" ];
  case "disc.all_fail" (oidc ()) [ resp 404 "a"; resp 500 "b"; err_resp "down" ];
  case "disc.bad_issuer" (oidc ~issuer:"not a url" ()) [];
  case "disc.case_mismatch" (oidc ())
    [ resp 200 (meta_body ~issuer:"https://IDP.EXAMPLE" ()) ];
  case "disc.default_port" (oidc ~issuer:"https://idp.example:443" ())
    [ resp 200 (meta_body ()) ];
  case "disc.array" (oidc ()) [ resp 200 "[1]"; resp 200 (meta_body ()) ];
  case "disc.redirect_status" (oidc ()) [ resp 301 ""; resp 299 (meta_body ()) ];
  case "disc.query_issuer" (oidc ~issuer:"https://idp.example?x=1" ())
    [ resp 200 (meta_body ~issuer:"https://idp.example?x=1" ()) ];
  case "disc.full_meta" (oidc ())
    [ resp 200
        "{\"issuer\":\"https://idp.example\",\"authorization_endpoint\":\"https://idp.example/a\",\"token_endpoint\":\"https://idp.example/t\",\"registration_endpoint\":\"https://idp.example/r\",\"scopes_supported\":[\"openid\",\"email\",5],\"client_id_metadata_document_supported\":true,\"token_endpoint_auth_methods_supported\":[\"none\"]}" ]

let tokens_canon (t : Identity.tokens) =
  String.concat "|"
    [ esc t.access_token; "refresh=" ^ opt_canon esc t.refresh_token;
      "id=" ^ opt_canon esc t.id_token; "expires_in=" ^ opt_canon istr t.expires_in;
      "scope=" ^ opt_canon esc t.scope ]

let token_cases () =
  let case tag body =
    match Identity.decode_tokens body with
    | Ok t -> line [ tag; "ok"; tokens_canon t ]
    | Error e -> line [ tag; "error"; esc e ]
  in
  case "tokdec.full"
    "{\"access_token\":\"at\",\"refresh_token\":\"rt\",\"id_token\":\"it\",\"expires_in\":3600,\"scope\":\"openid\"}";
  case "tokdec.min" "{\"access_token\":\"at\"}";
  case "tokdec.no_access" "{\"refresh_token\":\"rt\"}";
  case "tokdec.access_num" "{\"access_token\":5}";
  case "tokdec.array" "[]";
  case "tokdec.empty" "";
  case "tokdec.bad" "{";
  case "tokdec.exp_float" "{\"access_token\":\"at\",\"expires_in\":3600.0}";
  case "tokdec.exp_frac" "{\"access_token\":\"at\",\"expires_in\":3600.5}";
  case "tokdec.exp_str" "{\"access_token\":\"at\",\"expires_in\":\"3600\"}";
  case "tokdec.exp_huge" "{\"access_token\":\"at\",\"expires_in\":1e20}";
  case "tokdec.exp_neg" "{\"access_token\":\"at\",\"expires_in\":-10}";
  let cred_case tag ~now_ms ~identity ~tokens ~previous =
    line
      [ tag;
        value_canon (Identity.to_credential ~now_ms ~identity ~tokens ~previous) ]
  in
  let toks ?refresh_token ?id_token ?expires_in ?scope access_token : Identity.tokens =
    { access_token; refresh_token; id_token; expires_in; scope }
  in
  let prev ?(refresh = "oldr") ?id_token () =
    Some
      (oauth_value ~refresh
         ~metadata:
           (std_meta
              (match id_token with
               | Some t -> [ ("idToken", Json.String t) ]
               | None -> []))
         ())
  in
  let now = 1000000 in
  cred_case "cred.expires_in" ~now_ms:now ~identity:(oidc ())
    ~tokens:(toks ~expires_in:3600 "at") ~previous:None;
  cred_case "cred.jwt_access" ~now_ms:now ~identity:(oidc ())
    ~tokens:(toks ~expires_in:0 (jwt "{\"exp\":2000000}")) ~previous:None;
  cred_case "cred.opaque_refresh" ~now_ms:now ~identity:(oidc ())
    ~tokens:(toks ~refresh_token:"nr" "opaque") ~previous:None;
  cred_case "cred.opaque_bare" ~now_ms:now ~identity:(oidc ())
    ~tokens:(toks "opaque") ~previous:None;
  cred_case "cred.prev_refresh" ~now_ms:now ~identity:(oidc ())
    ~tokens:(toks "opaque") ~previous:(prev ());
  cred_case "cred.id_min" ~now_ms:now ~identity:(oidc ~token:Identity.Id ())
    ~tokens:(toks ~expires_in:3600 ~id_token:(jwt "{\"exp\":1500}") "at")
    ~previous:None;
  cred_case "cred.id_noexp" ~now_ms:now ~identity:(oidc ~token:Identity.Id ())
    ~tokens:(toks ~expires_in:3600 ~id_token:(jwt "{}") "at") ~previous:None;
  cred_case "cred.id_access_past" ~now_ms:now ~identity:(oidc ~token:Identity.Id ())
    ~tokens:(toks ~id_token:(jwt "{\"exp\":2000}") (jwt "{\"exp\":900}"))
    ~previous:None;
  cred_case "cred.prev_id_reuse" ~now_ms:now ~identity:(oidc ())
    ~tokens:(toks ~expires_in:60 "at")
    ~previous:(prev ~id_token:(jwt "{\"exp\":2000000}") ());
  cred_case "cred.prev_id_expired" ~now_ms:now ~identity:(oidc ())
    ~tokens:(toks ~expires_in:60 "at")
    ~previous:(prev ~id_token:(jwt "{\"exp\":500}") ());
  cred_case "cred.prev_id_noexp" ~now_ms:now ~identity:(oidc ())
    ~tokens:(toks ~expires_in:60 "at") ~previous:(prev ~id_token:(jwt "{}") ());
  cred_case "cred.prev_id_neg_now" ~now_ms:(-5) ~identity:(oidc ())
    ~tokens:(toks ~expires_in:60 "at") ~previous:(prev ~id_token:(jwt "{}") ());
  cred_case "cred.neg_expires_in" ~now_ms:now ~identity:(oidc ())
    ~tokens:(toks ~expires_in:(-10) "at") ~previous:None;
  cred_case "cred.scope_order" ~now_ms:now ~identity:(oidc ())
    ~tokens:(toks ~expires_in:60 ~scope:"openid email" ~id_token:(jwt "{}") "at")
    ~previous:None;
  cred_case "cred.id_only_expiry" ~now_ms:now ~identity:(oidc ~token:Identity.Id ())
    ~tokens:(toks ~id_token:(jwt "{\"exp\":2000}") "opaque") ~previous:None;
  cred_case "cred.prev_key" ~now_ms:now ~identity:(oidc ())
    ~tokens:(toks "opaque")
    ~previous:(Some (Credential.Key { key = "k"; metadata = None }))

let refresh_cases () =
  let case tag identity current transport now =
    let env = setup ~transport ~now ~listen:[] ~poll:[] in
    (match Identity.refresh env identity current with
     | Ok v -> line [ tag; "ok"; value_canon v ]
     | Error (Identity.Refresh_rejected m) -> line [ tag; "rejected"; esc m ]
     | Error (Identity.Refresh_failed m) -> line [ tag; "failed"; esc m ]);
    show_req_log tag;
    line [ tag ^ ".nowcalls"; istr !Oauth_exec.now_calls ]
  in
  let current = oauth_value ~metadata:(std_meta []) () in
  case "refr.not_owns" (oidc ())
    (oauth_value ~metadata:(std_meta ~issuer:"https://other.example" []) ()) [] [];
  case "refr.key" (oidc ()) (Credential.Key { key = "k"; metadata = None }) [] [];
  case "refr.empty_refresh" (oidc ())
    (oauth_value ~refresh:"" ~metadata:(std_meta []) ()) [] [];
  case "refr.discover_fail" (oidc ()) current [ resp 404 "x"; resp 404 "x"; resp 404 "x" ] [];
  case "refr.basic" (oidc ~client_secret:"s&c=r et" ()) current
    [ resp 200 (meta_body ()); resp 200 "{\"access_token\":\"na\",\"expires_in\":60}" ]
    [ 1000000 ];
  case "refr.post" (oidc ~client_secret:"pw" ()) current
    [ resp 200 (meta_body ~methods:[ "client_secret_post" ] ());
      resp 200 "{\"access_token\":\"na\",\"refresh_token\":\"nr\"}" ]
    [ 1000000 ];
  case "refr.none" (oidc ()) current
    [ resp 200 (meta_body ());
      resp 200 "{\"access_token\":\"na\"}" ]
    [ 1000000 ];
  case "refr.undeclared" (oidc ~client_secret:"pw" ()) current
    [ resp 200 (meta_body ~methods:[] ()); resp 200 "{\"access_token\":\"na\"}" ]
    [ 1000000 ];
  case "refr.none_only" (oidc ~client_secret:"pw" ()) current
    [ resp 200 (meta_body ~methods:[ "none" ] ());
      resp 200 "{\"access_token\":\"na\"}" ]
    [ 1000000 ];
  case "refr.pk_only" (oidc ~client_secret:"pw" ()) current
    [ resp 200 (meta_body ~methods:[ "private_key_jwt" ] ());
      resp 200 "{\"access_token\":\"na\"}" ]
    [ 1000000 ];
  case "refr.empty_secret" (oidc ~client_secret:"" ()) current
    [ resp 200 (meta_body ()); resp 200 "{\"access_token\":\"na\"}" ]
    [ 1000000 ];
  case "refr.invalid_grant" (oidc ()) current
    [ resp 200 (meta_body ());
      resp 400 "{\"error\":\"invalid_grant\",\"error_description\":\"grant dead\"}" ]
    [];
  case "refr.invalid_client" (oidc ()) current
    [ resp 200 (meta_body ()); resp 400 "{\"error\":\"invalid_client\"}" ] [];
  case "refr.html_error" (oidc ()) current
    [ resp 200 (meta_body ()); resp 400 "<html>bad</html>" ] [];
  case "refr.temp" (oidc ()) current
    [ resp 200 (meta_body ());
      resp 500 "{\"error\":\"temporarily_unavailable\",\"error_description\":\"later\"}" ]
    [];
  case "refr.transport_err" (oidc ()) current
    [ resp 200 (meta_body ()); err_resp "socket closed" ] [];
  case "refr.decode_fail" (oidc ()) current
    [ resp 200 (meta_body ()); resp 200 "{\"refresh_token\":\"x\"}" ] [];
  case "refr.id_missing" (oidc ~token:Identity.Id ())
    (oauth_value
       ~metadata:(std_meta [ ("idToken", Json.String (jwt "{\"exp\":500}")) ])
       ())
    [ resp 200 (meta_body ()); resp 200 "{\"access_token\":\"na\",\"expires_in\":60}" ]
    [ 1000000 ];
  case "refr.id_reused" (oidc ~token:Identity.Id ())
    (oauth_value
       ~metadata:(std_meta [ ("idToken", Json.String (jwt "{\"exp\":2000000}")) ])
       ())
    [ resp 200 (meta_body ()); resp 200 "{\"access_token\":\"na\",\"expires_in\":60}" ]
    [ 1000000 ];
  case "refr.id_new" (oidc ~token:Identity.Id ()) current
    [ resp 200 (meta_body ());
      resp 200
        (Printf.sprintf "{\"access_token\":\"na\",\"id_token\":\"%s\"}"
           (jwt "{\"exp\":2000000}")) ]
    [ 1000000 ];
  case "refr.scope" (oidc ~scope:"openid profile" ())
    (oauth_value ~refresh:"r&+=/ x" ~metadata:(std_meta []) ())
    [ resp 200 (meta_body ()); resp 200 "{\"access_token\":\"na\"}" ]
    [ 1000000 ]

(* --- authorize flows --- *)

let show_outcome tag = function
  | None -> line [ tag; "none" ]
  | Some (Oauth_exec.Settled (label, value)) ->
      line [ tag; "settled"; opt_canon esc label; value_canon value ]
  | Some (Oauth_exec.Failed message) -> line [ tag; "failed"; esc message ]

let authorize_setup_cases () =
  let case tag identity transport listen =
    let env = setup ~transport ~now:[ 1000000 ] ~listen ~poll:[] in
    (match Identity.authorize env ~id:"acme" ~identity with
     | Error e -> line [ tag; "error"; esc e ]
     | Ok auth ->
         line [ tag; "ok"; esc auth.Oauth_exec.url; esc auth.Oauth_exec.instructions;
                bstr auth.Oauth_exec.paste ];
         auth.Oauth_exec.cancel ());
    show_logs tag
  in
  case "authz.discover_fail" (oidc ()) [ resp 404 "x"; resp 404 "x"; resp 404 "x" ] [];
  case "authz.loopback_bad" (oidc ~redirect_uri:"https://127.0.0.1:8080/cb" ())
    [ resp 200 (meta_body ()) ] [];
  case "authz.in_use" (oidc ~callback_port:8080 ()) [ resp 200 (meta_body ()) ]
    [ `In_use ];
  case "authz.listen_other" (oidc ()) [ resp 200 (meta_body ()) ]
    [ `Other "permission denied" ];
  case "authz.port_mismatch" (oidc ~redirect_uri:"http://127.0.0.1:8080/cb" ())
    [ resp 200 (meta_body ()) ] [ `Bound 9999 ];
  case "authz.ok_ephemeral" (oidc ()) [ resp 200 (meta_body ()) ] [ `Bound 49152 ];
  case "authz.ok_redirect" (oidc ~redirect_uri:"http://localhost:8080/cb" ())
    [ resp 200 (meta_body ()) ] [ `Bound 8080 ];
  case "authz.google"
    (oidc ~issuer:"https://accounts.google.com" ())
    [ resp 200
        (meta_body ~issuer:"https://accounts.google.com"
           ~auth_ep:"https://accounts.google.com/o/oauth2/auth"
           ~token_ep:"https://oauth2.googleapis.com/token" ()) ]
    [ `Bound 49152 ];
  case "authz.endpoint_query" (oidc ())
    [ resp 200 (meta_body ~auth_ep:"https://idp.example/authorize?prompt=consent" ()) ]
    [ `Bound 49152 ];
  case "authz.scope" (oidc ~scope:"openid email" ()) [ resp 200 (meta_body ()) ]
    [ `Bound 49152 ]

let flow_case tag identity transport listen poll submits polls =
  let env = setup ~transport ~now:[ 1000000 ] ~listen ~poll in
  match Identity.authorize env ~id:"acme" ~identity with
  | Error e ->
      line [ tag; "authorize_error"; esc e ];
      show_logs tag
  | Ok auth ->
      line [ tag; "url"; esc auth.Oauth_exec.url ];
      List.iteri
        (fun i text ->
          match auth.Oauth_exec.submit with
          | Some submit -> (
              match submit text with
              | Ok () -> line [ tag ^ ".submit" ^ istr i; "ok" ]
              | Error e -> line [ tag ^ ".submit" ^ istr i; "error"; esc e ])
          | None -> line [ tag ^ ".submit" ^ istr i; "nosubmit" ])
        submits;
      for i = 0 to polls - 1 do
        show_outcome (tag ^ ".poll" ^ istr i) (auth.Oauth_exec.poll ())
      done;
      show_logs tag

let flow_cases () =
  let tok_resp = resp 200 "{\"access_token\":\"na\",\"expires_in\":60}" in
  flow_case "flow.happy" (oidc ())
    [ resp 200 (meta_body ()); tok_resp ] [ `Bound 49152 ]
    [ Some "/callback?state=test-state&code=code1" ] [] 1;
  flow_case "flow.double_poll" (oidc ())
    [ resp 200 (meta_body ()); tok_resp;
      resp 200 "{\"access_token\":\"nb\",\"expires_in\":60}" ]
    [ `Bound 49152 ] [ Some "/callback?state=test-state&code=code1" ] [] 2;
  flow_case "flow.mixed" (oidc ())
    [ resp 200 (meta_body ()); tok_resp ] [ `Bound 49152 ]
    [ Some "/other?state=test-state&code=x"; Some "/callback";
      Some "/callback?state=nope&code=x";
      Some "/callback?state=test-state&code=code2" ]
    [] 1;
  flow_case "flow.denied" (oidc ())
    [ resp 200 (meta_body ()) ] [ `Bound 49152 ]
    [ Some
        "/callback?state=test-state&error=access_denied&error_description=User%20said%20no" ]
    [] 2;
  flow_case "flow.server_error" (oidc ())
    [ resp 200 (meta_body ()) ] [ `Bound 49152 ]
    [ Some "/callback?state=test-state&error=server_error" ] [] 1;
  flow_case "flow.empty_desc" (oidc ())
    [ resp 200 (meta_body ()) ] [ `Bound 49152 ]
    [ Some "/callback?state=test-state&error_description=" ] [] 1;
  flow_case "flow.code_empty" (oidc ())
    [ resp 200 (meta_body ()) ] [ `Bound 49152 ]
    [ Some "/callback?state=test-state&code=" ] [] 1;
  flow_case "flow.state_only" (oidc ())
    [ resp 200 (meta_body ()) ] [ `Bound 49152 ]
    [ Some "/callback?state=test-state" ] [] 1;
  flow_case "flow.two_codes" (oidc ())
    [ resp 200 (meta_body ()); tok_resp ] [ `Bound 49152 ]
    [ Some "/callback?state=test-state&code=first";
      Some "/callback?state=test-state&code=second" ]
    [] 1;
  flow_case "flow.iss_mismatch" (oidc ())
    [ resp 200 (meta_body ()); tok_resp ] [ `Bound 49152 ]
    [ Some "/callback?state=test-state&code=c&iss=https%3A%2F%2Fevil.example" ]
    [] 1;
  flow_case "flow.iss_slash" (oidc ())
    [ resp 200 (meta_body ()); tok_resp ] [ `Bound 49152 ]
    [ Some "/callback?state=test-state&code=c&iss=https%3A%2F%2Fidp.example%2F" ]
    [] 1;
  flow_case "flow.iss_case" (oidc ~issuer:"https://IDP.example" ())
    [ resp 200 (meta_body ()); tok_resp ] [ `Bound 49152 ]
    [ Some "/callback?state=test-state&code=c&iss=https%3A%2F%2FIDP.example" ]
    [] 1;
  flow_case "flow.exchange_err" (oidc ())
    [ resp 200 (meta_body ()); err_resp "reset by peer" ] [ `Bound 49152 ]
    [ Some "/callback?state=test-state&code=c" ] [] 1;
  flow_case "flow.exchange_400" (oidc ())
    [ resp 200 (meta_body ());
      resp 400 "{\"error\":\"invalid_grant\",\"error_description\":\"code dead\"}" ]
    [ `Bound 49152 ] [ Some "/callback?state=test-state&code=c" ] [] 1;
  flow_case "flow.exchange_bad_tokens" (oidc ())
    [ resp 200 (meta_body ()); resp 200 "{}" ] [ `Bound 49152 ]
    [ Some "/callback?state=test-state&code=c" ] [] 1;
  flow_case "flow.submit_code" (oidc ())
    [ resp 200 (meta_body ()); tok_resp ] [ `Bound 49152 ] []
    [ "http://127.0.0.1:49152/callback?state=test-state&code=pasted1" ] 1;
  flow_case "flow.submit_bad" (oidc ())
    [ resp 200 (meta_body ()) ] [ `Bound 49152 ] []
    [ "not a url"; "http://x/cb?state=no&code=c";
      "http://x/cb#state=test-state&code=c" ]
    1;
  flow_case "flow.submit_error" (oidc ())
    [ resp 200 (meta_body ()) ] [ `Bound 49152 ] []
    [ "http://x/cb?state=test-state&error=access_denied&error_description=Denied%20here" ]
    1;
  flow_case "flow.submit_empty_desc" (oidc ())
    [ resp 200 (meta_body ()) ] [ `Bound 49152 ] []
    [ "http://x/cb?state=test-state&error=access_denied&error_description=" ] 1;
  flow_case "flow.submit_after_code" (oidc ())
    [ resp 200 (meta_body ()); tok_resp ] [ `Bound 49152 ]
    [ Some "/callback?state=test-state&code=first" ]
    [ "http://x/cb?state=test-state&code=second" ] 2;
  flow_case "flow.id_token" (oidc ~token:Identity.Id ())
    [ resp 200 (meta_body ());
      resp 200
        (Printf.sprintf "{\"access_token\":\"na\",\"id_token\":\"%s\",\"expires_in\":60}"
           (jwt "{\"exp\":2000000}")) ]
    [ `Bound 49152 ] [ Some "/callback?state=test-state&code=c" ] [] 1;
  let env =
    setup ~transport:[ resp 200 (meta_body ()); tok_resp ] ~now:[ 1000000 ]
      ~listen:[ `Bound 49152 ]
      ~poll:[ Some "/callback?state=test-state&code=c" ]
  in
  (match Identity.authorize env ~id:"acme" ~identity:(oidc ()) with
   | Error e -> line [ "flow.cancel"; "authorize_error"; esc e ]
   | Ok auth ->
       auth.Oauth_exec.cancel ();
       line [ "flow.cancel.closes_after_cancel"; istr !Oauth_exec.close_count ];
       show_outcome "flow.cancel.poll" (auth.Oauth_exec.poll ()));
  show_logs "flow.cancel"

(* --- command output parsing --- *)

let iso_cases () =
  let case tag text =
    line [ tag; opt_canon istr (Identity.parse_iso8601_ms text) ]
  in
  case "iso.z" "2024-01-02T03:04:05Z";
  case "iso.space" "2024-01-02 03:04:05";
  case "iso.xsep" "2024-01-02X03:04:05Z";
  case "iso.lower" "2024-01-02t03:04:05z";
  case "iso.frac5" "2024-01-02T03:04:05.5Z";
  case "iso.frac4" "2024-01-02T03:04:05.1234Z";
  case "iso.frac9" "2024-01-02T03:04:05.123456789Z";
  case "iso.frac_empty" "2024-01-02T03:04:05.Z";
  case "iso.offset" "2024-01-02T03:04:05+05:30";
  case "iso.offset_neg" "2024-01-02T03:04:05-0500";
  case "iso.offset_h" "2024-01-02T03:04:05+05";
  case "iso.offset_530" "2024-01-02T03:04:05+5:30";
  case "iso.offset_053" "2024-01-02T03:04:05+05:3";
  case "iso.frac_offset" "2024-01-02T03:04:05.123+05:30";
  case "iso.month13" "2024-13-01T00:00:00Z";
  case "iso.month0" "2024-00-10T00:00:00Z";
  case "iso.day0" "2024-01-00T00:00:00Z";
  case "iso.pre_epoch" "1969-12-31T23:59:59Z";
  case "iso.year1" "0001-01-01T00:00:00Z";
  case "iso.hexyear" "0x24-01-02T03:04:05Z";
  case "iso.negyear" "-001-01-01T00:00:00Z";
  case "iso.sec60" "2024-01-02T03:04:60Z";
  case "iso.year9999" "9999-12-31T23:59:59Z";
  case "iso.short" "2024-01-02";
  case "iso.slashes" "2024/01/02T03:04:05Z";
  case "iso.zjunk" "2024-01-02T03:04:05Zjunk";
  case "iso.short_offset" "2024-01-02T03:04:05+5";
  case "iso.leap" "2024-02-29T12:00:00Z";
  case "iso.nonleap" "2023-02-29T12:00:00Z"

let output_cases () =
  let case tag stdout =
    match Identity.parse_output stdout with
    | None -> line [ tag; "none" ]
    | Some o ->
        line
          [ tag; esc o.token; opt_canon istr o.expires; bstr o.bad_expiry ]
  in
  case "outp.bare" "tok123\n";
  case "outp.spaced" "  spaced tok \n";
  case "outp.empty" "";
  case "outp.ws_only" "  \n\t ";
  case "outp.array_bare" "[1,2]";
  case "outp.multiline" "tok\nwith\nnewlines";
  case "outp.json" "{\"token\":\"jt\",\"expires_at\":2000000000}";
  case "outp.json_noexp" "{\"token\":\"jt\"}";
  case "outp.json_iso" "{\"token\":\"jt\",\"expires_at\":\"2030-01-01T00:00:00Z\"}";
  case "outp.json_badstr" "{\"token\":\"jt\",\"expires_at\":\"junk\"}";
  case "outp.json_null" "{\"token\":\"jt\",\"expires_at\":null}";
  case "outp.json_bool" "{\"token\":\"jt\",\"expires_at\":true}";
  case "outp.json_inf" "{\"token\":\"jt\",\"expires_at\":1e999}";
  case "outp.json_neg" "{\"token\":\"jt\",\"expires_at\":-5}";
  case "outp.json_frac" "{\"token\":\"jt\",\"expires_at\":0.0009}";
  case "outp.json_empty_token" "{\"token\":\"\"}";
  case "outp.json_num_token" "{\"token\":5}";
  case "outp.json_trim" "  {\"token\":\"jt\"}  ";
  case "outp.bad_json" "{bad";
  case "outp.json_array" "[{\"token\":\"jt\"}]"

let run_cases () =
  let case tag timeout_ms argv show_stdout =
    match Identity.run_command ~timeout_ms argv with
    | Error () -> line [ tag; "error" ]
    | Ok (code, stdout, truncated) ->
        if show_stdout then
          line [ tag; istr code; bstr truncated; esc stdout ]
        else line [ tag; istr code; bstr truncated ]
  in
  case "runcmd.empty" 1000 [] true;
  case "runcmd.echo" 5000 [ "/bin/echo"; "tok123" ] true;
  case "runcmd.exit3" 5000 [ "/bin/sh"; "-c"; "exit 3" ] true;
  case "runcmd.missing" 5000 [ "/nonexistent/idcmd" ] true;
  case "runcmd.cat_stdin" 5000 [ "/bin/sh"; "-c"; "cat" ] true;
  case "runcmd.big" 10000
    [ "/bin/sh"; "-c"; "head -c 1100000 /dev/zero | tr '\\000' 'a'" ] false;
  case "runcmd.timeout" 300 [ "/bin/sh"; "-c"; "sleep 5" ] true;
  case "runcmd.signal" 5000 [ "/bin/sh"; "-c"; "kill -9 $$" ] true

(* --- service --- *)

type svc_fixture = {
  env : Oauth_exec.env;
  service : Identity.service;
  rows : (string * Credential.value option) list ref;
  save_log : string list ref;
}

let make_service ~identities ~rows ~save_queue ~transport ~now =
  let env = setup ~transport ~now ~listen:[] ~poll:[] in
  let rows_ref = ref rows in
  let save_log = ref [] in
  let save_queue_ref = ref save_queue in
  let credentials integration_id =
    match List.assoc_opt integration_id !rows_ref with
    | Some value -> value
    | None -> None
  in
  let save ~integration_id value =
    save_log := !save_log @ [ integration_id ^ "=" ^ value_canon value ];
    match !save_queue_ref with
    | Error message :: rest ->
        save_queue_ref := rest;
        Error message
    | Ok () :: rest ->
        save_queue_ref := rest;
        rows_ref :=
          (integration_id, Some value) :: List.remove_assoc integration_id !rows_ref;
        Ok ()
    | [] ->
        rows_ref :=
          (integration_id, Some value) :: List.remove_assoc integration_id !rows_ref;
        Ok ()
  in
  let service = Identity.create_service env ~identities ~credentials ~save in
  { env; service; rows = rows_ref; save_log }

let show_svc_logs tag fixture =
  show_req_log tag;
  line [ tag ^ ".nowcalls"; istr !Oauth_exec.now_calls ];
  List.iteri
    (fun i entry -> line [ tag ^ ".save" ^ istr i; esc entry ])
    !(fixture.save_log);
  List.iter
    (fun (integration_id, value) ->
      line
        [ tag ^ ".row." ^ esc integration_id;
          (match value with None -> "none" | Some v -> value_canon v) ])
    !(fixture.rows)

let oidc_service_cases () =
  let idp = oidc () in
  let idp_id = oidc ~token:Identity.Id () in
  let now = 1000000 in
  let case tag identity rows save_queue transport now_queue =
    let fixture =
      make_service ~identities:[ ("acme", Identity.Oidc identity) ] ~rows
        ~save_queue ~transport ~now:now_queue
    in
    show_token_result tag (fixture.service.token "acme");
    show_svc_logs tag fixture
  in
  case "svc.happy" idp
    [ ("identity:acme", Some (oauth_value ~expires:(now + 10000000) ~metadata:(std_meta []) ())) ]
    [] [] [ now ];
  case "svc.no_cred" idp [] [] [] [ now ];
  case "svc.key_cred" idp
    [ ("identity:acme", Some (Credential.Key { key = "k"; metadata = None })) ]
    [] [] [ now ];
  case "svc.wrong_provider" idp
    [ ("identity:acme",
       Some (oauth_value ~metadata:(std_meta ~issuer:"https://other.example" []) ())) ]
    [] [] [ now ];
  case "svc.rejected" idp
    [ ("identity:acme",
       Some
         (oauth_value ~expires:1
            ~metadata:(std_meta [ ("rejected", Json.Bool true) ])
            ())) ]
    [] [] [ now ];
  case "svc.refresh_ok" idp
    [ ("identity:acme", Some (oauth_value ~expires:(now + 1000) ~metadata:(std_meta []) ())) ]
    [ Ok () ]
    [ resp 200 (meta_body ()); resp 200 "{\"access_token\":\"na\",\"expires_in\":60}" ]
    [ now; now ];
  case "svc.refresh_rejected" idp
    [ ("identity:acme", Some (oauth_value ~expires:(now + 1000) ~metadata:(std_meta []) ())) ]
    [ Ok () ]
    [ resp 200 (meta_body ());
      resp 400 "{\"error\":\"invalid_grant\",\"error_description\":\"dead\"}" ]
    [ now ];
  case "svc.refresh_failed" idp
    [ ("identity:acme", Some (oauth_value ~expires:(now + 1000) ~metadata:(std_meta []) ())) ]
    []
    [ resp 200 (meta_body ()); resp 500 "<html>x</html>" ]
    [ now ];
  case "svc.save_renewed_fails" idp
    [ ("identity:acme", Some (oauth_value ~expires:(now + 1000) ~metadata:(std_meta []) ())) ]
    [ Error "disk full" ]
    [ resp 200 (meta_body ()); resp 200 "{\"access_token\":\"na\",\"expires_in\":60}" ]
    [ now; now ];
  case "svc.save_invalid_fails" idp
    [ ("identity:acme", Some (oauth_value ~expires:(now + 1000) ~metadata:(std_meta []) ())) ]
    [ Error "readonly" ]
    [ resp 200 (meta_body ()); resp 400 "{\"error\":\"invalid_grant\"}" ]
    [ now ];
  case "svc.id_happy" idp_id
    [ ("identity:acme",
       Some
         (oauth_value ~expires:(now + 10000000)
            ~metadata:
              (std_meta [ ("idToken", Json.String (jwt "{\"exp\":2000000}")) ])
            ())) ]
    [] [] [ now; now ];
  case "svc.id_due_refresh" idp_id
    [ ("identity:acme",
       Some
         (oauth_value ~expires:(now + 10000000)
            ~metadata:
              (std_meta [ ("idToken", Json.String (jwt "{\"exp\":1010}")) ])
            ())) ]
    [ Ok () ]
    [ resp 200 (meta_body ());
      resp 200
        (Printf.sprintf "{\"access_token\":\"na\",\"id_token\":\"%s\",\"expires_in\":60}"
           (jwt "{\"exp\":2000000}")) ]
    [ now; now; now ];
  case "svc.id_expired_refresh_rejected" idp_id
    [ ("identity:acme",
       Some
         (oauth_value ~expires:0
            ~metadata:
              (std_meta [ ("idToken", Json.String (jwt "{\"exp\":500}")) ])
            ())) ]
    [ Ok () ]
    [ resp 200 (meta_body ()); resp 200 "{\"access_token\":\"na\",\"expires_in\":60}" ]
    [ now; now ];
  case "svc.id_missing" idp_id
    [ ("identity:acme", Some (oauth_value ~expires:(now + 10000000) ~metadata:(std_meta []) ())) ]
    [] [] [ now; now ];
  case "svc.id_empty" idp_id
    [ ("identity:acme",
       Some
         (oauth_value ~expires:(now + 10000000)
            ~metadata:(std_meta [ ("idToken", Json.String "") ])
            ())) ]
    [ Ok () ]
    [ resp 200 (meta_body ());
      resp 200
        (Printf.sprintf "{\"access_token\":\"na\",\"id_token\":\"%s\",\"expires_in\":60}"
           (jwt "{\"exp\":2000000}")) ]
    [ now; now; now ];
  case "svc.expires_zero" idp
    [ ("identity:acme", Some (oauth_value ~expires:0 ~metadata:(std_meta []) ())) ]
    [] [] [ now ];
  case "svc.due_boundary" idp
    [ ("identity:acme", Some (oauth_value ~expires:(now + 30000) ~metadata:(std_meta []) ())) ]
    [ Ok () ]
    [ resp 200 (meta_body ()); resp 200 "{\"access_token\":\"na\",\"expires_in\":60}" ]
    [ now; now ];
  case "svc.not_due_boundary" idp
    [ ("identity:acme", Some (oauth_value ~expires:(now + 30001) ~metadata:(std_meta []) ())) ]
    [] [] [ now ];
  let fixture =
    make_service ~identities:[ ("acme", Identity.Oidc idp) ] ~rows:[] ~save_queue:[]
      ~transport:[] ~now:[ now ]
  in
  line [ "svc.get_known"; info_canon (fixture.service.get "acme") ];
  line [ "svc.get_unknown"; info_canon (fixture.service.get "nope") ];
  show_token_result "svc.not_found" (fixture.service.token "nope")

let cmd_runs () =
  let path = "cmdruns.txt" in
  if Sys.file_exists path then begin
    let ic = open_in path in
    let count = ref 0 in
    (try
       while true do
         ignore (input_line ic);
         incr count
       done
     with End_of_file -> ());
    close_in ic;
    !count
  end else 0

let reset_cmd_runs () =
  if Sys.file_exists "cmdruns.txt" then Sys.remove "cmdruns.txt"

let command_service_cases () =
  let now = 1000000 in
  let case tag argv now_queue calls =
    reset_cmd_runs ();
    let fixture =
      make_service
        ~identities:[ ("cmd", Identity.Command { command_name = "Cmd"; argv }) ]
        ~rows:[] ~save_queue:[] ~transport:[] ~now:now_queue
    in
    for i = 0 to calls - 1 do
      show_token_result (tag ^ ".call" ^ istr i) (fixture.service.token "cmd")
    done;
    line [ tag ^ ".runs"; istr (cmd_runs ()) ];
    line [ tag ^ ".nowcalls"; istr !Oauth_exec.now_calls ]
  in
  case "cmdsvc.empty" [] [ now ] 1;
  case "cmdsvc.echo" [ "/bin/echo"; "tok123" ] [ now; now ] 1;
  case "cmdsvc.exit3" [ "/bin/sh"; "-c"; "exit 3" ] [ now ] 1;
  case "cmdsvc.missing" [ "/nonexistent/idcmd" ] [ now ] 1;
  case "cmdsvc.big"
    [ "/bin/sh"; "-c"; "head -c 1100000 /dev/zero | tr '\\000' 'a'" ] [ now ] 1;
  case "cmdsvc.notoken" [ "/bin/sh"; "-c"; "true" ] [ now ] 1;
  case "cmdsvc.json"
    [ "/bin/sh"; "-c"; "printf '{\"token\":\"jtok\",\"expires_at\":2000000000}'" ]
    [ now; now ] 1;
  case "cmdsvc.bad_expiry"
    [ "/bin/sh"; "-c"; "printf '{\"token\":\"btok\",\"expires_at\":\"junk\"}'" ]
    [ now ] 1;
  case "cmdsvc.past_expiry"
    [ "/bin/sh"; "-c"; "printf '{\"token\":\"ptok\",\"expires_at\":1000}'" ]
    [ now; now ] 1;
  case "cmdsvc.iso_expiry"
    [ "/bin/sh"; "-c";
      "printf '{\"token\":\"itok\",\"expires_at\":\"2030-01-01T00:00:00Z\"}'" ]
    [ now; now ] 1;
  case "cmdsvc.spaced" [ "/bin/sh"; "-c"; "printf '  spaced tok \\n'" ]
    [ now; now ] 1;
  case "cmdsvc.cache"
    [ "/bin/sh"; "-c"; "echo x >> cmdruns.txt; echo cachedtok" ]
    [ now; now; now ] 2;
  case "cmdsvc.cache_expiry"
    [ "/bin/sh"; "-c";
      "echo x >> cmdruns.txt; printf '{\"token\":\"ctok\",\"expires_at\":1020}'" ]
    [ now; now; now ] 2;
  case "cmdsvc.cache_ttl"
    [ "/bin/sh"; "-c"; "echo x >> cmdruns.txt; echo ttltok" ]
    [ now; now; now + 269999; now + 270000 ] 3;
  reset_cmd_runs ();
  let fixture =
    make_service
      ~identities:
        [ ("c1", Identity.Command { command_name = "C1"; argv = [ "/bin/sh"; "-c"; "echo x >> cmdruns.txt; echo shared" ] });
          ("c2", Identity.Command { command_name = "C2"; argv = [ "/bin/sh"; "-c"; "echo x >> cmdruns.txt; echo shared" ] }) ]
      ~rows:[] ~save_queue:[] ~transport:[] ~now:[ now; now; now; now ]
  in
  show_token_result "cmdsvc.two.c1" (fixture.service.token "c1");
  show_token_result "cmdsvc.two.c2" (fixture.service.token "c2");
  line [ "cmdsvc.two.runs"; istr (cmd_runs ()) ];
  line [ "cmdsvc.two.nowcalls"; istr !Oauth_exec.now_calls ];
  case "cmdsvc.timeout" [ "/bin/sh"; "-c"; "sleep 61" ] [ now ] 1

let header_service_cases () =
  let now = 1000000 in
  reset_cmd_runs ();
  let fixture =
    make_service
      ~identities:
        [ ("acme", Identity.Oidc (oidc ()));
          ("cmd",
           Identity.Command
             { command_name = "Cmd";
               argv = [ "/bin/sh"; "-c"; "echo x >> cmdruns.txt; echo cmdtok" ] });
          ("bad",
           Identity.Command
             { command_name = "Bad"; argv = [ "/bin/sh"; "-c"; "exit 3" ] }) ]
      ~rows:
        [ ("identity:acme",
           Some (oauth_value ~expires:(now + 10000000) ~metadata:(std_meta []) ())) ]
      ~save_queue:[] ~transport:[]
      ~now:[ now; now; now; now; now; now; now; now ]
  in
  let show tag headers =
    (match fixture.service.headers headers with
     | Ok None -> line [ tag; "none" ]
     | Ok (Some hs) ->
         line
           [ tag; "ok";
             String.concat ";" (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) hs) ]
     | Error e ->
         line [ tag; "error"; error_canon e ];
         line [ tag ^ ".msg"; esc (Identity.error_message e) ]);
    line [ tag ^ ".runs"; istr (cmd_runs ()) ];
    line [ tag ^ ".nowcalls"; istr !Oauth_exec.now_calls ]
  in
  show "hdr.none" None;
  show "hdr.plain" (Some [ ("A", "plain") ]);
  show "hdr.fill"
    (Some [ ("A", "Bearer {identity:acme}"); ("B", "{identity:cmd} {identity:cmd}") ]);
  show "hdr.unknown" (Some [ ("A", "{identity:nope}") ]);
  show "hdr.cmd_error" (Some [ ("A", "{identity:bad}") ]);
  show "hdr.first_error" (Some [ ("A", "{identity:bad}"); ("B", "{identity:nope}") ]);
  show "hdr.empty_list" (Some [])

let () =
  const_cases ();
  info_cases ();
  header_cases ();
  claims_cases ();
  loopback_cases ();
  discover_cases ();
  token_cases ();
  refresh_cases ();
  authorize_setup_cases ();
  flow_cases ();
  iso_cases ();
  output_cases ();
  run_cases ();
  oidc_service_cases ();
  command_service_cases ();
  header_service_cases ();
  flush stdout
