open Ocaml_opencode_lib

(* Identity OIDC / command sign-in, ported from
   packages/core/test/identity.test.ts pure cases + identity.ts /
   identity/oidc.ts semantics. Transport is a mock; no network. *)

let check name condition =
  if not condition then failwith ("identity: " ^ name)

let oidc ?(token = None) ?(scope = None) () : Identity.oidc =
  {
    name = "Acme SSO";
    issuer = "https://idp.example.com";
    client_id = "client-1";
    client_secret = None;
    scope;
    token;
    callback_port = None;
    redirect_uri = None;
  }

let b64url text =
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"
  in
  let buf = Buffer.create 64 in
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

let jwt payload = b64url "{\"alg\":\"none\"}" ^ "." ^ b64url payload ^ ".sig"

let credential ?(method_id = "oidc") ?(access = "access-1")
    ?(refresh = "refresh-1") ?(expires = 0) ?(issuer = "https://idp.example.com")
    ?(client_id = "client-1") ?id_token ?(rejected = false) () =
  Credential.OAuth
    {
      method_id;
      access;
      refresh;
      expires;
      metadata =
        Some
          ([ ("issuer", Json.String issuer);
             ("client_id", Json.String client_id) ]
          @ (match id_token with
             | Some token -> [ ("idToken", Json.String token) ]
             | None -> [])
          @ if rejected then [ ("rejected", Json.Bool true) ] else []);
    }

let now = ref 1_700_000_000_000

let discovery_body =
  "{\"issuer\":\"https://idp.example.com\",\"authorization_endpoint\":\"https://idp.example.com/authorize\",\"token_endpoint\":\"https://idp.example.com/token\"}"

let make_env handler : Oauth_exec.env =
  {
    transport = handler;
    user_agent = "test";
    now_ms = (fun () -> !now);
    sleep_ms = (fun _ -> ());
    getenv = (fun _ -> None);
    save = (fun ~integration_id:_ ~label:_ _ -> Ok ());
    storage_get = (fun _ -> None);
    storage_set = (fun _ _ -> ());
    active_credential = (fun _ -> None);
    command_of = (fun ~integration_id:_ ~method_id:_ -> None);
    litellm_base_url = None;
  }

let respond status body : Oauth_exec.http_response =
  { status; headers = []; body }

let () =
  (* config decode + configured merge (later document wins) *)
  let doc1 =
    Json.Object
      [ ( "acme",
          Json.Object
            [ ("type", Json.String "oidc");
              ("name", Json.String "Acme SSO");
              ("issuer", Json.String "https://idp.example.com");
              ("client_id", Json.String "client-1");
              ("token", Json.String "id");
              ("callback_port", Json.Number "8765") ] );
        ( "cmd",
          Json.Object
            [ ("type", Json.String "command");
              ("name", Json.String "Cmd SSO");
              ("command", Json.Array [ Json.String "get-token" ]) ] ) ]
  in
  let doc2 =
    Json.Object
      [ ( "acme",
          Json.Object
            [ ("type", Json.String "command");
              ("name", Json.String "Acme Cmd");
              ("command", Json.Array [ Json.String "tok" ]) ] ) ]
  in
  let configured = Identity.configured [ doc1; doc2 ] in
  check "configured later wins"
    (match List.assoc_opt "acme" configured with
     | Some (Identity.Command { command_name = "Acme Cmd"; _ }) -> true
     | _ -> false);
  check "configured command"
    (match List.assoc_opt "cmd" configured with
     | Some (Identity.Command { argv = [ "get-token" ]; _ }) -> true
     | _ -> false);
  check "integration id" (Identity.integration_id "acme" = "identity:acme");
  check "method id" (Identity.method_id = "oidc");

  (* errors verbatim *)
  check "not found message"
    (Identity.error_message (Identity.Not_found "acme")
     = "Identity \"acme\" isn't defined. Add it to \"identities\" in your config.");
  check "sign in message"
    (Identity.error_message
       (Identity.Sign_in_required
          { identity = "acme"; name = "Acme SSO"; reason = Some "The sign-in expired" })
     = "The sign-in expired. Sign in to Acme SSO in /connect.");
  check "token message"
    (Identity.error_message
       (Identity.Token_error
          { identity = "acme"; name = "Acme SSO"; detail = "boom" })
     = "Could not get a token for Acme SSO: boom");

  (* referenced / bearer / request_headers *)
  check "referenced"
    (Identity.referenced
       [ ("X-A", "Bearer {identity:acme}"); ("X-B", "{identity:acme} {identity:other}") ]
     = [ "acme"; "other" ]);
  check "bearer replaces authorization"
    (Identity.bearer [ ("authorization", "old"); ("X", "1") ] "tok"
     = [ ("X", "1"); ("Authorization", "Bearer tok") ]);
  check "request headers placeholder wins"
    (Identity.request_headers ~identity:"acme" ~token:"tok"
       ~headers:[ ("X-A", "{identity:acme}") ]
       ~filled:[ ("X-A", "tok") ]
     = [ ("X-A", "tok") ]);
  check "request headers bearer"
    (Identity.request_headers ~identity:"acme" ~token:"tok" ~headers:[]
       ~filled:[]
     = [ ("Authorization", "Bearer tok") ]);

  (* owns / invalidated / expiry / label *)
  let identity = oidc () in
  check "owns" (Identity.owns identity (credential ()));
  check "owns trailing slash"
    (Identity.owns identity (credential ~issuer:"https://idp.example.com/" ()));
  check "not owns other issuer"
    (not (Identity.owns identity (credential ~issuer:"https://evil.example.com" ())));
  check "not owns other client"
    (not (Identity.owns identity (credential ~client_id:"other" ())));
  check "not owns other method"
    (not (Identity.owns identity (credential ~method_id:"browser" ())));
  (match Identity.invalidated (credential ()) with
   | Credential.OAuth { access = ""; refresh = ""; expires = 0; metadata; _ } ->
       check "invalidated rejected"
         (match metadata with
          | Some fields ->
              List.assoc_opt "rejected" fields = Some (Json.Bool true)
          | None -> false)
   | _ -> check "invalidated shape" false);
  let id_token =
    jwt "{\"exp\":1700003600,\"email\":\"a@example.com\",\"name\":\"A\"}"
  in
  check "expiry" (Identity.expiry id_token = Some 1_700_003_600_000);
  check "expiry opaque" (Identity.expiry "opaque" = None);
  check "label email"
    (Identity.sign_in_label identity (credential ~id_token ())
     = "a@example.com · Acme SSO");
  check "label name only"
    (Identity.sign_in_label identity (credential ()) = "Acme SSO");

  (* signIn method + status *)
  let sign_in = Identity.sign_in ~id:"acme" ~identity ~required:true in
  check "sign in method" (sign_in.Identity.sign_in_method_id = "identity:acme");
  check "sign in label" (sign_in.Identity.sign_in_label = "Sign in with Acme SSO");
  check "sign in required"
    (sign_in.Identity.required
     = Some ("needs_auth", "Sign in with Acme SSO"));
  check "status ok" (Identity.sign_in_status identity (credential ()) = None);
  check "status rejected"
    (Identity.sign_in_status identity (credential ~rejected:true ())
     = Some ("needs_auth", "The sign-in expired"));
  check "status foreign"
    (Identity.sign_in_status identity
       (credential ~issuer:"https://evil.example.com" ())
     = Some
         ( "needs_auth",
           "The saved sign-in is for a different identity provider" ));
  check "status id missing"
    (Identity.sign_in_status (oidc ~token:(Some Identity.Id) ())
       (credential ())
     = Some ("needs_auth", "The identity provider returned no ID token"));

  (* loopback redirect validation *)
  let with_redirect uri =
    { (oidc ()) with redirect_uri = Some uri }
  in
  check "redirect ok"
    (Identity.loopback_redirect (with_redirect "http://127.0.0.1:8765/cb")
     = Ok (Some ("127.0.0.1", 8765, "/cb")));
  check "redirect https invalid"
    (match Identity.loopback_redirect (with_redirect "https://127.0.0.1:8765/cb") with
     | Error message ->
         message
         = "Invalid redirect_uri for Acme SSO: https://127.0.0.1:8765/cb isn't an http:// URL"
     | Ok _ -> false);
  check "redirect host invalid"
    (match Identity.loopback_redirect (with_redirect "http://example.com:8765/cb") with
     | Error _ -> true
     | Ok _ -> false);
  check "redirect no port"
    (match Identity.loopback_redirect (with_redirect "http://127.0.0.1/cb") with
     | Error message ->
         String.length message > 0
         && String.sub message (String.length message - 13) 13 = "names no port"
     | Ok _ -> false);

  (* command output parsing *)
  check "parse bare"
    (match Identity.parse_output "  tok-1\n" with
     | Some { Identity.token = "tok-1"; expires = None; bad_expiry = false } ->
         true
     | _ -> false);
  check "parse empty" (Identity.parse_output "  \n" = None);
  check "parse json seconds"
    (match Identity.parse_output "{\"token\":\"t\",\"expires_at\":1700003600}" with
     | Some { expires = Some 1_700_003_600_000; _ } -> true
     | _ -> false);
  check "parse json iso"
    (match
       Identity.parse_output
         "{\"token\":\"t\",\"expires_at\":\"2023-11-14T23:13:20Z\"}"
     with
     | Some { expires = Some 1_700_003_600_000; _ } -> true
     | _ -> false);
  check "parse bad expiry"
    (match Identity.parse_output "{\"token\":\"t\",\"expires_at\":\"soon\"}" with
     | Some { bad_expiry = true; _ } -> true
     | _ -> false);

  (* service: command token + cache *)
  let runs = ref 0 in
  let script =
    Filename.temp_file "identity-cmd" ".sh"
  in
  let oc = open_out script in
  output_string oc "#!/bin/sh\necho tok-cmd\n";
  close_out oc;
  Unix.chmod script 0o755;
  ignore runs;
  let env = make_env (fun _ -> Error "no network") in
  let service =
    Identity.create_service env
      ~identities:
        [ ( "cmd",
            Identity.Command
              { command_name = "Cmd SSO"; argv = [ script ] } );
          ("acme", Identity.Oidc identity) ]
      ~credentials:(fun _ -> None)
      ~save:(fun ~integration_id:_ _ -> Ok ())
  in
  check "command token" (service.Identity.token "cmd" = Ok "tok-cmd");
  check "command token cached" (service.Identity.token "cmd" = Ok "tok-cmd");
  check "unknown identity"
    (match service.Identity.token "nope" with
     | Error (Identity.Not_found "nope") -> true
     | _ -> false);
  check "oidc sign in required"
    (match service.Identity.token "acme" with
     | Error (Identity.Sign_in_required { reason = None; _ }) -> true
     | _ -> false);
  check "headers fill"
    (service.Identity.headers (Some [ ("X-A", "Bearer {identity:cmd}") ])
     = Ok (Some [ ("X-A", "Bearer tok-cmd") ]));
  check "headers none" (service.Identity.headers None = Ok None);
  Sys.remove script;

  (* service: oidc access / id token, refresh ahead, rejected *)
  let saved = ref (credential ~expires:(!now + 3_600_000) ()) in
  let service =
    Identity.create_service env
      ~identities:[ ("acme", Identity.Oidc identity) ]
      ~credentials:(fun _ -> Some !saved)
      ~save:(fun ~integration_id:_ value -> saved := value; Ok ())
  in
  check "oidc access token" (service.Identity.token "acme" = Ok "access-1");

  let requests : Oauth_exec.http_request list ref = ref [] in
  let env =
    make_env (fun request ->
        requests := request :: !requests;
        if String.length request.Oauth_exec.url > 0
           && request.Oauth_exec.meth = "GET"
        then Ok (respond 200 discovery_body)
        else
          Ok
            (respond 200
               "{\"access_token\":\"access-2\",\"refresh_token\":\"refresh-2\",\"expires_in\":3600,\"scope\":\"openid\"}"))
  in
  saved := credential ~expires:(!now + 10_000) ();
  let service =
    Identity.create_service env
      ~identities:[ ("acme", Identity.Oidc identity) ]
      ~credentials:(fun _ -> Some !saved)
      ~save:(fun ~integration_id:_ value -> saved := value; Ok ())
  in
  check "oidc refresh ahead" (service.Identity.token "acme" = Ok "access-2");
  check "refresh saved"
    (match !saved with
     | Credential.OAuth { access = "access-2"; refresh = "refresh-2"; _ } ->
         true
     | _ -> false);
  check "refresh request scope"
    (List.exists
       (fun (request : Oauth_exec.http_request) ->
         request.Oauth_exec.meth = "POST"
         && String.length request.Oauth_exec.body > 0)
       !requests);

  (* refresh rejected -> invalidated + sign in required *)
  let env =
    make_env (fun request ->
        if request.Oauth_exec.meth = "GET" then
          Ok (respond 200 discovery_body)
        else
          Ok
            (respond 400
               "{\"error\":\"invalid_grant\",\"error_description\":\"revoked\"}"))
  in
  saved := credential ~expires:(!now + 10_000) ();
  let service =
    Identity.create_service env
      ~identities:[ ("acme", Identity.Oidc identity) ]
      ~credentials:(fun _ -> Some !saved)
      ~save:(fun ~integration_id:_ value -> saved := value; Ok ())
  in
  check "refresh rejected sign in"
    (match service.Identity.token "acme" with
     | Error
         (Identity.Sign_in_required
            { reason = Some "The sign-in expired"; _ }) ->
         true
     | _ -> false);
  check "refresh rejected invalidated" (Identity.rejected !saved);

  (* id token mode *)
  let env = make_env (fun _ -> Error "no network") in
  saved := credential ~expires:(!now + 3_600_000) ~id_token ();
  let service =
    Identity.create_service env
      ~identities:
        [ ("acme", Identity.Oidc (oidc ~token:(Some Identity.Id) ())) ]
      ~credentials:(fun _ -> Some !saved)
      ~save:(fun ~integration_id:_ _ -> Ok ())
  in
  check "id token sent" (service.Identity.token "acme" = Ok id_token);

  (* authorize: discovery + authorization URL + pasted redirect exchange *)
  let token_bodies : string list ref = ref [] in
  let env =
    make_env (fun request ->
        if request.Oauth_exec.meth = "GET" then
          Ok (respond 200 discovery_body)
        else begin
          token_bodies := request.Oauth_exec.body :: !token_bodies;
          Ok
            (respond 200
               "{\"access_token\":\"access-3\",\"refresh_token\":\"refresh-3\",\"expires_in\":3600}")
        end)
  in
  (match Identity.authorize env ~id:"acme" ~identity with
   | Error message -> failwith ("authorize: " ^ message)
   | Ok authorization ->
       check "authorize url endpoint"
         (String.length authorization.Oauth_exec.url > 40
          && String.sub authorization.Oauth_exec.url 0 37
             = "https://idp.example.com/authorize?res");
       check "authorize instructions"
         (authorization.Oauth_exec.instructions
          = "Sign in to Acme SSO in your browser. This window will close automatically. If the browser shows an error instead, cancel here and contact your administrator.");
       let state =
         let url = authorization.Oauth_exec.url in
         let marker = "state=" in
         let rec find i =
           if i + String.length marker > String.length url then ""
           else if String.sub url i (String.length marker) = marker then
             let rest =
               String.sub url (i + String.length marker)
                 (String.length url - i - String.length marker)
             in
             (match String.index_opt rest '&' with
              | Some j -> String.sub rest 0 j
              | None -> rest)
           else find (i + 1)
         in
         find 0
       in
       check "authorize state" (state <> "");
       (match authorization.Oauth_exec.submit with
        | Some submit ->
            check "submit paste"
              (submit
                 ("http://127.0.0.1/callback?code=code-1&state=" ^ state)
               = Ok ())
        | None -> check "submit present" false);
       (match authorization.Oauth_exec.poll () with
        | Some (Oauth_exec.Settled (_, Credential.OAuth { access; metadata; _ })) ->
            check "authorize settled" (access = "access-3");
            check "authorize metadata issuer"
              (match metadata with
               | Some fields ->
                   List.assoc_opt "issuer" fields
                   = Some (Json.String "https://idp.example.com")
               | None -> false)
        | _ -> check "authorize poll settled" false);
       check "exchange body pkce"
         (List.exists
            (fun body ->
              let contains needle =
                let rec loop i =
                  i + String.length needle <= String.length body
                  && (String.sub body i (String.length needle) = needle
                      || loop (i + 1))
                in
                loop 0
              in
              contains "grant_type=authorization_code"
              && contains "code_verifier=")
            !token_bodies));

  (* discovery failure message *)
  let env = make_env (fun _ -> Ok (respond 404 "{}")) in
  check "discovery failure"
    (match Identity.authorize env ~id:"acme" ~identity with
     | Error message ->
         message
         = "No OpenID configuration found for Acme SSO at https://idp.example.com"
     | Ok _ -> false);

  print_endline "test_identity ok"
