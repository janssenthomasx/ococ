open Ocaml_opencode_lib

(* Identity wiring: config identities decode, provider/MCP identity
   references into the service, /connect sign-in registration.
   Mirrors core/src/config/plugin/identity.ts, identity.ts
   configured/providers, mcp/index.ts register/credentialsOf,
   integration.ts offered. No network. *)

let check name condition =
  if not condition then failwith ("identity_wire: " ^ name)

let parse text =
  match Config.parse_text text with
  | Ok (config, _) -> config
  | Error error -> failwith error.Json.message

let doc1 =
  parse
    {|{
      "identities": {
        "acme": {"type":"oidc","name":"Acme SSO","issuer":"https://idp.example.com","client_id":"client-1"},
        "cmd": {"type":"command","name":"Cmd","command":["/bin/true"]},
        "bad": {"type":"oidc","name":"Bad"}
      },
      "providers": {
        "gw": {"name":"Gateway","identity":"acme"},
        "local": {"identity":"cmd"},
        "plain": {"name":"Plain"}
      }
    }|}

let doc2 =
  parse
    {|{
      "identities": {
        "acme": {"type":"oidc","name":"Acme Two","issuer":"https://idp2.example.com","client_id":"client-2"}
      },
      "providers": {"gw": {"identity":"cmd"}}
    }|}

let () =
  (* configured: invalid dropped, later document replaces same ID *)
  let configured = Identity_wire.configured [ doc1; doc2 ] in
  check "configured ids"
    (List.map fst configured = [ "cmd"; "acme" ]
    || List.map fst configured = [ "acme"; "cmd" ]);
  (match List.assoc_opt "acme" configured with
   | Some (Identity.Oidc identity) ->
       check "later wins" (identity.name = "Acme Two")
   | _ -> check "acme oidc" false);
  check "bad dropped" (List.assoc_opt "bad" configured = None);
  (* merge keeps per-id overlay, not whole-object replace *)
  let merged = Config.merge [ doc1; doc2 ] in
  check "merge identities"
    (match merged.Config.identities with
     | Some entries -> List.length entries = 3
     | None -> false);
  (* providers: later wins, name carried *)
  let providers = Identity_wire.providers [ doc1 ] in
  check "providers"
    (List.assoc_opt "gw" providers = Some ("acme", Some "Gateway")
    && List.assoc_opt "plain" providers = None);
  check "providers later wins"
    (List.assoc_opt "gw" (Identity_wire.providers [ doc1; doc2 ])
    = Some ("cmd", None));
  (* /connect registration *)
  let integration id name =
    Connect.integration ~id ~name
      ~methods:
        [
          Auth_login.Key_method { label = None; form = None };
          Auth_login.Env_method { names = [ "GW_KEY" ] };
        ]
      ~connections:[] ()
  in
  let list =
    Identity_wire.register_connect ~entries:[ doc1 ] ~required:true
      ~credentials:(fun _ -> None)
      [ integration "gw" "gw"; integration "local" "local"; integration "plain" "Plain" ]
  in
  let gw = List.find (fun (i : Connect.integration) -> i.id = "gw") list in
  check "gw name from config" (gw.name = "Gateway");
  check "gw only sign-in"
    (match gw.methods with
     | [ Auth_login.OAuth_method { id; label; _ } ] ->
         id = "identity:acme" && label = "Sign in with Acme SSO"
     | _ -> false);
  check "gw required status"
    (match gw.experimental_status with
     | Some status -> status.Auth_models.message = "Sign in with Acme SSO"
     | None -> false);
  let local =
    List.find (fun (i : Connect.integration) -> i.id = "local") list
  in
  check "command identity no methods" (local.methods = []);
  let plain =
    List.find (fun (i : Connect.integration) -> i.id = "plain") list
  in
  check "plain untouched" (List.length plain.methods = 2);
  (* signed in: connection listed, no required status *)
  let saved =
    Credential.OAuth
      {
        method_id = "oidc";
        access = "access-1";
        refresh = "refresh-1";
        expires = 0;
        metadata =
          Some
            [
              ("issuer", Json.String "https://idp.example.com");
              ("client_id", Json.String "client-1");
            ];
      }
  in
  let list =
    Identity_wire.register_connect ~entries:[ doc1 ] ~required:true
      ~credentials:(fun id ->
        if id = "identity:acme" then Some saved else None)
      [ integration "gw" "gw" ]
  in
  let gw = List.hd list in
  check "signed in no required" (gw.experimental_status = None);
  check "shared connection"
    (match gw.connections with
     | [ Auth_models.Credential_connection { label; identity; status; _ } ] ->
         label = "Acme SSO" && identity = Some "Acme SSO" && status = None
     | _ -> false);
  (* MCP registration *)
  let remote identity oauth : Mcp.server_config =
    Mcp.Remote
      {
        url = "https://mcp.example.com/mcp";
        headers = None;
        oauth;
        identity;
        disabled = None;
        codemode = None;
        timeout = None;
        protocol = None;
        pool = None;
      }
  in
  (match
     Identity_wire.mcp_registration ~entries:[ doc1 ] ~name:"srv"
       (remote (Some "acme") Mcp.Oauth_default)
   with
   | Some registration ->
       check "mcp identity method"
         (Auth_login.method_id registration.method_ = "identity:acme"
         && registration.identity = Some "acme"
         && String.length registration.integration_id = 20)
   | None -> check "mcp identity registers" false);
  check "mcp command identity no registration"
    (Identity_wire.mcp_registration ~entries:[ doc1 ] ~name:"srv"
       (remote (Some "cmd") Mcp.Oauth_default)
    = None);
  check "mcp unknown identity no registration"
    (Identity_wire.mcp_registration ~entries:[ doc1 ] ~name:"srv"
       (remote (Some "nope") Mcp.Oauth_default)
    = None);
  check "mcp plain oauth"
    (match
       Identity_wire.mcp_registration ~entries:[ doc1 ] ~name:"srv"
         (remote None Mcp.Oauth_default)
     with
     | Some registration -> registration.identity = None
     | None -> false);
  check "mcp oauth disabled"
    (Identity_wire.mcp_registration ~entries:[ doc1 ] ~name:"srv"
       (remote None Mcp.Oauth_disabled)
    = None);
  check "mcp credentials under identity"
    (Identity_wire.mcp_credentials_integration ~name:"srv"
       (remote (Some "acme") Mcp.Oauth_default)
    = Some "identity:acme");
  print_endline "test_identity_wire ok"
