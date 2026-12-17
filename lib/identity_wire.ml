(* Identity wiring, mirroring opencode (read as plain text only):
   - core/src/config/plugin/identity.ts: a provider naming an
     identity offers only "Sign in with <identity>" (oidc) or no
     methods (command); the identity has no entry of its own; the
     provider's configured name wins; identity_status flag makes a
     signed-out provider report needs_auth.
   - core/src/identity.ts configured/providers/requestHeaders.
   - core/src/mcp/index.ts register/credentialsOf: a remote server
     naming an oidc identity registers the shared sign-in under
     its mcp_ integration; a command/unknown identity registers
     nothing; credentials live under the identity's integration.
   - core/src/integration.ts offered: identity integrations offer
     only the shared sign-in; shared connections are listed with
     the identity name and its status.
   Config.identities stays raw JSON (Config cannot depend on
   Identity: Identity -> Mcp_remote -> Mcp -> Config); decoding
   to Identity.info happens here, invalid entries dropped like
   the schema decode. *)

(* Identity.configured over decoded config entries, lowest to
   highest priority; later document replaces same ID. *)
let configured (entries : Config.t list) =
  List.fold_left
    (fun acc entry ->
      List.fold_left
        (fun acc (id, raw) ->
          match Identity.info_of_json raw with
          | Some info -> (id, info) :: List.remove_assoc id acc
          | None -> acc)
        acc
        (Option.value entry.Config.identities ~default:[]))
    [] entries
  |> List.rev

(* Identity.providers: provider id -> (identity id, config name);
   later documents win. *)
let providers (entries : Config.t list) =
  List.fold_left
    (fun acc entry ->
      List.fold_left
        (fun acc (id, (provider : Config.provider)) ->
          match provider.identity with
          | Some identity ->
              (id, (identity, provider.name)) :: List.remove_assoc id acc
          | None -> acc)
        acc
        (Option.value entry.Config.providers ~default:[]))
    [] entries
  |> List.rev

(* The token service fed from config entries. credentials: latest
   saved credential for an integration id; save persists renewals. *)
let service env ~entries ~credentials ~save =
  Identity.create_service env ~identities:(configured entries) ~credentials
    ~save

(* What a request to a provider naming identity sends: headers
   with {identity:<id>} filled, plus bearer token unless a header
   already carries that identity. *)
let provider_headers (service : Identity.service) ~identity ~headers =
  match service.token identity with
  | Error _ as error -> error
  | Ok token -> (
      match service.headers headers with
      | Error _ as error -> error
      | Ok filled ->
          Ok
            (Identity.request_headers ~identity ~token
               ~headers:(Option.value headers ~default:[])
               ~filled:(Option.value filled ~default:[])))

(* --- /connect sign-in registration (config/plugin/identity.ts
   + integration.ts offered/shared connections) --- *)


(* Shared sign-in groups an integration offers (integration.ts
   sharedSignIns): a provider naming an oidc identity lists that
   identity's credentials first, with its status. *)
let shared_groups ~entries ~provider_id : Auth_models.shared_group list =
  let identities = configured entries in
  match List.assoc_opt provider_id (providers entries) with
  | Some (identity_id, _) -> (
      match List.assoc_opt identity_id identities with
      | Some (Identity.Oidc identity) ->
          [
            {
              Auth_models.identity_name = identity.name;
              shared_integration_id = Identity.integration_id identity_id;
              status_of =
                (fun credential ->
                  Option.map
                    (fun (_status, message) ->
                      { Auth_models.message; url = None })
                    (Identity.sign_in_status identity credential));
            };
          ]
      | _ -> [])
  | None -> []

let sign_in_method ~id (identity : Identity.oidc) : Auth_login.method_ =
  Auth_login.OAuth_method
    { id = "identity:" ^ id; label = "Sign in with " ^ identity.name; form = None }

(* Register identity sign-ins onto the integration list.
   credentials: latest saved credential for an integration id.
   required: identity_status flag. Providers whose identity is
   not defined are left untouched (plugin skips them); command
   identities offer no methods; oidc offers only the sign-in,
   first. A saved identity credential shows as a connection
   labelled by Identity.sign_in_label with its status; signed
   out + required shows experimental needs_auth status. *)
let register_connect ~entries ~required ~credentials
    ?(credential_entries = fun _ -> []) integrations =
  let identities = configured entries in
  let refs = providers entries in
  List.map
    (fun (item : Connect.integration) ->
      match List.assoc_opt item.id refs with
      | None -> item
      | Some (identity_id, provider_name) -> (
          match List.assoc_opt identity_id identities with
          | None -> item
          | Some (Identity.Command _) ->
              { item with methods = [] }
          | Some (Identity.Oidc identity) ->
              let saved = credentials (Identity.integration_id identity_id) in
              let shared_entries =
                credential_entries (Identity.integration_id identity_id)
              in
              let connections =
                if shared_entries <> [] then
                  (* resolveConnections: shared credentials first,
                     reversed from store order, real ids. *)
                  List.rev_map
                    (fun (entry : Credential.entry) ->
                      Auth_models.Credential_connection
                        {
                          id = entry.id;
                          label =
                            Identity.sign_in_label identity entry.value;
                          method_name =
                            Credential.method_name entry.value;
                          status =
                            Option.map
                              (fun (_status, message) ->
                                { Auth_models.message; url = None })
                              (Identity.sign_in_status identity entry.value);
                          identity = Some identity.name;
                        })
                    shared_entries
                  @ item.connections
                else
                  match saved with
                  | Some credential ->
                      Auth_models.Credential_connection
                        {
                          id = Identity.integration_id identity_id;
                          label = Identity.sign_in_label identity credential;
                          method_name = "oauth";
                          status =
                            Option.map
                              (fun (_status, message) ->
                                { Auth_models.message; url = None })
                              (Identity.sign_in_status identity credential);
                          identity = Some identity.name;
                        }
                      :: item.connections
                  | None -> item.connections
              in
              {
                item with
                name = Option.value provider_name ~default:item.name;
                methods = [ sign_in_method ~id:identity_id identity ];
                connections;
                experimental_status =
                  (if required && saved = None then
                     Some
                       {
                         Auth_models.message =
                           "Sign in with " ^ identity.name;
                         url = None;
                       }
                   else item.experimental_status);
              }))
    integrations

(* --- MCP identity registration (mcp/index.ts) --- *)

(* Where a server's credentials live. *)
let mcp_credentials_integration ~name (server : Mcp.server_config) =
  match server with
  | Mcp.Remote remote -> (
      match remote.identity with
      | Some identity -> Some (Identity.integration_id identity)
      | None -> Mcp_wiring.server_integration_id name server)
  | Mcp.Local _ -> None

type mcp_registration = {
  integration_id : string;
  method_ : Auth_login.method_;
  identity : string option;
}

(* register(): identity server registers only for oidc (shared
   sign-in); command/unknown identity registers nothing; plain
   remote registers its own OAuth unless oauth disabled. *)
let mcp_registration ~entries ~name (server : Mcp.server_config) =
  match server with
  | Mcp.Local _ -> None
  | Mcp.Remote remote -> (
      let integration_id =
        Mcp_wiring.integration_id ~name ~url:remote.url
      in
      match remote.identity with
      | Some identity_id -> (
          match List.assoc_opt identity_id (configured entries) with
          | Some (Identity.Oidc identity) ->
              Some
                {
                  integration_id;
                  method_ = sign_in_method ~id:identity_id identity;
                  identity = Some identity_id;
                }
          | _ -> None)
      | None ->
          if remote.oauth = Mcp.Oauth_disabled then None
          else
            Some
              {
                integration_id;
                method_ =
                  Auth_login.OAuth_method
                    { id = integration_id; label = name; form = None };
                identity = None;
              })
