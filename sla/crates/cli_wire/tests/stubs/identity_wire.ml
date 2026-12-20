(* Copied wiring logic from lib/identity_wire.ml. *)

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

let service env ~entries ~credentials ~save =
  Identity.create_service env ~identities:(configured entries) ~credentials
    ~save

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

let sign_in_method ~id (identity : Identity.oidc) : Auth_login.method_ =
  Auth_login.OAuth_method
    { id = "identity:" ^ id; label = "Sign in with " ^ identity.name; form = None }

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
          | Some (Identity.Command _) -> { item with methods = [] }
          | Some (Identity.Oidc identity) ->
              let saved = credentials (Identity.integration_id identity_id) in
              let shared_entries =
                credential_entries (Identity.integration_id identity_id)
              in
              let connections =
                if shared_entries <> [] then
                  List.rev_map
                    (fun (entry : Credential.entry) ->
                      Auth_models.Credential_connection
                        {
                          id = entry.id;
                          label = Identity.sign_in_label identity entry.value;
                          method_name = Credential.method_name entry.value;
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
