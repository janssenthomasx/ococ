(* Stub of lib/connect.ml: only the surfaces connect_exec uses.
   Bodies are verbatim from the original. *)

type integration = {
  id : string;
  name : string;
  metadata_source : string option;
  methods : Auth_login.method_ list;
  connections : Auth_models.connection list;
  experimental_status : Auth_models.status option;
}

let to_auth_login item : Auth_login.integration =
  {
    id = item.id;
    name = item.name;
    metadata_source = item.metadata_source;
    methods = item.methods;
    connections = item.connections;
    experimental_status = item.experimental_status;
  }

let listed_under = [ ("claude-agent", "anthropic") ]

let credential_connections item =
  List.filter_map
    (function
      | Auth_models.Credential_connection _ as connection -> Some connection
      | Auth_models.Env_connection _ -> None)
    item.connections

let members item list =
  item
  :: List.filter
       (fun other -> List.assoc_opt other.id listed_under = Some item.id)
       list

let connect_methods item = Auth_login.connect_methods (to_auth_login item)

type choice = { integration : integration; method_ : Auth_login.method_ }

let choices members =
  members
  |> List.concat_map (fun item ->
         List.map
           (fun method_ -> { integration = item; method_ })
           (connect_methods item))
  |> List.stable_sort (fun a b ->
         compare
           (match a.method_ with Auth_login.Key_method _ -> 1 | _ -> 0)
           (match b.method_ with Auth_login.Key_method _ -> 1 | _ -> 0))

let method_value = function
  | Auth_login.Key_method _ -> "key"
  | Auth_login.OAuth_method { id; _ }
  | Auth_login.Command_method { id; _ }
  | Auth_login.External_method { id; _ } ->
      id
  | Auth_login.Env_method _ -> "env"

type account = {
  member_id : string;
  credential_id : string;
  label : string;
  identity : string option;
  status : Auth_models.status option;
  active : bool;
}

let accounts members =
  List.concat_map
    (fun member ->
      credential_connections member
      |> List.mapi (fun index connection ->
             match connection with
             | Auth_models.Credential_connection
                 { id; label; status; identity; _ } ->
                 {
                   member_id = member.id;
                   credential_id = id;
                   label;
                   identity;
                   status;
                   active = index = 0;
                 }
             | Auth_models.Env_connection _ -> assert false))
    members

let disconnected_toast ~integration_name ~identity =
  match identity with
  | Some identity -> Printf.sprintf "Signed out of %s everywhere" identity
  | None -> Printf.sprintf "Disconnected %s" integration_name

let waiting_authorization = "Waiting for authorization\xe2\x80\xa6"
let authorization_expired = "Authorization expired"
let authentication_expired = "Authentication expired"
let waiting_command = "Waiting for command to finish\xe2\x80\xa6"
let copied_to_clipboard = "Copied to clipboard"

let could_not_open_browser =
  "Could not open the browser. Copy the URL and continue manually."

type attempt = {
  attempt_id : string;
  url : string;
  instructions : string;
  notice : string option;
  mode : [ `Auto | `Code ];
  paste : bool;
  expires_ms : int;
}

let connected_toast ~integration_name ~before_ids ~updated =
  let added =
    match updated with
    | None -> None
    | Some item ->
        List.find_opt
          (function
            | Auth_models.Credential_connection { id; _ } ->
                not (List.mem id before_ids)
            | Auth_models.Env_connection _ -> false)
          (credential_connections item)
  in
  let who =
    match added with
    | Some (Auth_models.Credential_connection { label; _ })
      when not
             (String.length label >= String.length integration_name
             && String.sub label 0 (String.length integration_name)
                = integration_name) ->
        " as " ^ label
    | _ -> ""
  in
  Printf.sprintf "Connected %s%s" integration_name who
