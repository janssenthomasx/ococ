(* auth list / models command logic, mirroring opencode:
   packages/cli/src/commands/handlers/auth/list.ts,
   packages/cli/src/commands/handlers/models.ts,
   packages/schema/src/connection.ts and the connection projection in
   packages/core/src/integration.ts. The CLI client/server wiring joins
   with the service segment; this module is the pure output logic. *)

type status = { message : string; url : string option }
(* Connection.Status: status is always the literal "needs_auth". *)

type connection =
  | Credential_connection of {
      id : string;
      label : string;
      method_name : string; (* "key" | "oauth" | "external" *)
      status : status option;
      identity : string option;
    }
  | Env_connection of { name : string; status : status option }

type integration = {
  id : string;
  name : string;
  connections : connection list;
}

type format = Default | Json

let format_of_string = function
  | "default" -> Ok Default
  | "json" -> Ok Json
  | other -> Error ("Invalid format: " ^ other)

(* resolveConnections: shared sign-in credentials first, then own
   credentials, each group reversed from store order, then present
   environment variables in method order. Shared sign-ins join with
   the integration segment; own credentials and env are here. *)
type shared_group = {
  identity_name : string;
  shared_integration_id : string;
  status_of : Credential.value -> status option;
}

let connections ~store ~integration_id ~env_names ~getenv
    ?(shared = []) () =
  let shared_connections =
    List.concat_map
      (fun group ->
        Credential.list store group.shared_integration_id
        |> List.rev
        |> List.map (fun (entry : Credential.entry) ->
               Credential_connection
                 {
                   id = entry.id;
                   label = entry.label;
                   method_name = Credential.method_name entry.value;
                   status = group.status_of entry.value;
                   identity = Some group.identity_name;
                 }))
      shared
  in
  let credentials =
    Credential.list store integration_id
    |> List.rev
    |> List.map (fun (entry : Credential.entry) ->
           Credential_connection
             {
               id = entry.id;
               label = entry.label;
               method_name = Credential.method_name entry.value;
               status = None;
               identity = None;
             })
  in
  let env =
    env_names
    |> List.filter (fun name ->
           match getenv name with Some value -> value <> "" | None -> false)
    |> List.map (fun name -> Env_connection { name; status = None })
  in
  shared_connections @ credentials @ env

let integration_of_store ~store ~id ~name ~env_names ~getenv ?shared () =
  {
    id;
    name;
    connections =
      connections ~store ~integration_id:id ~env_names ~getenv ?shared ();
  }

let status_to_json status =
  Json.Object
    ([ ("status", Json.String "needs_auth"); ("message", Json.String status.message) ]
    @
    match status.url with
    | None -> []
    | Some url -> [ ("url", Json.String url) ])

let connection_to_json = function
  | Credential_connection { id; label; method_name; status; identity } ->
      Json.Object
        ([
           ("type", Json.String "credential");
           ("id", Json.String id);
           ("label", Json.String label);
           ("method", Json.String method_name);
         ]
        @ (match status with
           | None -> []
           | Some status -> [ ("status", status_to_json status) ])
        @
        match identity with
        | None -> []
        | Some identity ->
            [
              ( "experimental",
                Json.Object [ ("identity", Json.String identity) ] );
            ])
  | Env_connection { name; status } ->
      Json.Object
        ([ ("type", Json.String "env"); ("name", Json.String name) ]
        @
        match status with
        | None -> []
        | Some status -> [ ("status", status_to_json status) ])

let pad_end width text =
  let len = String.length text in
  if len >= width then text else text ^ String.make (width - len) ' '

(* auth list: only integrations with connections are listed. Default
   format pads the integration name to max length + 2 and the source
   to 28, then "stored" or "environment"; empty output is exactly
   "No authenticated integrations". JSON is the pretty-printed
   [{id, name, connections}] array. Both end with a newline. *)
let auth_list_output ~format integrations =
  let integrations =
    List.filter (fun integration -> integration.connections <> []) integrations
  in
  match format with
  | Json ->
      Json.to_string_pretty
        (Json.Array
           (List.map
              (fun integration ->
                Json.Object
                  [
                    ("id", Json.String integration.id);
                    ("name", Json.String integration.name);
                    ( "connections",
                      Json.Array
                        (List.map connection_to_json integration.connections) );
                  ])
              integrations))
      ^ "\n"
  | Default -> (
      let rows =
        List.concat_map
          (fun integration ->
            List.map
              (fun connection ->
                let source, kind =
                  match connection with
                  | Credential_connection { label; _ } -> (label, "stored")
                  | Env_connection { name; _ } -> (name, "environment")
                in
                (integration.name, source, kind))
              integration.connections)
          integrations
      in
      match rows with
      | [] -> "No authenticated integrations\n"
      | _ ->
          let width =
            List.fold_left
              (fun acc (name, _, _) -> max acc (String.length name))
              0 rows
            + 2
          in
          String.concat "\n"
            (List.map
               (fun (name, source, kind) ->
                 pad_end width name ^ pad_end 28 source ^ kind)
               rows)
          ^ "\n")

(* models: one "providerID/modelID" per line, sorted, trailing
   newline; no models means no output at all. The original sorts with
   localeCompare (root locale). *)
type model = { provider_id : string; id : string }

let models_output models =
  let lines =
    models
    |> List.map (fun model -> model.provider_id ^ "/" ^ model.id)
    |> List.sort Fuzzy.locale_compare
  in
  match lines with [] -> "" | _ -> String.concat "\n" lines ^ "\n"
