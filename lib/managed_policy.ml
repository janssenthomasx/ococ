(* Managed policy statements from config entries, mirroring
   packages/core/src/managed-policy.ts statements()/decision() and
   config/plugin/policy.ts: provider.use / integration.use /
   websearch.use / mcp.use / skill.use deny removes the entry;
   tool.use / experimental.tool.auto / experimental.permission.save
   are evaluated in Permission.decide. Statements keep config entry
   order (earliest-loaded first) and the earliest match wins. *)

let statements_of_json ?message policies =
  let message =
    Option.value message ~default:"Blocked by configuration policy"
  in
  List.filter_map
    (fun policy ->
      match
        ( Option.bind (Json.find "action" policy) Json.as_string,
          Option.bind (Json.find "resource" policy) Json.as_string,
          Option.bind (Json.find "effect" policy) Json.as_string )
      with
      | Some action, Some resource, Some effect
        when effect = "allow" || effect = "deny" ->
          Some
            {
              Permission.m_action = action;
              m_resource = resource;
              m_effect = effect;
              m_message =
                Option.value
                  (Option.bind (Json.find "message" policy) Json.as_string)
                  ~default:message;
            }
      | _ -> None)
    policies

(* Same normalization as Server_seed.policies, without depending on
   it (server_seed depends on mcp_wiring, which filters by policy). *)
let statements_of_entries entries =
  List.concat_map
    (fun entry ->
      match entry with
      | Config_load.Directory _ -> []
      | Config_load.Integration { organization; info; _ } ->
          List.rev
            (statements_of_json
               ~message:
                 (Permission.policy_blocked_message
                    (match organization with
                     | Some _ as org -> org
                     | None -> Some ""))
               (Option.value info.Config.policies ~default:[]))
      | Config_load.Wellknown { info; _ } ->
          List.rev
            (statements_of_json
               (Option.value info.Config.policies ~default:[]))
      | Config_load.Document { info; _ } ->
          (* Earliest-loaded document wins; within a document the
             last statement wins (managed-policy.ts findLast over
             reversed entries), so reverse each document here and
             take the first match. *)
          List.rev
            (statements_of_json
               (Option.value info.Config.policies ~default:[])))
    entries

let decision statements action resource =
  Permission.managed_decision statements action resource

let denied statements action resource =
  decision statements action resource = "deny"

(* integration.use resource: <integration>#<account> when a
   connection with a known account backs it, else the bare ID. *)
let integration_resource integration_id account =
  match account with
  | Some account -> integration_id ^ "#" ^ account
  | None -> integration_id

let account_of_value (value : Credential.value) =
  let metadata =
    match value with
    | Credential.Key { metadata; _ } -> metadata
    | Credential.OAuth { metadata; _ } -> metadata
    | Credential.External { metadata; _ } -> metadata
  in
  match metadata with
  | None -> None
  | Some fields -> (
      let field name =
        match List.assoc_opt name fields with
        | Some (Json.String value) when value <> "" -> Some value
        | _ -> None
      in
      match field "orgID" with Some _ as found -> found | None -> field "accountID")

let integration_denied statements credentials integration_id =
  let account =
    match Credential.active_entry credentials integration_id with
    | Some entry -> account_of_value entry.Credential.value
    | None -> None
  in
  denied statements "integration.use"
    (integration_resource integration_id account)

(* plugin/module.ts matches(): a deny also matches the spec as
   written; an allow with a wildcard never matches a scheme target
   (git/URL) unless the resource is a bare *. Earliest match wins. *)
let plugin_denied statements ~target ~spec =
  let matches statement =
    if statement.Permission.m_effect = "deny" then
      Permission.wildcard_match target statement.m_resource
      || Permission.wildcard_match spec statement.m_resource
    else if
      statement.m_resource <> "*"
      && (String.contains statement.m_resource '*'
         || String.contains statement.m_resource '?')
      && Filename.is_relative target
      && String.contains target ':'
    then false
    else Permission.wildcard_match target statement.m_resource
  in
  match
    List.find_opt
      (fun statement ->
        statement.Permission.m_action = "plugin.use" && matches statement)
      statements
  with
  | Some statement -> statement.m_effect = "deny"
  | None -> false
