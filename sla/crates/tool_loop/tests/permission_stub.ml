(* Mirror stub for lib/permission.ml: the request/decision
   surface lib/tool_loop.ml uses, with a simplified rule
   evaluator (exact/"*" action and resource matching,
   last matching rule wins per resource; Deny beats Ask
   beats Allow across resources; saved approvals append
   as Allow rules after the policy; managed deny/ask and
   unattended settlement follow the real decide shape).
   The real wildcard/managed semantics are the permission
   crate's own differential. See sla/GAPS.md G341. *)

type effect = Allow | Deny | Ask

type rule = { action : string; resource : string; effect : effect }

type ruleset = rule list

type policy = Rules of ruleset

let empty = Rules []

type reply = Once | Always | Reject

type source = { message_id : string; id : string }

type request = {
  id : string;
  session_id : string;
  action : string;
  resources : string list;
  save : string list option;
  source : source option;
  message : string option;
  required : bool;
  metadata : (string * string) list;
  metadata_json : (string * Message.json) list option;
  tool_name : string option;
  tool_input : Message.json option;
  scope : string option;
  files : Message.json option;
}

type publish_target = {
  provider : string;
  destination : string;
  visibility : string;
  title : string;
}

let publish_authorizer : (publish_target -> (unit, string) result) option ref =
  ref None

type leaf_request = {
  action : string;
  resources : string list;
  save : string list option;
  metadata : (string * Message.json) list;
}

let leaf_authorizer : (leaf_request -> (unit, string) result) option ref =
  ref None

let assert_leaf request =
  match !leaf_authorizer with
  | None -> Ok ()
  | Some authorize -> authorize request

let pending_tool_content : Message.tool_content list option ref = ref None

let id_counter = ref 0

let reset_counter () = id_counter := 0

let create_id () =
  incr id_counter;
  "per_" ^ string_of_int !id_counter

let make_request ?id ?save ?source ?message ?scope ?(required = false)
    ?(metadata = []) ?metadata_json ?tool_name ?tool_input ?files ~session_id
    ~action ~resources () =
  {
    id = Option.value id ~default:(create_id ());
    session_id;
    action;
    resources;
    save;
    source;
    message;
    required;
    metadata;
    metadata_json;
    tool_name;
    tool_input;
    scope;
    files;
  }

type blocked = {
  rules : ruleset;
  permission : string;
  resources : string list;
  reason : string option;
}

let blocked_message blocked =
  Option.value blocked.reason
    ~default:("Permission denied: " ^ blocked.permission)

type managed_statement = {
  m_action : string;
  m_resource : string;
  m_effect : string;
  m_message : string;
}

let policy_blocked_message organization =
  match organization with
  | Some name when name <> "" -> "Blocked by " ^ name ^ "'s policy"
  | Some _ -> "Blocked by your organization's policy"
  | None -> "Blocked by configuration policy"

let permission_rejected_feedback =
  "This non-interactive run cannot ask the user for permission, so the \
   request was rejected. Continue without this action."

type decision = Allowed | Denied of blocked | Asking of request

let action_matches rule_action action =
  rule_action = "*" || rule_action = action

let resource_matches rule_resource resource =
  rule_resource = "*" || rule_resource = resource

let effect_for rules action resource =
  List.fold_left
    (fun acc (rule : rule) ->
      if action_matches rule.action action
         && resource_matches rule.resource resource
      then rule.effect
      else acc)
    Ask rules

let evaluate_all rules action resources =
  List.fold_left
    (fun acc resource ->
      match (acc, effect_for rules action resource) with
      | Deny, _ | _, Deny -> Deny
      | Ask, _ | _, Ask -> Ask
      | Allow, Allow -> Allow)
    Allow resources

let relevant rules action =
  List.filter (fun (rule : rule) -> action_matches rule.action action) rules

let rules_of = function Rules rules -> rules

let has_deny policy action =
  List.exists
    (fun (rule : rule) -> action_matches rule.action action && rule.effect = Deny)
    (rules_of policy)

let needs_approval_message action =
  Printf.sprintf
    "Permission %s needs approval, and nobody is present to give it" action

let decide ?unattended ?(managed = []) ~policy ~saved (request : request) =
  let rules = rules_of policy in
  let deny reason =
    Denied
      {
        rules = relevant rules request.action;
        permission = request.action;
        resources = request.resources;
        reason;
      }
  in
  if evaluate_all rules request.action request.resources = Deny then
    deny request.message
  else
    let managed_match =
      List.find_opt
        (fun statement ->
          statement.m_action = request.action
          && (statement.m_resource = "*"
              || List.mem statement.m_resource request.resources))
        managed
    in
    match managed_match with
    | Some statement when statement.m_effect = "deny" ->
        deny
          (Some
             (policy_blocked_message
                (if statement.m_message = "" then None
                 else Some statement.m_message)))
    | Some statement when statement.m_effect = "ask" -> (
        match unattended with
        | None -> Asking { request with required = true; save = None }
        | Some _ -> deny (Some (needs_approval_message request.action)))
    | _ -> (
        let saved_rules =
          List.map
            (fun (action, resource) -> { action; resource; effect = Allow })
            saved
        in
        match
          evaluate_all (rules @ saved_rules) request.action request.resources
        with
        | Allow -> Allowed
        | Deny -> deny request.message
        | Ask -> (
            match unattended with
            | None -> Asking request
            | Some unattended_rules ->
                if
                  evaluate_all
                    (rules @ saved_rules @ unattended_rules)
                    request.action request.resources
                  = Allow
                then Allowed
                else deny (Some (needs_approval_message request.action))))
