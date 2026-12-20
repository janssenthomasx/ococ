(* Oracle stub for Managed_policy: statements_of_json copied from
   lib/managed_policy.ml. *)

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
