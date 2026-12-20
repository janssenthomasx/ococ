(* Permission stub: rule-list policy with the real evaluate
   default (Ask, resource "*") and blocked_message text.
   A rule matches when action and resource each match exactly
   or by "*"; the first matching rule wins. *)

type effect = Allow | Deny | Ask

type rule = { action : string; resource : string; effect : effect }

type policy = rule list

let empty = []

let evaluate ?options:_ policy action resource =
  let matches pattern value = pattern = "*" || pattern = value in
  match
    List.find_opt
      (fun rule -> matches rule.action action && matches rule.resource resource)
      policy
  with
  | Some rule -> rule
  | None -> { action; resource = "*"; effect = Ask }

type blocked = {
  rules : rule list;
  permission : string;
  resources : string list;
  reason : string option;
}

let blocked_message blocked =
  Option.value blocked.reason
    ~default:("Permission denied: " ^ blocked.permission)
