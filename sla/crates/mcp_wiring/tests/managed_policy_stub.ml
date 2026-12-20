(* Managed_policy stub: statements are (action, resource,
   effect) triples; the earliest match wins, "*" matches any
   resource (managed-policy.ts decision over the wiring's
   mcp.use check). *)

type statement = { action : string; resource : string; effect : string }

let decision statements action resource =
  match
    List.find_opt
      (fun statement ->
        statement.action = action
        && (statement.resource = "*" || statement.resource = resource))
      statements
  with
  | Some statement -> statement.effect
  | None -> "allow"

let denied statements action resource = decision statements action resource = "deny"
