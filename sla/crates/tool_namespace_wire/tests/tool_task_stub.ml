(* Stub: Tool_task.Subagent surface tool_namespace_wire uses
   (default_depth_limit and depth_reached with the real walk). *)

module Subagent = struct
  let default_depth_limit = 2

  let depth_reached ~store ~limit parent =
    let rec go depth (current : Session.t) =
      if depth >= limit then Some limit
      else
        match current.parentID with
        | None -> None
        | Some parent_id -> (
            match Session_store.get store parent_id with
            | None -> None
            | Some next -> go (depth + 1) next)
    in
    go 0 parent
end
