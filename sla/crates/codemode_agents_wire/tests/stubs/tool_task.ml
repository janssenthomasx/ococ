(* Mirror stub: Tool_task.Subagent depth/model surface, copied
   semantics from lib/tool_task.ml. *)

module Subagent = struct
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

  let model_ref_of_agent (ref : Model_ref.t) : Message.model_ref =
    { id = ref.model_id; providerID = ref.provider_id; variant = ref.variant }

  let inherited_model (parent : Session.t) =
    match parent.model with
    | Some ({ providerID = "openai"; variant = Some "persistent"; _ } as ref)
      ->
        Some { ref with variant = None }
    | model -> model
end
