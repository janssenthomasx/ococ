type mode = Primary | Subagent | All
type info = { id:string; description:string option; hidden:bool;
              color:string option; mode:mode }
type registry = info list
let mode_s = function Primary -> "primary" | Subagent -> "subagent" | All -> "all"
let list registry =
  Twlog.logf "agent.list n=%d ids=%s" (List.length registry)
    (Twlog.list_s (List.map (fun a -> a.id) registry));
  registry
(* selectable face: primary/all and not hidden *)
let selectable = function
  | None -> Twlog.logf "agent.selectable none"; None
  | Some agent ->
      let ok = (not agent.hidden) && agent.mode <> Subagent in
      Twlog.logf "agent.selectable id=%s -> %s" (Twlog.esc agent.id)
        (Twlog.bool_s ok);
      if ok then Some agent else None
