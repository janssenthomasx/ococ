(* Port of opencode packages/ai/src/tool-updates.ts (read as text
   only): tool entries, foldTools, flattenTools, withdrawnTools.
   planToolUpdates / foldToolUpdates / mapToolUpdates live in
   Ai_loop, which owns the request/message records they rewrite. *)

type definition = {
  name : string;
  description : string;
  input_schema : Json.t;
  output_schema : Json.t option;
}

type entry =
  | Definition of definition
  | Namespace of { name : string; tools : entry list }

let define ?output_schema name description input_schema =
  Definition { name; description; input_schema; output_schema }

let namespace name tools = Namespace { name; tools }

let entry_name = function
  | Definition definition -> definition.name
  | Namespace { name; _ } -> name

(* Apply one change: removals first, then additions replace a
   same-named tool in place or append. Later additions of one name
   win. *)
let fold_tools (tools : entry list) (add : entry list)
    (remove : string list) : entry list =
  let added =
    List.fold_left
      (fun acc tool ->
        let name = entry_name tool in
        (name, tool) :: List.remove_assoc name acc)
      [] add
    |> List.rev
  in
  let kept =
    tools
    |> List.filter (fun tool -> not (List.mem (entry_name tool) remove))
    |> List.map (fun tool ->
           match List.assoc_opt (entry_name tool) added with
           | Some replacement -> replacement
           | None -> tool)
  in
  let names = List.map entry_name kept in
  kept
  @ List.filter_map
      (fun (name, tool) -> if List.mem name names then None else Some tool)
      added

(* Lower namespaces to flat definitions; leaf names join their
   namespace path with `_`. Later duplicates win, keeping the first
   position (Map semantics). *)
let flatten_tools (tools : entry list) : definition list =
  let rec go path tools =
    List.concat_map
      (function
        | Namespace { name; tools } -> go (path @ [ name ]) tools
        | Definition definition ->
            if path = [] then [ definition ]
            else
              [
                {
                  definition with
                  name = String.concat "_" (path @ [ definition.name ]);
                };
              ])
      tools
  in
  let flat = go [] tools in
  let order =
    List.fold_left
      (fun acc (d : definition) ->
        if List.mem d.name acc then acc else acc @ [ d.name ])
      [] flat
  in
  List.map
    (fun name ->
      List.find (fun (d : definition) -> d.name = name) (List.rev flat))
    order

let tool_names tools =
  List.map (fun (d : definition) -> d.name) (flatten_tools tools)

(* Flattened names in [before] that [after] no longer has, including
   tools a redefined namespace drops. *)
let withdrawn_tools before after =
  let kept = tool_names after in
  List.filter (fun name -> not (List.mem name kept)) (tool_names before)
