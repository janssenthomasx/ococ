type mode = { full : bool; agents : bool; repl : bool; subagent : bool }
let plain_mode = { full=false; agents=false; repl=false; subagent=false }
let uses_patch ~id ~model_id =
  let contains s sub = let s=String.lowercase_ascii s and sub=String.lowercase_ascii sub in let hl=String.length s and nl=String.length sub in let rec go i=i+nl<=hl&&(String.sub s i nl=sub||go(i+1)) in go 0 in
  (contains id "gpt-" || contains model_id "gpt-") && not (contains id "oss") && not (contains model_id "oss") && not (contains id "gpt-4") && not (contains model_id "gpt-4")
let model_tools_hidden ?model ~websearch ~full_codemode () =
  let hidden = ref [] in let add n = if not (List.mem n !hidden) then hidden := n :: !hidden in
  if not websearch then add "websearch";
  if full_codemode then List.iter add ["glob";"grep";"webfetch"];
  (match model with Some (id, model_id) -> if uses_patch ~id ~model_id then (add "edit"; add "write") else add "patch" | None -> ());
  List.rev !hidden
type catalog_tool = { name : string; description : string; signature : string; pinned : bool; order : int }
type entry = Tool of catalog_tool | Namespace of { name : string; description : string option; tools : entry list }
let instructions_source inventory =
  let text = match inventory with None -> "" | Some entries -> String.concat "," (List.map (function Tool t -> t.name | Namespace n -> n.name) entries) in
  { Instructions.source_key = "core/codemode"; observed = (match inventory with None -> Instructions.Observed_removed | Some _ -> Instructions.Observed_value (Json.Object [("catalog", Json.String text)])) }
