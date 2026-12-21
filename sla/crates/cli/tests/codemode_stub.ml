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
let trim = String.trim
let tool_expression path = path
let json_compact json =
  let rec go = function
    | Message.Null -> "null" | Message.Bool b -> string_of_bool b
    | Message.Int i -> string_of_int i | Message.Float f -> string_of_float f
    | Message.String s -> "\"" ^ s ^ "\""
    | Message.Array items -> "[" ^ String.concat "," (List.map go items) ^ "]"
    | Message.Object fields -> "{" ^ String.concat "," (List.map (fun (k,v) -> "\""^k^"\":"^go v) fields) ^ "}"
  in go json
let agents_display _name _args = []
let api_path _url = Error "api unavailable"
let api_unavailable_message = "api unavailable"
type parsed = { code : string; inputs : (string * Message.json) list option }
type parse_error = { line : int; column : int; kind : string; message : string }
let parse_input_blocks code : (parsed, parse_error) result = Ok { code; inputs=None }
let run_extensions (_mode : mode) = []
type call_record = { tool : string; status : string; input : Message.json option }
let format_result ~ok:_ ~value ~error_message ~error_kind:_ ~suggestions:_ ~warnings:_ ~logs:_ _calls =
  match value with Some v -> json_compact v | None -> error_message
let build_catalog entries = entries
let render_catalog entries = String.concat "," (List.map (function Tool t -> t.name | Namespace n -> n.name) entries)
let execute_description_with_agents ~agents:_ ~full:_ ~repl:_ ~wait:_ = "execute"
let full_input_timeout_description = "timeout"
let full_input_background_description = "background"
let api_disabled_message = "api disabled"
