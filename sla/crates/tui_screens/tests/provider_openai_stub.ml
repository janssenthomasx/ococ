let adapter = "openai-chat"
let default_base_url = "https://api.openai.com/v1"
let path = "/chat/completions"
type tool = { name : string; description : string; input_schema : Message.json; async_ : bool option; native : Message.json option; freeform : Ai_freeform.format option }
type tool_call = { id : string; name : string; input : Message.json; native : (string * Message.json) list option }
type part = Ai_core.Content_part.t
type message =
  | System of string | System_update of string | User of string | User_content of part list
  | Assistant of { text : string; reasoning : string option; reasoning_parts : (string * (string * Message.json) list option) list; tool_calls : tool_call list }
  | Tool_result of { id : string; content : string }
  | Tool_result_content of { id : string; content : part list }
  | Assistant_content of part list
  | Assistant_compaction of { provider : string; id : string option; encrypted : string option; text : string option }
  | Effort_update of string
type tool_choice = Auto | None_choice | Required | Function of string
type request = { provider : string; base_url : string; model : string; messages : message list; tools : tool list; tool_choice : tool_choice option; max_tokens : int option; temperature : float option; top_p : float option; frequency_penalty : float option; presence_penalty : float option; seed : int option; stop : string list option; reasoning_effort : string option; stream_usage : bool; store : bool option; prompt_cache_key : string option; service_tier : string option; parallel_tool_calls : bool option; metadata : (string * string) list option; safety_identifier : string option; verbosity : string option; cache : Ai_core.Cache_policy.policy option; cache_explicit : Ai_core.Cache_policy.explicit option; cache_manual : Ai_core.Cache_policy.manual; cache_marker_writer : bool option; freeform_formats : string list; groq : bool; reasoning_format : string option; include_reasoning : bool option; user : string option }
let default_request ~provider ~model messages = { provider; base_url=""; model; messages; tools=[]; tool_choice=None; max_tokens=None; temperature=None; top_p=None; frequency_penalty=None; presence_penalty=None; seed=None; stop=None; reasoning_effort=None; stream_usage=true; store=None; prompt_cache_key=None; service_tier=None; parallel_tool_calls=None; metadata=None; safety_identifier=None; verbosity=None; cache=None; cache_explicit=None; cache_manual=Ai_core.Cache_policy.empty_manual; cache_marker_writer=None; freeform_formats=[]; groq=false; reasoning_format=None; include_reasoning=None; user=None }
type error = { message : string; problem : string; status : int option; code : string option; retry_after_ms : int option; body : string option; http : Provider_error.http_context option; cause : string option }
let contains_ci h n = let h=String.lowercase_ascii h and n=String.lowercase_ascii n in let hl=String.length h and nl=String.length n in let rec go i=i+nl<=hl&&(String.sub h i nl=n||go(i+1)) in nl=0||go 0
let field name = function Message.Object fields -> List.assoc_opt name fields | _ -> None
let string_field name json = match field name json with Some (Message.String s) -> Some s | _ -> None
let float_field name json = match field name json with Some (Message.Float f) -> Some f | Some (Message.Int i) -> Some (float_of_int i) | _ -> None
let int_field name json = match field name json with Some (Message.Int i) -> Some i | Some (Message.Float f) -> Some (int_of_float f) | _ -> None
let rec json_to_string = function
  | Message.Null -> "null" | Message.Bool b -> if b then "true" else "false" | Message.Int i -> string_of_int i
  | Message.Float f -> if Float.is_integer f then Printf.sprintf "%.1f" f else Printf.sprintf "%g" f
  | Message.String s -> Json.to_string (Json.String s)
  | Message.Array items -> "[" ^ String.concat "," (List.map json_to_string items) ^ "]"
  | Message.Object fields -> "{" ^ String.concat "," (List.map (fun (k,v) -> Json.to_string (Json.String k) ^ ":" ^ json_to_string v) fields) ^ "}"
let custom_tools tools _formats = List.filter_map (fun (t:tool) -> if t.freeform <> None then Some t.name else None) tools
let opt_str name = function None -> [] | Some s -> [(name, Message.String s)]
let opt_int name = function None -> [] | Some i -> [(name, Message.Int i)]
let opt_float name = function None -> [] | Some f -> [(name, Message.Float f)]
let opt_bool name = function None -> [] | Some b -> [(name, Message.Bool b)]
let msg_kind = function System _->"system"|System_update _->"system_update"|User _->"user"|User_content _->"user_content"|Assistant _->"assistant"|Tool_result _->"tool_result"|Tool_result_content _->"tool_result_content"|Assistant_content _->"assistant_content"|Assistant_compaction _->"compaction"|Effort_update _->"effort"
let body (r:request) = Message.Object (
  [("route",Message.String "openai");("provider",Message.String r.provider);("model",Message.String r.model);
   ("messages",Message.Array (List.map (fun m->Message.String (msg_kind m)) r.messages));
   ("tools",Message.Array (List.map (fun (t:tool)->Message.String t.name) r.tools))]
  @ opt_int "max_tokens" r.max_tokens @ opt_float "temperature" r.temperature @ opt_float "top_p" r.top_p
  @ opt_str "reasoning_effort" r.reasoning_effort @ opt_str "prompt_cache_key" r.prompt_cache_key
  @ [("stream_usage",Message.Bool r.stream_usage)] @ opt_bool "store" r.store @ opt_str "service_tier" r.service_tier
  @ opt_bool "parallel_tool_calls" r.parallel_tool_calls @ opt_str "user" r.user)
let classify ?status ?code ?retry_after_ms ?body ?http ?cause ~message () =
  let problem = match status with Some 429 -> "rate-limit" | Some 401 | Some 403 -> "auth" | Some 400 -> "invalid-request" | Some s when s >= 500 -> "internal" | Some _ -> "classified" | None -> "unknown" in
  { message; problem; status; code; retry_after_ms; body; http; cause }

let with_http e ~url ~status ~headers = { e with http = Some { Provider_error.url; status; headers } }

type parser = { metadata_key : string; include_raw : bool; custom_tools : string list; mutable finished : bool }
let create_parser ?(metadata_key="openai") ?(include_raw=false) ?(custom_tools=[]) () = { metadata_key; include_raw; custom_tools; finished=false }
let step p payload = if payload = "[DONE]" then (p.finished <- true; Ok []) else if contains_ci payload "\"error\"" then Error { message="provider error frame"; problem="internal"; status=None; code=Some "frame_error"; retry_after_ms=None; body=None; http=None; cause=None } else Ok [ Turn.Text ("openai:" ^ payload) ]
let finish_events p = if p.finished then Ok [] else Ok []
