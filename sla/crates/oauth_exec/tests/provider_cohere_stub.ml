let adapter = "cohere-chat"
let default_base_url = "https://api.cohere.com/v2"
let compatibility_base_url = "https://api.cohere.ai/compatibility/v1"
let path = "/chat"
let native_keys = [ "thinking" ]
type tool = { name : string; description : string; input_schema : Message.json; native : Message.json option }
let tool ?native ~name ~description input_schema = { name; description; input_schema; native }
type part = Text of string | Thinking of string | Tool_plan of string | Tool_call of { id : string; name : string; input : Message.json } | Media of { media_type : string; url : string option; data_url : string option }
type tool_content = Tool_text of string | Tool_file of { mime : string; uri : string }
type tool_result = Text_result of string | Json_result of Message.json | Content_result of tool_content list
type message = System_update of string | User of part list | Assistant of part list | Tool_result of { id : string; name : string; result : tool_result }
type thinking = { thinking_type : string option; token_budget : int option }
type request = { provider : string; model : string; system : string list; messages : message list; tools : tool list; tool_choice : string option; max_tokens : int option; temperature : float option; top_p : float option; top_k : int option; frequency_penalty : float option; presence_penalty : float option; seed : int option; stop : string list option; thinking : thinking option; native : (string * Message.json) list }
let default_request ~provider ~model messages = { provider; model; system=[]; messages; tools=[]; tool_choice=None; max_tokens=None; temperature=None; top_p=None; top_k=None; frequency_penalty=None; presence_penalty=None; seed=None; stop=None; thinking=None; native=[] }
let user_of_canonical parts = User (List.map (function Ai_core.Content_part.Text t -> Text t | Ai_core.Content_part.Media { asset; _ } -> Media { media_type=asset.media_type; url=None; data_url=None }) parts)
let msg_kind = function System_update _->"system_update"|User _->"user"|Assistant _->"assistant"|Tool_result _->"tool_result"
let body (r:request) = Ok (Message.Object ([("route",Message.String "cohere");("provider",Message.String r.provider);("model",Message.String r.model);("system",Message.Array (List.map (fun s->Message.String s) r.system));("messages",Message.Array (List.map (fun m->Message.String (msg_kind m)) r.messages));("tools",Message.Array (List.map (fun (t:tool)->Message.String t.name) r.tools))] @ Provider_openai.opt_int "max_tokens" r.max_tokens))
type parser = { include_raw : bool }
let create_parser ?(include_raw=false) () = { include_raw }
let step _p payload = if Provider_openai.contains_ci payload "\"error\"" then Error { Provider_openai.message="cohere error frame"; problem="internal"; status=None; code=Some "frame_error"; retry_after_ms=None; body=None; http=None; cause=None } else Ok [ Turn.Text ("cohere:" ^ payload) ]
let finish_events _p = Ok []
