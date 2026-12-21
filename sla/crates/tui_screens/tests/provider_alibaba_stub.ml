let chat_adapter = "alibaba-chat"
let messages_adapter = "alibaba-messages"
type placement = { chat_base_url : string; messages_base_url : string; responses_base_url : string; image_base_url : string }
let region_hosts = [ ("ap-southeast-1","dashscope-intl.aliyuncs.com"); ("cn-beijing","dashscope.aliyuncs.com"); ("cn-hongkong","cn-hongkong.dashscope.aliyuncs.com"); ("us-east-1","dashscope-us.aliyuncs.com") ]
let err message : Provider_openai.error = { message; problem="configuration"; status=None; code=None; retry_after_ms=None; body=None; http=None; cause=None }
let resolve_placement ?region ?workspace_id ?base_url () =
  match base_url with
  | Some base -> Ok { chat_base_url=base; messages_base_url=base; responses_base_url=base; image_base_url=base }
  | None -> (match region with
    | None -> Error (err "Alibaba requires region or baseURL")
    | Some region ->
        let host = match workspace_id with Some ws -> Some (ws ^ "." ^ region ^ ".maas.aliyuncs.com") | None -> List.assoc_opt region region_hosts in
        (match host with
         | None -> Error (err ("Alibaba region " ^ region ^ " requires workspaceID or baseURL"))
         | Some host -> let at p = "https://" ^ host ^ p in Ok { chat_base_url=at "/compatible-mode/v1"; messages_base_url=at "/apps/anthropic/v1"; responses_base_url=at "/api/v1"; image_base_url=at "/api/v1" }))
let base_url_of placement = function "messages" -> placement.messages_base_url | "responses" -> placement.responses_base_url | _ -> placement.chat_base_url
type chat_message =
  | Chat_system of string | Chat_system_update of string | Chat_user of string
  | Chat_user_audio of { media_type : string; data : string }
  | Chat_user_content of Ai_core.Content_part.t list
  | Chat_assistant of { text : string; reasoning : string option; tool_calls : Provider_openai.tool_call list }
  | Chat_assistant_content of Ai_core.Content_part.t list
  | Chat_assistant_compaction of { provider : string; id : string option; encrypted : string option; text : string option }
  | Chat_tool_result of { id : string; content : string }
  | Chat_tool_result_content of { id : string; content : Ai_core.Content_part.t list }
type chat_request = { model : string; messages : chat_message list; tools : Provider_openai.tool list; tool_choice : Provider_openai.tool_choice option; disable_parallel_tool_use : bool option; max_tokens : int option; temperature : float option; top_p : float option; top_k : int option; native : Message.json; cache : Ai_core.Cache_policy.policy option; cache_explicit : Ai_core.Cache_policy.explicit option; cache_manual : Ai_core.Cache_policy.manual; freeform_formats : string list }
let default_chat_request ~model messages = { model; messages; tools=[]; tool_choice=None; disable_parallel_tool_use=None; max_tokens=None; temperature=None; top_p=None; top_k=None; native=Message.Object []; cache=None; cache_explicit=None; cache_manual=Ai_core.Cache_policy.empty_manual; freeform_formats=[] }
type reasoning_part = { text : string; signature : string option }
type messages_message =
  | Messages_system_update of string | Messages_user of string | Messages_user_content of Ai_core.Content_part.t list
  | Messages_assistant of { text : string; reasoning : reasoning_part list; tool_calls : Provider_openai.tool_call list }
  | Messages_assistant_content of Ai_core.Content_part.t list
  | Messages_assistant_compaction of { provider : string; text : string option }
  | Messages_tool_result of { id : string; content : string; is_error : bool }
  | Messages_tool_result_content of { id : string; content : Ai_core.Content_part.t list; is_error : bool }
type messages_request = { model : string; system : string list; messages : messages_message list; tools : Provider_openai.tool list; tool_choice : Provider_anthropic.tool_choice option; max_tokens : int option; temperature : float option; top_p : float option; top_k : int option; native : Message.json; cache : Ai_core.Cache_policy.policy option; cache_explicit : Ai_core.Cache_policy.explicit option; cache_manual : Ai_core.Cache_policy.manual }
let default_messages_request ~model messages = { model; system=[]; messages; tools=[]; tool_choice=None; max_tokens=None; temperature=None; top_p=None; top_k=None; native=Message.Object []; cache=None; cache_explicit=None; cache_manual=Ai_core.Cache_policy.empty_manual }
let chat_kind = function Chat_system _->"system"|Chat_system_update _->"system_update"|Chat_user _->"user"|Chat_user_audio _->"user_audio"|Chat_user_content _->"user_content"|Chat_assistant _->"assistant"|Chat_assistant_content _->"assistant_content"|Chat_assistant_compaction _->"compaction"|Chat_tool_result _->"tool_result"|Chat_tool_result_content _->"tool_result_content"
let chat_body (r:chat_request) = Ok (Message.Object ([("route",Message.String "alibaba-chat");("model",Message.String r.model);("messages",Message.Array (List.map (fun m->Message.String (chat_kind m)) r.messages));("tools",Message.Array (List.map (fun (t:Provider_openai.tool)->Message.String t.name) r.tools));("native",r.native)] @ Provider_openai.opt_int "max_tokens" r.max_tokens))
let msg_kind = function Messages_system_update _->"system_update"|Messages_user _->"user"|Messages_user_content _->"user_content"|Messages_assistant _->"assistant"|Messages_assistant_content _->"assistant_content"|Messages_assistant_compaction _->"compaction"|Messages_tool_result _->"tool_result"|Messages_tool_result_content _->"tool_result_content"
let messages_body (r:messages_request) = Ok (Message.Object ([("route",Message.String "alibaba-messages");("model",Message.String r.model);("system",Message.Array (List.map (fun s->Message.String s) r.system));("messages",Message.Array (List.map (fun m->Message.String (msg_kind m)) r.messages));("tools",Message.Array (List.map (fun (t:Provider_openai.tool)->Message.String t.name) r.tools));("native",r.native)] @ Provider_openai.opt_int "max_tokens" r.max_tokens))

let responses_adapter = "alibaba-responses"
let env_keys = [ "DASHSCOPE_API_KEY"; "ALIBABA_API_KEY" ]
type hosted = Web_search | Web_extractor | Code_interpreter
type responses_request = { base : Provider_responses.request; hosted_tools : hosted list; hosted_items : Message.json list; native : Message.json }
let responses_body (r:responses_request) : (Message.json, Provider_openai.error) result = Ok (Message.Object [ ("route", Message.String "alibaba-responses"); ("model", Message.String r.base.model); ("messages", Message.Array (List.map (fun m -> Message.String (Provider_openai.msg_kind m)) r.base.messages)); ("native", r.native) ])
type responses_parser = { include_raw : bool; custom_tools : string list; inner : inner }
and inner = { mutable finished : bool }
let create_responses_parser ?(include_raw=false) ?(custom_tools=[]) () = { include_raw; custom_tools; inner={ finished=false } }
let responses_step p payload = if Provider_openai.contains_ci payload "\"error\"" then Error { Provider_openai.message="alibaba error frame"; problem="internal"; status=None; code=Some "frame_error"; retry_after_ms=None; body=None; http=None; cause=None } else (p.inner.finished <- true; Ok [ Turn.Text ("alibaba:" ^ payload) ])
