type native = (string * Message.json) list option
type usage = { inputTokens : float option; outputTokens : float option; reasoningTokens : float option; contextTokens : float option; cacheReadTokens : float option; cacheWriteTokens : float option; totalTokens : float option; nonCachedInputTokens : float option; cacheReadInputTokens : float option; cacheWriteInputTokens : float option; cost_usd : float option; cost_source : string option }
let empty_usage = { inputTokens=None; outputTokens=None; reasoningTokens=None; contextTokens=None; cacheReadTokens=None; cacheWriteTokens=None; totalTokens=None; nonCachedInputTokens=None; cacheReadInputTokens=None; cacheWriteInputTokens=None; cost_usd=None; cost_source=None }
type finish_reason = Stop | Length | Tool_calls | Content_filter | Error | Unknown
type finish_details = { reason : finish_reason; detail : string option; raw : string option }
type compaction_representation = Encrypted of string | Summary of string option
type reasoning_end = { id : string; text : string option; native : native }
type event =
  | Text_start of { id : string; native : native }
  | Text_delta of { id : string; text : string; native : native }
  | Text_end of { id : string; text : string option; native : native }
  | Reasoning_start of { id : string; native : native }
  | Reasoning_delta of { id : string; text : string; native : native }
  | Reasoning_end of reasoning_end
  | Tool_input_start of { id : string; name : string; native : native }
  | Tool_input_delta of { id : string; text : string; native : native }
  | Tool_input_end of { id : string; native : native }
  | Tool_input_error of { id : string; name : string; raw : string; native : native }
  | Tool_call of { id : string; name : string; namespace : string option; input : Message.json; providerExecuted : bool option; native : native }
  | Tool_result of { id : string; name : string; namespace : string option; result : Message.json; providerExecuted : bool option; native : native; metadata : (string * Message.json) list option }
  | Tool_progress of { id : string; metadata : (string * Message.json) list }
  | Step_start of { index : int }
  | Step_finish of { index : int; finish : finish_details; usage : usage option; native : native }
  | Finish of { finish : finish_details; usage : usage option; native : native }
  | Compaction of { provider : string; id : string option; representation : compaction_representation }
  | Raw of string
  | Text of string
let event_type = function
  | Text_start _ -> "text.start" | Text_delta _ -> "text.delta" | Text_end _ -> "text.end"
  | Reasoning_start _ -> "reasoning.start" | Reasoning_delta _ -> "reasoning.delta" | Reasoning_end _ -> "reasoning.end"
  | Tool_input_start _ -> "tool.input.start" | Tool_input_delta _ -> "tool.input.delta" | Tool_input_end _ -> "tool.input.end"
  | Tool_input_error _ -> "tool.input.error" | Tool_call _ -> "tool.call" | Tool_result _ -> "tool.result"
  | Tool_progress _ -> "tool.progress" | Step_start _ -> "step.start" | Step_finish _ -> "step.finish"
  | Finish _ -> "finish" | Compaction _ -> "compaction" | Raw _ -> "raw" | Text _ -> "text"
type response = { text : string; events : event list }
type completed = { content : Message.assistant_content list; finish : finish_details; tokens : Message.tokens; time_first_token : int64 option; time_streamed : int64 option }
let fold events =
  let texts = List.filter_map (function Text_delta {text;_} -> Some text | Text t -> Some t | _ -> None) events in
  { text = String.concat "" texts; events }
let content response = if response.text = "" then [] else [ Message.Text { text=response.text; native=None } ]
let finish_reason_to_string = function Stop -> "stop" | Length -> "length" | Tool_calls -> "tool-calls" | Content_filter -> "content-filter" | Error -> "error" | Unknown -> "unknown"
let tokens_of_usage usage = match usage with None -> { Message.input=0.; output=0.; reasoning=0.; cache_read=0.; cache_write=0. } | Some u -> { Message.input=Option.value u.inputTokens ~default:0.; output=Option.value u.outputTokens ~default:0.; reasoning=Option.value u.reasoningTokens ~default:0.; cache_read=Option.value u.cacheReadTokens ~default:0.; cache_write=Option.value u.cacheWriteTokens ~default:0. }
let complete response =
  match List.find_map (function Finish {finish; usage; _} -> Some (finish, usage) | _ -> None) response.events with
  | Some (finish, usage) -> Ok { content=content response; finish; tokens=tokens_of_usage usage; time_first_token=None; time_streamed=None }
  | None -> Error "incomplete"
