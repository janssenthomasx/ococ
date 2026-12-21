type native = (string * Message.json) list option
type usage = { inputTokens : float option; outputTokens : float option; reasoningTokens : float option; contextTokens : float option; cacheReadTokens : float option; cacheWriteTokens : float option; totalTokens : float option }
let empty_usage = { inputTokens=None; outputTokens=None; reasoningTokens=None; contextTokens=None; cacheReadTokens=None; cacheWriteTokens=None; totalTokens=None }
type finish_details = { reason : string; native : native }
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
  | Tool_result of { id : string; name : string; namespace : string option; result : Message.json; providerExecuted : bool option; native : native; isError : bool }
  | Tool_progress of { id : string; text : string; native : native }
  | Step_start of { native : native }
  | Step_finish of { usage : usage option; native : native }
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
let fold events =
  let texts = List.filter_map (function Text_delta {text;_} -> Some text | Text t -> Some t | _ -> None) events in
  { text = String.concat "" texts; events }
let complete response =
  if List.exists (function Finish _ -> true | _ -> false) response.events
  then Ok response else Error "incomplete"
