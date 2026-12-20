(* Turn stub: finish/usage/native/event types and
   finish_reason_to_string from lib/turn.ml. *)
type finish_reason =
  | Stop
  | Length
  | Tool_calls
  | Content_filter
  | Error
  | Unknown

let finish_reason_to_string = function
  | Stop -> "stop"
  | Length -> "length"
  | Tool_calls -> "tool-calls"
  | Content_filter -> "content-filter"
  | Error -> "error"
  | Unknown -> "unknown"

type finish_details = {
  reason : finish_reason;
  detail : string option;
  raw : string option;
}

type usage = {
  contextTokens : float option;
  inputTokens : float option;
  outputTokens : float option;
  nonCachedInputTokens : float option;
  cacheReadInputTokens : float option;
  cacheWriteInputTokens : float option;
  reasoningTokens : float option;
  totalTokens : float option;
  cost_usd : float option;
  cost_source : string option;
}

let empty_usage =
  {
    contextTokens = None;
    inputTokens = None;
    outputTokens = None;
    nonCachedInputTokens = None;
    cacheReadInputTokens = None;
    cacheWriteInputTokens = None;
    reasoningTokens = None;
    totalTokens = None;
    cost_usd = None;
    cost_source = None;
  }

type native = (string * Message.json) list option

type compaction_representation =
  | Encrypted of string
  | Summary of string option

type event =
  | Step_start of { index : int }
  | Text_start of { id : string; native : native }
  | Text_delta of { id : string; text : string; native : native }
  | Text_end of { id : string; text : string option; native : native }
  | Reasoning_start of { id : string; native : native }
  | Reasoning_delta of { id : string; text : string; native : native }
  | Reasoning_end of { id : string; text : string option; native : native }
  | Tool_input_start of {
      id : string;
      name : string;
      namespace : string option;
      providerExecuted : bool option;
      native : native;
    }
  | Tool_input_delta of {
      id : string;
      name : string;
      namespace : string option;
      text : string;
    }
  | Tool_input_end of {
      id : string;
      name : string;
      namespace : string option;
      native : native;
    }
  | Tool_input_error of {
      id : string;
      name : string;
      namespace : string option;
      raw : string;
    }
  | Tool_call of {
      id : string;
      name : string;
      namespace : string option;
      input : Message.json;
      providerExecuted : bool option;
      native : native;
    }
  | Tool_result of {
      id : string;
      name : string;
      namespace : string option;
      result : Message.json;
      providerExecuted : bool option;
      native : native;
      metadata : (string * Message.json) list option;
    }
  | Tool_progress of {
      id : string;
      metadata : (string * Message.json) list;
    }
  | Step_finish of {
      index : int;
      finish : finish_details;
      usage : usage option;
      native : native;
    }
  | Finish of {
      finish : finish_details;
      usage : usage option;
      native : native;
    }
  | Compaction of {
      provider : string;
      id : string option;
      representation : compaction_representation;
    }
  | Raw of Message.json
