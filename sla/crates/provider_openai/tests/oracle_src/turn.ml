(* Stub of lib/turn.ml: finish_reason, finish_details, usage,
   reported_billing, empty_usage, native, event, raw_of_payload,
   with_raw, event_type -- verbatim lines 8-195 of lib/turn.ml. *)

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

let finish_reason_of_string = function
  | "stop" -> Stop
  | "length" -> Length
  | "tool-calls" -> Tool_calls
  | "content-filter" -> Content_filter
  | "error" -> Error
  | _ -> Unknown

type finish_details = {
  reason : finish_reason;
  detail : string option;
  raw : string option;
}

(* AI.Usage, provider-reported fields only. *)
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

(* reportedBilling: a finite non-negative usage.cost is the
   provider-reported charge; otherwise Copilot's
   copilot_usage.total_nano_aiu / 1e11. *)
let reported_billing ~cost ~copilot_nano_aiu =
  match cost with
  | Some cost when Float.is_finite cost && cost >= 0. ->
      (Some cost, Some "provider")
  | _ -> (
      match copilot_nano_aiu with
      | Some nano when Float.is_finite nano && nano >= 0. ->
          (Some (nano /. 1e11), Some "provider")
      | _ -> (None, None))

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

(* CompactionPart (ai schema/messages.ts): exactly one typed
   representation — encrypted checkpoint or summary text (null
   summary means the provider failed to produce one). *)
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
      (* session.tool.success/failed metadata (files/toolCalls/...);
         provider-executed results carry none. *)
      metadata : (string * Message.json) list option;
    }
  (* session.tool.progress: a running call's metadata replaces the
     last (codemode execute publishes toolCalls/files as it runs). *)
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

(* route/client.ts rawFrame: JSON text frames are parsed; non-JSON
   sentinels such as [DONE] stay strings. includeRaw emits the raw
   frame before the events parsed from it. *)
let raw_of_payload payload =
  match Stream.Json.parse_opt payload with
  | Some json -> Raw json
  | None -> Raw (Message.String payload)

let with_raw include_raw payload = function
  | Ok events when include_raw -> Ok (raw_of_payload payload :: events)
  | result -> result

let event_type = function
  | Step_start _ -> "step-start"
  | Text_start _ -> "text-start"
  | Text_delta _ -> "text-delta"
  | Text_end _ -> "text-end"
  | Reasoning_start _ -> "reasoning-start"
  | Reasoning_delta _ -> "reasoning-delta"
  | Reasoning_end _ -> "reasoning-end"
  | Tool_input_start _ -> "tool-input-start"
  | Tool_input_delta _ -> "tool-input-delta"
  | Tool_input_end _ -> "tool-input-end"
  | Tool_input_error _ -> "tool-input-error"
  | Tool_call _ -> "tool-call"
  | Tool_result _ -> "tool-result"
  | Tool_progress _ -> "tool-progress"
  | Step_finish _ -> "step-finish"
  | Finish _ -> "finish"
  | Compaction _ -> "compaction"
  | Raw _ -> "raw"

