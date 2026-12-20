(* Verbatim extract of lib/turn.ml: usage, reported_billing,
   empty_usage, compaction_representation. *)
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
