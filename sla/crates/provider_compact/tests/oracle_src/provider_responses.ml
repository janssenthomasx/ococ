(* Provider_responses surface provider_compact drives. map_usage and the
   field/float_field aliases are verbatim extracts of
   lib/provider_responses.ml; request/body are the injected wire-body
   surface (the real body encoder over the full request record is a
   separate module's behavior, scripted here as body_json). *)
type request = { body_json : Message.json }

let body request = request.body_json

let field = Provider_openai.field
let float_field = Provider_openai.float_field

let map_usage usage_json =
  match usage_json with
  | None | Some Message.Null -> None
  | Some usage ->
      let input = float_field "input_tokens" usage in
      let output = float_field "output_tokens" usage in
      let input_details = field "input_tokens_details" usage in
      let cached =
        Option.bind input_details (float_field "cached_tokens")
      in
      let cache_write =
        Option.bind input_details (float_field "cache_write_tokens")
      in
      let reasoning =
        Option.bind (field "output_tokens_details" usage)
          (float_field "reasoning_tokens")
      in
      let non_cached =
        match input with
        | None -> None
        | Some i ->
            Some
              (max 0.
                 (i
                  -. Option.value
                       (Provider_openai.sum_tokens [ cached; cache_write ])
                       ~default:0.))
      in
      let cost_usd, cost_source =
        Turn.reported_billing ~cost:(float_field "cost" usage)
          ~copilot_nano_aiu:
            (Option.bind (field "copilot_usage" usage)
               (float_field "total_nano_aiu"))
      in
      Some
        {
          Turn.empty_usage with
          inputTokens = input;
          outputTokens = output;
          nonCachedInputTokens = non_cached;
          cacheReadInputTokens = cached;
          cacheWriteInputTokens = cache_write;
          reasoningTokens = reasoning;
          totalTokens =
            (match float_field "total_tokens" usage with
             | Some _ as total -> total
             | None -> Provider_openai.sum_tokens [ input; output ]);
          cost_usd;
          cost_source;
        }

(* --- stream parser --- *)

