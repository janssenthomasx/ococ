(* Session usage recording aligned with opencode
   packages/core/src/session/usage.ts (SessionUsage) and
   packages/ai/src/schema/events.ts (Usage.visibleOutputTokens).

   Providers report the lifetime of new cache writes, not an
   absolute expiry or the TTL of reads. Catalog pricing is the
   fallback for endpoints that don't report what they charged;
   a reported zero cost is authoritative. Stored tokens are
   context-sized while cost stays billed-accurate. *)

type usage = {
  non_cached_input_tokens : float option;
  cache_read_input_tokens : float option;
  cache_write_input_tokens : float option;
  output_tokens : float option;
  reasoning_tokens : float option;
  context_tokens : float option;
  cost_usd : float option;
  cost_source : string option; (* "provider" | "estimate" *)
  native : (string * Message.json) list;
}

let empty_usage =
  {
    non_cached_input_tokens = None;
    cache_read_input_tokens = None;
    cache_write_input_tokens = None;
    output_tokens = None;
    reasoning_tokens = None;
    context_tokens = None;
    cost_usd = None;
    cost_source = None;
    native = [];
  }

type cost = {
  tier_context_size : float option; (* tier.type = "context" *)
  input : float; (* USD per million tokens *)
  output : float;
  cache_read : float;
  cache_write : float;
}

type recorded = { tokens : Message.tokens; cost : float }

let finite value = if Float.is_finite value then value else 0.
let safe = function None -> 0. | Some value -> max 0. (finite value)

(* outputTokens minus reasoningTokens, clamped to zero. *)
let visible_output_tokens usage =
  max 0.
    (Option.value usage.output_tokens ~default:0.
    -. Option.value usage.reasoning_tokens ~default:0.)

let tokens usage =
  {
    Message.input = safe usage.non_cached_input_tokens;
    output = safe (Some (visible_output_tokens usage));
    reasoning = safe usage.reasoning_tokens;
    cache_read = safe usage.cache_read_input_tokens;
    cache_write = safe usage.cache_write_input_tokens;
  }

let json_field name = function
  | Message.Object fields -> List.assoc_opt name fields
  | _ -> None

let json_number = function
  | Message.Int n -> Some (float_of_int n)
  | Message.Float f -> Some f
  | _ -> None

let positive_field name json =
  match Option.bind (json_field name json) json_number with
  | Some value when value > 0. -> true
  | _ -> false

let cache_ttl usage key =
  match List.assoc_opt key usage.native with
  | None -> None
  | Some raw -> (
      let creation = json_field "cache_creation" raw in
      let from_creation =
        match creation with
        | Some (Message.Object _ as creation) ->
            if positive_field "ephemeral_1h_input_tokens" creation then
              Some "1h"
            else if positive_field "ephemeral_5m_input_tokens" creation
            then Some "5m"
            else None
        | _ -> None
      in
      match from_creation with
      | Some _ as ttl -> ttl
      | None -> (
          let details =
            match json_field "input_tokens_details" raw with
            | Some _ as details -> details
            | None -> json_field "prompt_tokens_details" raw
          in
          match Option.bind details (json_field "cache_write_tokens_details") with
          | Some (Message.Object _ as writes) ->
              (* A long-lived prefix can be followed by shorter-lived
                 conversation history: the shorter lifetime wins. *)
              if positive_field "ttl_30m_tokens" writes then Some "30m"
              else if positive_field "ttl_12h_tokens" writes then
                Some "12h"
              else None
          | _ -> None))

let calculate_cost costs (usage : Message.tokens) context_tokens =
  let context =
    match context_tokens with
    | None -> usage.input +. usage.cache_read +. usage.cache_write
    | Some context -> safe (Some context)
  in
  let tiers =
    List.filter_map
      (fun cost ->
        match cost.tier_context_size with
        | Some size when context > size -> Some (size, cost)
        | _ -> None)
      costs
    |> List.sort (fun (a, _) (b, _) -> Float.compare b a)
  in
  let chosen =
    match tiers with
    | (_, cost) :: _ -> Some cost
    | [] ->
        List.find_opt (fun cost -> cost.tier_context_size = None) costs
  in
  match chosen with
  | None -> 0.
  | Some cost ->
      (usage.input *. finite cost.input
      +. ((usage.output +. usage.reasoning) *. finite cost.output)
      +. (usage.cache_read *. finite cost.cache_read)
      +. (usage.cache_write *. finite cost.cache_write))
      /. 1_000_000.

let round_half_up value = Float.floor (value +. 0.5)

let context_sized_tokens (billed : Message.tokens) context_tokens =
  let prompt = billed.input +. billed.cache_read +. billed.cache_write in
  match context_tokens with
  | None -> billed
  | Some context when context = prompt -> billed
  | Some context when context > prompt ->
      { billed with input = billed.input +. (context -. prompt) }
  | Some context ->
      let ratio = context /. prompt in
      let read = round_half_up (billed.cache_read *. ratio) in
      let write =
        min (context -. read) (round_half_up (billed.cache_write *. ratio))
      in
      {
        billed with
        input = max 0. (context -. read -. write);
        cache_read = read;
        cache_write = write;
      }

let record usage costs =
  let billed = tokens usage in
  let context_tokens = Option.map (fun v -> safe (Some v)) usage.context_tokens in
  {
    tokens = context_sized_tokens billed context_tokens;
    cost =
      (match (usage.cost_source, usage.cost_usd) with
       | Some "provider", Some usd -> usd
       | _ -> calculate_cost costs billed context_tokens);
  }

let add a b =
  {
    cost = a.cost +. b.cost;
    tokens =
      {
        Message.input = a.tokens.input +. b.tokens.input;
        output = a.tokens.output +. b.tokens.output;
        reasoning = a.tokens.reasoning +. b.tokens.reasoning;
        cache_read = a.tokens.cache_read +. b.tokens.cache_read;
        cache_write = a.tokens.cache_write +. b.tokens.cache_write;
      };
  }
