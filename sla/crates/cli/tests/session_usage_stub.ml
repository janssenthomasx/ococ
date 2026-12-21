type cost = { tier_context_size : float option; input : float; output : float; cache_read : float; cache_write : float }
type usage = { non_cached_input_tokens : float option; cache_read_input_tokens : float option; cache_write_input_tokens : float option; output_tokens : float option; reasoning_tokens : float option; context_tokens : float option; cost_usd : float option; cost_source : string option; native : (string * Message.json) list }
type recorded = { tokens : Message.tokens; cost : float option }
let record _usage _costs = { tokens = { Message.input=0.; output=0.; reasoning=0.; cache_read=0.; cache_write=0. }; cost=None }
