type protocol =
  | Openai_responses
  | Open_responses
  | Anthropic_messages
  | Mantle_messages
  | Wrapped_messages

let show_protocol = function
  | Openai_responses -> "openai_responses"
  | Open_responses -> "open_responses"
  | Anthropic_messages -> "anthropic_messages"
  | Mantle_messages -> "mantle_messages"
  | Wrapped_messages -> "wrapped_messages"
