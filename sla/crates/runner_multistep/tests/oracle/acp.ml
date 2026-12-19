type terminal = Succeeded | Interrupted | Failed

let stop_reason ~terminal ?finish ?error () =
  if terminal = Interrupted || error = Some "aborted" then "cancelled"
  else if finish = Some "length" then "max_tokens"
  else if finish = Some "content-filter"
          || error = Some "provider.content-filter"
  then "refusal"
  else "end_turn"
