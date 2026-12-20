(* Mirror stub for lib/provider_anthropic.ml: the surface
   provider_bedrock touches (fit_thinking_budget,
   supports_thinking_block_binding, thinking_binding_beta)
   verbatim, with Effort_updates.claude_version inlined
   verbatim. The request type is scripted: [body] returns the
   scripted body so Vertex.messages_body's transform is what
   the differential exercises. *)

let min_thinking_budget = 1_024

let fit_thinking_budget budget max_tokens =
  if float_of_int budget <= float_of_int max_tokens /. 2. then budget
  else max min_thinking_budget (max_tokens / 2)

let claude_version id =
  let id = String.lowercase_ascii id in
  let n = String.length id in
  let is_digit c = c >= '0' && c <= '9' in
  let is_alpha c = c >= 'a' && c <= 'z' in
  let starts_at i prefix =
    let m = String.length prefix in
    i + m <= n && String.sub id i m = prefix
  in
  let rec scan i =
    if i >= n then None
    else if
      (i = 0 || id.[i - 1] = '.' || id.[i - 1] = '/')
      && starts_at i "claude-"
    then (
      let j = ref (i + 7) in
      while !j < n && is_alpha id.[!j] do
        incr j
      done;
      if !j = i + 7 || !j >= n || id.[!j] <> '-' then scan (i + 1)
      else
        let family = String.sub id (i + 7) (!j - i - 7) in
        let k = ref (!j + 1) in
        while !k < n && is_digit id.[!k] do
          incr k
        done;
        if !k = !j + 1 then scan (i + 1)
        else
          let major =
            int_of_string (String.sub id (!j + 1) (!k - !j - 1))
          in
          let minor, after =
            if !k < n && (id.[!k] = '.' || id.[!k] = '-') then
              let m = ref (!k + 1) in
              while !m < n && is_digit id.[!m] && !m - !k <= 2 do
                incr m
              done;
              if !m > !k + 1 && (!m >= n || id.[!m] = '-' || id.[!m] = ':' || id.[!m] = '@')
              then
                ( int_of_string (String.sub id (!k + 1) (!m - !k - 1)),
                  !m )
              else (0, !k)
            else (0, !k)
          in
          if after >= n || id.[after] = '-' || id.[after] = ':' || id.[after] = '@'
          then Some (family, major, minor)
          else scan (i + 1))
    else scan (i + 1)
  in
  scan 0

let supports_thinking_block_binding ?capability model =
  match capability with
  | Some value -> value
  | None -> (
      match claude_version model with
      | Some (_, major, minor) -> major > 5 || (major = 5 && minor >= 1)
      | None -> false)

let thinking_binding_beta = "thinking-binding-controls-2026-08-01"

type request = { scripted_body : Message.json }

let body request = request.scripted_body
