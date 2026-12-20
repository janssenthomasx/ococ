(* Stub Mcp_wiring: sanitize_command_part / prompt_command_name /
   parse_arguments verbatim from lib/mcp_wiring.ml. *)

let sanitize_command_part value =
  String.map
    (fun c ->
      if
        (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9')
        || c = '_' || c = '-'
      then c
      else '_')
    value

let prompt_command_name (prompt : Mcp.prompt) =
  sanitize_command_part prompt.server ^ ":"
  ^ sanitize_command_part prompt.name

let parse_arguments input =
  let length = String.length input in
  let is_space c = c = ' ' || c = '\t' || c = '\n' || c = '\r' in
  let image_placeholder start =
    let prefix = "[image" in
    let rec matches index =
      index >= String.length prefix
      || (start + index < length
          && Char.lowercase_ascii input.[start + index] = prefix.[index]
          && matches (index + 1))
    in
    if not (matches 0) then None
    else
      let index = ref (start + String.length prefix) in
      let spaces = ref 0 in
      while !index < length && is_space input.[!index] do
        incr spaces;
        incr index
      done;
      let digits = ref 0 in
      while
        !index < length && input.[!index] >= '0' && input.[!index] <= '9'
      do
        incr digits;
        incr index
      done;
      if !spaces > 0 && !digits > 0 && !index < length && input.[!index] = ']'
      then Some (!index + 1)
      else None
  in
  let trim_quotes token =
    let length = String.length token in
    let start = if length > 0 && (token.[0] = '"' || token.[0] = '\'') then 1 else 0 in
    let stop =
      if length > start && (token.[length - 1] = '"' || token.[length - 1] = '\'')
      then length - 1
      else length
    in
    String.sub token start (stop - start)
  in
  let rec scan index acc =
    if index >= length then List.rev acc
    else if is_space input.[index] then scan (index + 1) acc
    else
      match image_placeholder index with
      | Some stop ->
          scan stop (trim_quotes (String.sub input index (stop - index)) :: acc)
      | None ->
          let stop =
            if input.[index] = '"' || input.[index] = '\'' then
              let quote = input.[index] in
              let rec close j =
                if j >= length then length
                else if input.[j] = quote then j + 1
                else close (j + 1)
              in
              close (index + 1)
            else
              let rec word j =
                if j >= length || is_space input.[j] || input.[j] = '"'
                   || input.[j] = '\''
                then j
                else word (j + 1)
              in
              word index
          in
          scan stop (trim_quotes (String.sub input index (stop - index)) :: acc)
  in
  scan 0 []
