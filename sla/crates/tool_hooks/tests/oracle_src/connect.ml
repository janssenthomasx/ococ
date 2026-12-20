let console_default_server = "https://opencode.ai/console"
let normalize_server input =
  let fail message =
    Error (Printf.sprintf "Invalid OpenCode server URL: %s" message)
  in
  let scheme_end =
    let rec find i =
      if i + 2 >= String.length input then None
      else if String.sub input i 3 = "://" then Some i
      else find (i + 1)
    in
    find 0
  in
  match scheme_end with
  | None -> fail "Invalid URL"
  | Some index ->
      let scheme = String.sub input 0 index in
      if scheme <> "http" && scheme <> "https" then
        fail "expected HTTP(S)"
      else
        let rest =
          String.sub input (index + 3) (String.length input - index - 3)
        in
        let authority, path =
          match String.index_opt rest '/' with
          | Some slash ->
              ( String.sub rest 0 slash,
                String.sub rest slash (String.length rest - slash) )
          | None -> (rest, "")
        in
        if authority = "" then fail "Invalid URL"
        else
          let path =
            let len = ref (String.length path) in
            while !len > 0 && path.[!len - 1] = '/' do
              decr len
            done;
            String.sub path 0 !len
          in
          Ok (scheme ^ "://" ^ authority ^ path)

(* ConsoleAccess.server: metadata.server or default; the retired
   console.opencode.ai host maps onto the default server. *)
let console_server metadata =
  let server =
    match List.assoc_opt "server" metadata with
    | Some (Json.String value) -> value
    | _ -> console_default_server
  in
  let legacy = "https://console.opencode.ai" in
  if
    String.length server >= String.length legacy
    && String.sub server 0 (String.length legacy) = legacy
    && (String.length server = String.length legacy
       || server.[String.length legacy] = '/')
  then
    console_default_server
    ^ String.sub server (String.length legacy)
        (String.length server - String.length legacy)
  else server
