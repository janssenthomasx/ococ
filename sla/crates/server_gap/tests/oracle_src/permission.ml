(* Face: Permission wildcard + request surface. *)
type source = { message_id : string; id : string }
type request = { id : string; session_id : string; action : string; resources : string list; save : string list option; source : source option; message : string option; required : bool; metadata : (string * string) list; metadata_json : (string * Message.json) list option; files : Message.json option }
let normalize_slashes s = String.map (fun c -> if c = '\\' then '/' else c) s
let code_units s = List.init (String.length s) (fun i -> Char.code s.[i])
type token = Lit of int | Star | Question
let tokens_of_pattern pattern =
  let n = String.length pattern in
  let rec go i acc =
    if i >= n then List.rev acc
    else match pattern.[i] with
      | '*' -> go (i + 1) (Star :: acc)
      | '?' -> go (i + 1) (Question :: acc)
      | '\\' when i + 1 < n -> go (i + 2) (Lit (Char.code pattern.[i+1]) :: acc)
      | c -> go (i + 1) (Lit (Char.code c) :: acc) in
  Array.of_list (go 0 [])
let match_tokens ~ignore_case tokens input =
  let input = Array.of_list input in
  let fold c = if ignore_case && c >= 65 && c <= 90 then c + 32 else c in
  let tn = Array.length tokens and inp_n = Array.length input in
  let rec go ti ii =
    if ti >= tn then ii >= inp_n
    else match tokens.(ti) with
      | Star ->
          let rec try_from k = if k > inp_n then false else go (ti + 1) k || try_from (k + 1) in
          try_from ii
      | Question -> ii < inp_n && go (ti + 1) (ii + 1)
      | Lit c -> ii < inp_n && fold input.(ii) = fold c && go (ti + 1) (ii + 1) in
  go 0 0
let wildcard_match ?(ignore_case = false) input pattern =
  let input = code_units (normalize_slashes input) in
  let pattern = normalize_slashes pattern in
  let len = String.length pattern in
  if len >= 2 && pattern.[len - 2] = ' ' && pattern.[len - 1] = '*' then
    let prefix = String.sub pattern 0 (len - 2) in
    match_tokens ~ignore_case (tokens_of_pattern prefix) input
    || match_tokens ~ignore_case (Array.append (tokens_of_pattern prefix) [| Lit (Char.code ' '); Star |]) input
  else match_tokens ~ignore_case (tokens_of_pattern pattern) input
let pending : request list ref = ref []
let register_pending request = pending := !pending @ [ request ]
let pending_requests () = !pending
let rec json_of_message (m : Message.json) : Json.t =
  match m with
  | Message.Null -> Json.Null
  | Message.Bool b -> Json.Bool b
  | Message.Int n -> Json.Number (string_of_int n)
  | Message.Float f -> Json.Number (string_of_float f)
  | Message.String s -> Json.String s
  | Message.Array items -> Json.Array (List.map json_of_message items)
  | Message.Object fields -> Json.Object (List.map (fun (k, v) -> (k, json_of_message v)) fields)
let metadata_json_fields entries = List.map (fun (k, v) -> (k, json_of_message v)) entries
let metadata_json_of_request request =
  (match request.metadata_json with
   | Some entries -> metadata_json_fields entries
   | None ->
       List.map (fun (key, value) -> (key, if request.action = "webfetch" && key = "timeout" && float_of_string_opt value <> None then Json.Number value else Json.String value)) request.metadata)
  @ (match request.files with Some files -> [ ("files", json_of_message files) ] | None -> [])
