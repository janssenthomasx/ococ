(* Oracle dependency copy: lib/ai_core.ml is 3060 lines with
   heavy module dependencies (Message, Media, Unix, ...);
   decision.ml uses only Ai_core.trim_base_url and
   Ai_core.apply_query, so those two pure entry points
   (plus encode_uri_component, which apply_query calls)
   are copied verbatim from lib/ai_core.ml lines 867-886
   and 908-960. Nothing else of Ai_core is exercised. *)

let trim_base_url value =
  let len = ref (String.length value) in
  while !len > 0 && value.[!len - 1] = '/' do
    decr len
  done;
  String.sub value 0 !len

let encode_uri_component value =
  let buf = Buffer.create (String.length value) in
  String.iter
    (fun c ->
      if
        (c >= 'A' && c <= 'Z')
        || (c >= 'a' && c <= 'z')
        || (c >= '0' && c <= '9')
        || String.contains "-_.!~*'()" c
      then Buffer.add_char buf c
      else Buffer.add_string buf (Printf.sprintf "%%%02X" (Char.code c)))
    value;
  Buffer.contents buf

let apply_query url query =
  if query = [] then url
  else
    let base, existing =
      match String.index_opt url '?' with
      | Some i ->
          ( String.sub url 0 i,
            String.sub url (i + 1) (String.length url - i - 1)
            |> String.split_on_char '&'
            |> List.filter (fun part -> part <> "")
            |> List.map (fun part ->
                   match String.index_opt part '=' with
                   | Some eq ->
                       ( String.sub part 0 eq,
                         String.sub part (eq + 1)
                           (String.length part - eq - 1) )
                   | None -> (part, "")) )
      | None -> (url, [])
    in
    let params = ref existing in
    List.iter
      (fun (key, values) ->
        let encoded_key = encode_uri_component key in
        let first_index =
          let rec find i = function
            | [] -> None
            | (k, _) :: _ when k = encoded_key -> Some i
            | _ :: rest -> find (i + 1) rest
          in
          find 0 !params
        in
        let kept =
          List.filter (fun (k, _) -> k <> encoded_key) !params
        in
        let additions =
          List.map
            (fun value -> (encoded_key, encode_uri_component value))
            values
        in
        params :=
          match first_index with
          | None -> kept @ additions
          | Some index ->
              let rec insert i = function
                | [] -> additions
                | items when i = index -> additions @ items
                | item :: rest -> item :: insert (i + 1) rest
              in
              insert 0 kept)
      query;
    base ^ "?"
    ^ String.concat "&"
        (List.map (fun (k, v) -> k ^ "=" ^ v) !params)
