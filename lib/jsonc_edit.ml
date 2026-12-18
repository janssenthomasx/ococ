(* JSONC in-place edits, mirroring jsonc-parser modify/applyEdits as
   used by plugin add/remove (cli handlers/plugin/{add,remove}.ts)
   and mcp add: only the edited value's span is replaced, so
   comments and formatting elsewhere in the document survive.
   The replacement value is formatted with tabSize 2 / insertSpaces
   at the property's depth, matching the probed v2.5.1 output:
   a top-level "plugins" array renders entries at 4 spaces and the
   closing bracket at 2. *)

let is_ws = function ' ' | '\t' | '\n' | '\r' -> true | _ -> false

let rec skip_ws_comments text i =
  let n = String.length text in
  if i >= n then i
  else if is_ws text.[i] then skip_ws_comments text (i + 1)
  else if i + 1 < n && text.[i] = '/' && text.[i + 1] = '/' then
    let rec eol j =
      if j >= n || text.[j] = '\n' then j else eol (j + 1)
    in
    skip_ws_comments text (eol i)
  else if i + 1 < n && text.[i] = '/' && text.[i + 1] = '*' then
    let rec close j =
      if j + 1 >= n then n
      else if text.[j] = '*' && text.[j + 1] = '/' then j + 2
      else close (j + 1)
    in
    skip_ws_comments text (close (i + 2))
  else i

(* Scan a JSON string starting at the quote; returns the decoded
   value (escapes kept simple: config keys are plain) and the index
   just past the closing quote. *)
let scan_string text i =
  let n = String.length text in
  if i >= n || text.[i] <> '"' then None
  else
    let buf = Buffer.create 16 in
    let rec go j =
      if j >= n then None
      else
        match text.[j] with
        | '"' -> Some (Buffer.contents buf, j + 1)
        | '\\' when j + 1 < n ->
            Buffer.add_char buf text.[j + 1];
            go (j + 2)
        | c ->
            Buffer.add_char buf c;
            go (j + 1)
    in
    go (i + 1)

(* End index (exclusive) of the value starting at [i]. *)
let scan_value text i =
  let n = String.length text in
  let i = skip_ws_comments text i in
  if i >= n then n
  else
    match text.[i] with
    | '"' -> (
        match scan_string text i with Some (_, j) -> j | None -> n)
    | '{' | '[' ->
        let close = if text.[i] = '{' then '}' else ']' in
        let rec go j depth =
          if j >= n then n
          else
            let j = skip_ws_comments text j in
            if j >= n then n
            else
              match text.[j] with
              | '"' -> (
                  match scan_string text j with
                  | Some (_, k) -> go k depth
                  | None -> n)
              | '{' | '[' -> go (j + 1) (depth + 1)
              | c when c = close ->
                  if depth = 1 then j + 1 else go (j + 1) (depth - 1)
              | '}' | ']' -> go (j + 1) (depth - 1)
              | _ -> go (j + 1) depth
        in
        go (i + 1) 1
    | _ ->
        let rec go j =
          if j >= n then n
          else
            match text.[j] with
            | ',' | '}' | ']' -> j
            | c when is_ws c -> j
            | _ -> go (j + 1)
        in
        go i

type property = {
  value_start : int;
  value_end : int;
  (* index of the object's closing brace *)
  object_end : int;
  (* whether the object has any property, and whether the last
     property ends with a comma (trailing comma present) *)
  has_properties : bool;
  trailing_comma : bool;
}

(* Find [key] in the object whose '{' is at or after [start]
   (skipping whitespace/comments). *)
let find_property text start key =
  let n = String.length text in
  let i = skip_ws_comments text start in
  if i >= n || text.[i] <> '{' then None
  else
    let rec go j found has_properties trailing_comma =
      let j = skip_ws_comments text j in
      if j >= n then None
      else if text.[j] = '}' then
        Some
          ( found,
            {
              value_start = j;
              value_end = j;
              object_end = j;
              has_properties;
              trailing_comma;
            } )
      else
        match scan_string text j with
        | None -> None
        | Some (name, after_name) ->
            let colon = skip_ws_comments text after_name in
            if colon >= n || text.[colon] <> ':' then None
            else
              let value_start = skip_ws_comments text (colon + 1) in
              let value_end = scan_value text value_start in
              let found =
                if name = key then Some (value_start, value_end) else found
              in
              let after = skip_ws_comments text value_end in
              if after < n && text.[after] = ',' then
                (* A comma directly before '}' is a trailing comma. *)
                let next = skip_ws_comments text (after + 1) in
                go (after + 1) found true
                  (next < n && text.[next] = '}')
              else go after found true false
    in
    go (i + 1) None false false

let indent depth = String.make (depth * 2) ' '

(* Format [value] as jsonc-parser does with tabSize 2 at [depth]
   (the property's nesting depth, top level = 1). *)
let rec format_value depth = function
  | Json.Array [] -> "[]"
  | Json.Array items ->
      "[\n"
      ^ String.concat ",\n"
          (List.map
             (fun item -> indent (depth + 1) ^ format_value (depth + 1) item)
             items)
      ^ "\n" ^ indent depth ^ "]"
  | Json.Object [] -> "{}"
  | Json.Object fields ->
      "{\n"
      ^ String.concat ",\n"
          (List.map
             (fun (key, value) ->
               indent (depth + 1)
               ^ Json.to_string (Json.String key)
               ^ ": " ^ format_value (depth + 1) value)
             fields)
      ^ "\n" ^ indent depth ^ "}"
  | value -> Json.to_string value

let replace_span text start stop replacement =
  String.sub text 0 start ^ replacement
  ^ String.sub text stop (String.length text - stop)

(* modify(text, path, value, {formattingOptions:{tabSize:2,
   insertSpaces:true}}): set the value at [path], creating missing
   intermediate objects. [None] when the document is not an object
   the scanner can walk. *)
let modify text path value =
  let rec go text start depth = function
    | [] -> None
    | [ key ] -> (
        match find_property text start key with
        | None -> None
        | Some (Some (value_start, value_end), _) ->
            Some
              (replace_span text value_start value_end
                 (format_value depth value))
        | Some (None, info) ->
            let property =
              Json.to_string (Json.String key)
              ^ ": " ^ format_value depth value
            in
            if not info.has_properties then
              (* {} or { /* comment */ }: insert on its own line. *)
              let insertion =
                "\n" ^ indent depth ^ property ^ "\n" ^ indent (depth - 1)
              in
              Some
                (replace_span text info.object_end info.object_end insertion)
            else if info.trailing_comma then
              let insertion = "\n" ^ indent depth ^ property ^ ",\n" in
              (* Insert just before the closing brace, after the
                 trailing comma's line. *)
              Some
                (replace_span text info.object_end info.object_end
                   (String.sub insertion 0 (String.length insertion - 1)
                   ^ indent (depth - 1)))
            else
              let insertion = ",\n" ^ indent depth ^ property ^ "\n" in
              Some
                (replace_span text info.object_end info.object_end
                   (insertion ^ indent (depth - 1))))
    | key :: rest -> (
        match find_property text start key with
        | None -> None
        | Some (Some (value_start, value_end), _)
          when text.[value_start] <> '{' ->
            (* jsonc-parser modify replaces a non-object intermediate
               with the nested object the path needs. *)
            let rec nest = function
              | [] -> value
              | k :: ks -> Json.Object [ (k, nest ks) ]
            in
            Some
              (replace_span text value_start value_end
                 (format_value depth (nest rest)))
        | Some (Some (value_start, _), _) -> go text value_start (depth + 1) rest
        | Some (None, _) ->
            (* Create the intermediate object whole. *)
            let rec nest = function
              | [] -> value
              | k :: ks -> Json.Object [ (k, nest ks) ]
            in
            let nested = nest rest in
            (match find_property text start key with
             | Some (None, info) ->
                 let property =
                   Json.to_string (Json.String key)
                   ^ ": " ^ format_value depth nested
                 in
                 if not info.has_properties then
                   Some
                     (replace_span text info.object_end info.object_end
                        ("\n" ^ indent depth ^ property ^ "\n"
                        ^ indent (depth - 1)))
                 else if info.trailing_comma then
                   Some
                     (replace_span text info.object_end info.object_end
                        ("\n" ^ indent depth ^ property ^ ",\n"
                        ^ indent (depth - 1)))
                 else
                   Some
                     (replace_span text info.object_end info.object_end
                        (",\n" ^ indent depth ^ property ^ "\n"
                        ^ indent (depth - 1)))
             | _ -> None))
  in
  go text 0 1 path

(* Key/value span of [key] in the object at [start]; a repeated key
   keeps its last occurrence, matching JS object semantics. *)
let find_property_span text start key =
  let n = String.length text in
  let i = skip_ws_comments text start in
  if i >= n || text.[i] <> '{' then None
  else
    let rec go j found =
      let j = skip_ws_comments text j in
      if j >= n then None
      else if text.[j] = '}' then Some found
      else
        match scan_string text j with
        | None -> None
        | Some (name, after_name) -> (
            let colon = skip_ws_comments text after_name in
            if colon >= n || text.[colon] <> ':' then None
            else
              let value_start = skip_ws_comments text (colon + 1) in
              let value_end = scan_value text value_start in
              let found =
                if name = key then Some (j, value_start, value_end)
                else found
              in
              let after = skip_ws_comments text value_end in
              if after < n && text.[after] = ',' then
                go (after + 1) found
              else go after found)
    in
    go (i + 1) None

(* modify(text, path, undefined): delete the property at [path].
   An absent property (or a non-object intermediate, which cannot
   hold it) leaves the text unchanged; [None] only when the scanner
   cannot walk the document. The property's whole line goes when it
   sits alone on one, so clearing a block prunes back cleanly;
   comments elsewhere survive. *)
let remove text path =
  let n = String.length text in
  let line_start index =
    let rec go i =
      if i <= 0 then 0
      else if text.[i - 1] = '\n' then i
      else go (i - 1)
    in
    go index
  in
  let blank_to_newline index =
    let rec go i =
      if i >= n then Some i
      else if text.[i] = '\n' then Some (i + 1)
      else if text.[i] = ' ' || text.[i] = '\t' || text.[i] = '\r' then
        go (i + 1)
      else None
    in
    go index
  in
  let delete_span key_start value_end =
    let start_of_line = line_start key_start in
    let alone_on_line =
      let rec go i =
        i >= key_start || ((text.[i] = ' ' || text.[i] = '\t') && go (i + 1))
      in
      go start_of_line
    in
    let after = skip_ws_comments text value_end in
    if after < n && text.[after] = ',' then
      match (alone_on_line, blank_to_newline (after + 1)) with
      | true, Some line_end -> replace_span text start_of_line line_end ""
      | _ -> replace_span text key_start (after + 1) ""
    else
      (* Last property: take the preceding comma with it. *)
      let rec preceding_comma i =
        if i < 0 then None
        else if is_ws text.[i] then preceding_comma (i - 1)
        else if text.[i] = ',' then Some i
        else None
      in
      match preceding_comma (key_start - 1) with
      | Some comma -> replace_span text comma value_end ""
      | None -> (
          match (alone_on_line, blank_to_newline value_end) with
          | true, Some line_end ->
              replace_span text start_of_line line_end ""
          | _ -> replace_span text key_start value_end "")
  in
  let rec go start = function
    | [] -> None
    | [ key ] -> (
        match find_property_span text start key with
        | None -> None
        | Some None -> Some text
        | Some (Some (key_start, _, value_end)) ->
            Some (delete_span key_start value_end))
    | key :: rest -> (
        match find_property_span text start key with
        | None -> None
        | Some None -> Some text
        | Some (Some (_, value_start, _)) ->
            if text.[value_start] = '{' then go value_start rest
            else Some text)
  in
  go 0 path
