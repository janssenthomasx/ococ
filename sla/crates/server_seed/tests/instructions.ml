(* Stub Instructions: yaml/frontmatter section extracted verbatim
   from lib/instructions.ml (lines 620-1730) plus the skill type. *)

type skill = {
  id : string;
  name : string;
  description : string option;
  autoinvoke : bool option;
  path : string;
  content : string;
  files : (string * string) list;
  origin_server : string option;
}

(* --- frontmatter (gray-matter YAML subset, config/markdown.ts) ---
   Valid YAML flow collections parse as collections; a leading bracketed
   or braced tag with trailing text, and unquoted-colon values, recover
   as plain strings (the sanitize fallback); unclosed or mismatched
   flow collections are unparseable. *)

type yaml_value =
  | YString of string
  | YBool of bool
  | YNumber of float
  | YNull
  | YList of yaml_value list
  | YMap of (string * yaml_value) list
  | YOther
  | YInvalid

let trim = String.trim

let yaml_unquote value =
  if
    String.length value >= 2
    && value.[0] = '"'
    && value.[String.length value - 1] = '"'
  then
    Some
      (try Scanf.unescaped (String.sub value 1 (String.length value - 2))
       with _ -> String.sub value 1 (String.length value - 2))
  else if
    String.length value >= 2
    && value.[0] = '\''
    && value.[String.length value - 1] = '\''
  then
    let inner = String.sub value 1 (String.length value - 2) in
    let buffer = Buffer.create (String.length inner) in
    let rec go index =
      if index < String.length inner then
        if
          inner.[index] = '\''
          && index + 1 < String.length inner
          && inner.[index + 1] = '\''
        then begin
          Buffer.add_char buffer '\'';
          go (index + 2)
        end
        else begin
          Buffer.add_char buffer inner.[index];
          go (index + 1)
        end
    in
    go 0;
    Some (Buffer.contents buffer)
  else None


(* js-yaml 3 (gray-matter's parser) plain-scalar resolution: YAML 1.1
   booleans, nulls, hex/octal/binary/sexagesimal numbers, .inf/.nan,
   underscores, and timestamps (which js-yaml returns as Dates, here
   their ISO string form). Anchors/aliases are scoped to one document;
   [parse_markdown] resets the table. *)
let yaml_anchors : (string, yaml_value) Hashtbl.t = Hashtbl.create 16

let yaml_is_digit c = c >= '0' && c <= '9'

let yaml_number raw =
  let text = String.concat "" (String.split_on_char '_' raw) in
  let sign, body =
    if String.length text > 1 && text.[0] = '-' then
      (-1., String.sub text 1 (String.length text - 1))
    else if String.length text > 1 && text.[0] = '+' then
      (1., String.sub text 1 (String.length text - 1))
    else (1., text)
  in
  let digits_ok base body =
    body <> ""
    && String.for_all
         (fun c ->
           yaml_is_digit c
           || (base = 16
               && ((c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F'))))
         body
    && String.for_all
         (fun c -> (not (yaml_is_digit c)) || Char.code c - 48 < base)
         body
  in
  let of_base base body =
    if digits_ok base body then
      Some
        (sign
        *. String.fold_left
             (fun acc c ->
               let digit =
                 if yaml_is_digit c then Char.code c - 48
                 else if c >= 'a' then Char.code c - 87
                 else Char.code c - 55
               in
               (acc *. float_of_int base) +. float_of_int digit)
             0. body)
    else None
  in
  let starts prefix =
    String.length body > String.length prefix
    && String.sub body 0 (String.length prefix) = prefix
  in
  if body = ".inf" || body = ".Inf" || body = ".INF" then
    Some (sign *. infinity)
  else if starts "0x" then
    of_base 16 (String.sub body 2 (String.length body - 2))
  else if starts "0o" then
    of_base 8 (String.sub body 2 (String.length body - 2))
  else if starts "0b" then
    of_base 2 (String.sub body 2 (String.length body - 2))
  else if
    String.length body > 1 && body.[0] = '0'
    && String.for_all yaml_is_digit body
  then of_base 8 body
  else if String.contains body ':' then
    (* Sexagesimal: 1:30, 1:2:3.5 *)
    let parts = String.split_on_char ':' body in
    if
      List.length parts >= 2
      && List.for_all
           (fun part ->
             part <> ""
             && String.for_all (fun c -> yaml_is_digit c || c = '.') part)
           parts
    then
      Some
        (sign
        *. List.fold_left
             (fun acc part -> (acc *. 60.) +. float_of_string part)
             0. parts)
    else None
  else
    match float_of_string_opt text with
    | Some number
      when String.exists (fun c -> yaml_is_digit c || c = '.') text
           && String.for_all
                (fun c ->
                  yaml_is_digit c
                  || List.mem c [ '.'; '-'; '+'; 'e'; 'E' ])
                text ->
        Some number
    | _ -> None

let yaml_timestamp raw =
  let length = String.length raw in
  let digit_at i = i < length && yaml_is_digit raw.[i] in
  if
    length >= 10 && digit_at 0 && digit_at 1 && digit_at 2 && digit_at 3
    && raw.[4] = '-' && digit_at 5 && digit_at 6 && raw.[7] = '-'
    && digit_at 8 && digit_at 9
  then
    let date = String.sub raw 0 10 in
    if length = 10 then Some (date ^ "T00:00:00.000Z")
    else if
      (raw.[10] = 'T' || raw.[10] = 't' || raw.[10] = ' ')
      && digit_at 11 && digit_at 12 && length > 13 && raw.[13] = ':'
    then
      let time = String.sub raw 11 (length - 11) in
      let time =
        if String.length time = 5 then time ^ ":00" else time
      in
      let time =
        if
          String.length time = 8
          || (String.length time > 8 && time.[8] = '.')
        then
          if String.contains time 'Z' || String.contains time '+' then time
          else if String.length time = 8 then time ^ ".000Z"
          else time
        else time
      in
      Some (date ^ "T" ^ time)
    else None
  else None

let yaml_resolve_plain raw =
  if raw = "" || raw = "~" || List.mem raw [ "null"; "Null"; "NULL" ] then
    YNull
  else if
    List.mem raw
      [
        "true"; "True"; "TRUE"; "yes"; "Yes"; "YES"; "on"; "On"; "ON"; "y";
        "Y";
      ]
  then YBool true
  else if
    List.mem raw
      [
        "false"; "False"; "FALSE"; "no"; "No"; "NO"; "off"; "Off"; "OFF";
        "n"; "N";
      ]
  then YBool false
  else if List.mem raw [ ".nan"; ".NaN"; ".NAN" ] then YNumber nan
  else
    match yaml_timestamp raw with
    | Some iso -> YString iso
    | None -> (
        match yaml_number raw with
        | Some number -> YNumber number
        | None -> YString raw)

(* Split a leading anchor (&name) or tag (!!str, !custom) off a value.
   Returns the anchor, the tag, and the remaining text. *)
let yaml_split_prefix raw =
  let rec go anchor tag text =
    let text = trim text in
    if text <> "" && (text.[0] = '&' || text.[0] = '!') then
      let stop =
        let rec find i =
          if i >= String.length text then i
          else if List.mem text.[i] [ ' '; '\t'; '\n'; '['; '{'; ','; ']' ]
          then i
          else find (i + 1)
        in
        find 1
      in
      let token = String.sub text 0 stop in
      let rest = trim (String.sub text stop (String.length text - stop)) in
      if text.[0] = '&' then
        go (Some (String.sub token 1 (String.length token - 1))) tag rest
      else go anchor (Some token) rest
    else (anchor, tag, text)
  in
  go None None raw

let yaml_apply_tag tag value =
  match (tag, value) with
  | Some ("!!str" | "!<tag:yaml.org,2002:str>"), YString _ -> value
  | Some ("!!str" | "!<tag:yaml.org,2002:str>"), YBool b ->
      YString (string_of_bool b)
  | Some ("!!str" | "!<tag:yaml.org,2002:str>"), YNumber n ->
      YString
        (if Float.is_integer n then string_of_int (int_of_float n)
         else Printf.sprintf "%g" n)
  | Some ("!!str" | "!<tag:yaml.org,2002:str>"), YNull -> YString "null"
  | Some ("!!int" | "!!float"), YString text -> (
      match yaml_number text with
      | Some number -> YNumber number
      | None -> YInvalid)
  | Some "!!bool", YString text -> (
      match yaml_resolve_plain text with
      | YBool _ as value -> value
      | _ -> YInvalid)
  | Some "!!null", _ -> YNull
  | _ -> value

(* Merge-key (<<) expansion and duplicate-key rejection, js-yaml
   semantics: merged entries fill only keys not set explicitly, later
   merge sources lose to earlier ones, and a duplicated explicit key
   is a parse error. Returns [None] on duplicates. *)
let yaml_finish_map entries =
  let explicit = List.filter (fun (key, _) -> key <> "<<") entries in
  let rec duplicates seen = function
    | [] -> false
    | (key, _) :: rest -> List.mem key seen || duplicates (key :: seen) rest
  in
  if duplicates [] explicit then None
  else
    let merged =
      List.concat_map
        (fun (key, value) ->
          if key <> "<<" then []
          else
            match value with
            | YMap fields -> fields
            | YList items ->
                List.concat_map
                  (function YMap fields -> fields | _ -> [])
                  items
            | _ -> [])
        entries
    in
    let filled =
      List.filter
        (fun (key, _) -> not (List.mem_assoc key explicit))
        merged
      |> List.fold_left
           (fun acc ((key, _) as entry) ->
             if List.mem_assoc key acc then acc else acc @ [ entry ])
           []
    in
    Some (YMap (explicit @ filled))

(* Flow collection parser over one (possibly multi-line joined) value.
   Returns the value and the unconsumed rest, or [None] when the
   collection is unclosed or mismatched. *)
let parse_flow text =
  let length = String.length text in
  let pos = ref 0 in
  let skip_space () =
    let rec go () =
      if !pos < length then
        match text.[!pos] with
        | ' ' | '\t' | '\n' | '\r' ->
            incr pos;
            go ()
        | '#' ->
            while !pos < length && text.[!pos] <> '\n' do
              incr pos
            done;
            go ()
        | _ -> ()
    in
    go ()
  in
  let quoted () =
    let quote = text.[!pos] in
    incr pos;
    let buffer = Buffer.create 16 in
    let rec go () =
      if !pos >= length then None
      else
        let c = text.[!pos] in
        if quote = '"' && c = '\\' && !pos + 1 < length then begin
          Buffer.add_char buffer c;
          Buffer.add_char buffer text.[!pos + 1];
          pos := !pos + 2;
          go ()
        end
        else if c = quote then
          if quote = '\'' && !pos + 1 < length && text.[!pos + 1] = '\'' then begin
            Buffer.add_string buffer "''";
            pos := !pos + 2;
            go ()
          end
          else begin
            incr pos;
            Some (Buffer.contents buffer)
          end
        else begin
          Buffer.add_char buffer c;
          incr pos;
          go ()
        end
    in
    match go () with
    | None -> None
    | Some raw -> (
        match yaml_unquote (String.make 1 quote ^ raw ^ String.make 1 quote) with
        | Some value -> Some value
        | None -> Some raw)
  in
  let plain stop_chars =
    let start = !pos in
    while
      !pos < length
      && (not (String.contains stop_chars text.[!pos]))
      && not
           (text.[!pos] = '#'
           && !pos > start
           && (text.[!pos - 1] = ' ' || text.[!pos - 1] = '\t'))
    do
      incr pos
    done;
    trim (String.sub text start (!pos - start))
  in
  let rec value () =
    skip_space ();
    if !pos >= length then None
    else if text.[!pos] = '*' then begin
      incr pos;
      let start = !pos in
      while
        !pos < length
        && not (String.contains " \t\n,]}" text.[!pos])
      do
        incr pos
      done;
      Hashtbl.find_opt yaml_anchors
        (String.sub text start (!pos - start))
    end
    else if text.[!pos] = '&' || text.[!pos] = '!' then begin
      let start = !pos in
      while
        !pos < length
        && not (String.contains " \t\n[{,]}" text.[!pos])
      do
        incr pos
      done;
      let token = String.sub text start (!pos - start) in
      match value () with
      | None -> None
      | Some parsed ->
          let parsed =
            if token.[0] = '!' then yaml_apply_tag (Some token) parsed
            else parsed
          in
          if token.[0] = '&' then
            Hashtbl.replace yaml_anchors
              (String.sub token 1 (String.length token - 1))
              parsed;
          Some parsed
    end
    else
      match text.[!pos] with
      | '[' -> sequence ()
      | '{' -> mapping ()
      | ('"' | '\'') as _quote -> (
          match quoted () with
          | Some text_value -> Some (YString text_value)
          | None -> None)
      | _ -> Some (yaml_plain (plain ",]}:"))
  and sequence () =
    incr pos;
    skip_space ();
    if !pos < length && text.[!pos] = ']' then begin
      incr pos;
      Some (YList [])
    end
    else
      let rec items acc =
        match value () with
        | None -> None
        | Some item -> (
            skip_space ();
            if !pos >= length then None
            else
              match text.[!pos] with
              | ',' ->
                  incr pos;
                  skip_space ();
                  if !pos < length && text.[!pos] = ']' then begin
                    incr pos;
                    Some (YList (List.rev (item :: acc)))
                  end
                  else items (item :: acc)
              | ']' ->
                  incr pos;
                  Some (YList (List.rev (item :: acc)))
              | _ -> None)
      in
      items []
  and mapping () =
    incr pos;
    skip_space ();
    if !pos < length && text.[!pos] = '}' then begin
      incr pos;
      Some (YMap [])
    end
    else
      let rec entries acc =
        skip_space ();
        let key =
          if !pos < length && (text.[!pos] = '"' || text.[!pos] = '\'') then
            quoted ()
          else
            let raw = plain ":,}" in
            if raw = "" then None else Some raw
        in
        match key with
        | None -> None
        | Some key -> (
            skip_space ();
            if !pos >= length || text.[!pos] <> ':' then None
            else begin
              incr pos;
              match value () with
              | None -> None
              | Some entry -> (
                  skip_space ();
                  if !pos >= length then None
                  else
                    match text.[!pos] with
                    | ',' ->
                        incr pos;
                        skip_space ();
                        if !pos < length && text.[!pos] = '}' then begin
                          incr pos;
                          yaml_finish_map (List.rev ((key, entry) :: acc))
                        end
                        else entries ((key, entry) :: acc)
                    | '}' ->
                        incr pos;
                        yaml_finish_map (List.rev ((key, entry) :: acc))
                    | _ -> None)
            end)
      in
      entries []
  and yaml_plain raw = yaml_resolve_plain raw
  in
  match value () with
  | None -> None
  | Some parsed ->
      skip_space ();
      let rest =
        if !pos >= length then ""
        else trim (String.sub text !pos (length - !pos))
      in
      let rest =
        if rest <> "" && rest.[0] = '#' then "" else rest
      in
      Some (parsed, rest)

(* Bracket scan mirroring config/markdown.ts scanFlow: quotes only open
   after a delimiter, a comment ends the scan. *)
type flow_status = Flow_closed of int | Flow_open | Flow_invalid

let scan_flow text =
  let length = String.length text in
  let stack = ref [] in
  let quote = ref None in
  let result = ref Flow_open in
  let index = ref 0 in
  while !result = Flow_open && !index < length do
    let c = text.[!index] in
    (match !quote with
     | Some '"' ->
         if c = '\\' then index := !index + 2
         else begin
           if c = '"' then quote := None;
           incr index
         end
     | Some '\'' ->
         if c = '\'' && !index + 1 < length && text.[!index + 1] = '\'' then
           index := !index + 2
         else begin
           if c = '\'' then quote := None;
           incr index
         end
     | _ ->
         if
           (c = '"' || c = '\'')
           && (!index = 0
              || String.contains " \t\n[{,:" text.[!index - 1])
         then begin
           quote := Some c;
           incr index
         end
         else if
           c = '#'
           && (!index = 0 || String.contains " \t\n" text.[!index - 1])
         then
           while !index < length && text.[!index] <> '\n' do
             incr index
           done
         else if c = '[' then begin
           stack := ']' :: !stack;
           incr index
         end
         else if c = '{' then begin
           stack := '}' :: !stack;
           incr index
         end
         else if c = ']' || c = '}' then
           match !stack with
           | top :: rest when top = c ->
               stack := rest;
               if rest = [] then result := Flow_closed !index
               else incr index
           | _ -> result := Flow_invalid
         else incr index)
  done;
  !result

(* Is this value an unclosed flow collection (more lines may close it)? *)
let flow_open value =
  let value = trim value in
  value <> ""
  && (value.[0] = '[' || value.[0] = '{')
  && scan_flow value = Flow_open

let yaml_scalar raw =
  let anchor, tag, value = yaml_split_prefix raw in
  let parsed =
    if value = "" then
      (* A bare anchor/tag with the node on following lines is handled
         by the block parser; alone it is null. *)
      YNull
    else if value.[0] = '*' then
      match
        Hashtbl.find_opt yaml_anchors
          (trim (String.sub value 1 (String.length value - 1)))
      with
      | Some aliased -> aliased
      | None -> YInvalid
    else if value.[0] = '[' || value.[0] = '{' then
      match scan_flow value with
      | Flow_invalid | Flow_open -> YInvalid
      | Flow_closed close ->
          let rest =
            trim
              (String.sub value (close + 1)
                 (String.length value - close - 1))
          in
          if rest <> "" && rest.[0] <> '#' then
            (* A leading tag with trailing text recovers as a string. *)
            YString value
          else
            match parse_flow value with
            | Some (parsed, "") -> parsed
            | _ -> YInvalid
    else
      match yaml_unquote value with
      | Some text -> YString text
      | None ->
          let value =
            (* A trailing comment ends a plain scalar. *)
            let rec find index =
              if index + 1 >= String.length value then None
              else if value.[index] = ' ' && value.[index + 1] = '#' then
                Some index
              else find (index + 1)
            in
            match find 0 with
            | Some index -> trim (String.sub value 0 index)
            | None -> value
          in
          yaml_resolve_plain value
  in
  let parsed =
    match tag with
    | Some "!!str" when value <> "" && (value.[0] = '[' || value.[0] = '{') ->
        YString value
    | _ -> yaml_apply_tag tag parsed
  in
  (match anchor with
   | Some name -> Hashtbl.replace yaml_anchors name parsed
   | None -> ());
  parsed

let rec yaml_to_json = function
  | YString value -> Json.String value
  | YBool value -> Json.Bool value
  | YNumber value ->
      Json.Number
        (if Float.is_integer value && abs_float value < 1e15 then
           string_of_int (int_of_float value)
         else
           let text = Printf.sprintf "%.15g" value in
           text)
  | YNull | YOther | YInvalid -> Json.Null
  | YList items -> Json.Array (List.map yaml_to_json items)
  | YMap entries ->
      Json.Object (List.map (fun (key, value) -> (key, yaml_to_json value)) entries)

type frontmatter = {
  fields : (string * yaml_value) list;
  metadata : (string * yaml_value) list;
}

(* Indentation-based YAML subset for frontmatter: block mappings and
   sequences, flow collections (possibly multi-line), block scalars,
   quoted and plain scalars. Returns [None] for unparseable
   frontmatter; no frontmatter yields empty fields and the whole
   content as body. *)
let parse_markdown content =
  Hashtbl.clear yaml_anchors;
  (* gray-matter strips a UTF-8 BOM before frontmatter detection. *)
  let content =
    if
      String.length content >= 3
      && content.[0] = '\xef' && content.[1] = '\xbb' && content.[2] = '\xbf'
    then String.sub content 3 (String.length content - 3)
    else content
  in
  let lines = String.split_on_char '\n' content in
  let strip_cr line =
    if line <> "" && line.[String.length line - 1] = '\r' then
      String.sub line 0 (String.length line - 1)
    else line
  in
  match lines with
  | first :: rest when strip_cr first = "---" -> (
      let rec find_close acc = function
        | [] -> None
        | line :: tail ->
            if strip_cr line = "---" || strip_cr line = "..." then
              Some (List.rev acc, tail)
            else find_close (strip_cr line :: acc) tail
      in
      match find_close [] rest with
      | None -> Some ({ fields = []; metadata = [] }, content)
      | Some (yaml_lines, body_lines) ->
          let indent_of line =
            let rec go index =
              if index < String.length line && line.[index] = ' ' then
                go (index + 1)
              else index
            in
            go 0
          in
          let is_blank line =
            let trimmed = trim line in
            trimmed = "" || trimmed.[0] = '#'
          in
          let lines = ref yaml_lines in
          let peek () =
            let rec skip = function
              | line :: tail when is_blank line -> skip tail
              | remaining -> remaining
            in
            lines := skip !lines;
            match !lines with line :: _ -> Some line | [] -> None
          in
          let advance () =
            match !lines with _ :: tail -> lines := tail | [] -> ()
          in
          let entry_of text =
            (* key: value, where the key is a plain or quoted token. *)
            let length = String.length text in
            if length > 0 && (text.[0] = '"' || text.[0] = '\'') then
              let quote = text.[0] in
              let rec close index =
                if index >= length then None
                else if text.[index] = quote then Some index
                else close (index + 1)
              in
              match close 1 with
              | Some index
                when index + 1 < length && text.[index + 1] = ':' ->
                  let key =
                    Option.value
                      (yaml_unquote (String.sub text 0 (index + 1)))
                      ~default:""
                  in
                  Some
                    ( key,
                      String.sub text (index + 2) (length - index - 2) )
              | _ -> None
            else
              (* Plain keys may contain spaces; the colon must be
                 followed by a space or end of line (key:value is a
                 plain scalar in YAML). *)
              let rec find_colon index =
                if index >= length then None
                else if
                  text.[index] = ':'
                  && (index + 1 = length
                     || text.[index + 1] = ' '
                     || text.[index + 1] = '\t')
                then Some index
                else find_colon (index + 1)
              in
              match find_colon 0 with
              | None -> None
              | Some colon ->
                  let key = trim (String.sub text 0 colon) in
                  if
                    key = "" || key.[0] = '[' || key.[0] = '{'
                    || key.[0] = '-' && String.length key > 1 && key.[1] = ' '
                  then None
                  else
                    Some
                      ( key,
                        String.sub text (colon + 1) (length - colon - 1) )
          in
          let block_scalar header indent =
            (* | / > with chomping (- strip, + keep, default clip),
               an explicit indent digit, and an optional comment. *)
            let folded = String.length header > 0 && header.[0] = '>' in
            let chomp =
              if String.contains header '-' then `Strip
              else if String.contains header '+' then `Keep
              else `Clip
            in
            let explicit_indent =
              let rec find index =
                if index >= String.length header then None
                else if header.[index] >= '1' && header.[index] <= '9' then
                  Some (indent + (Char.code header.[index] - 48))
                else if header.[index] = '#' then None
                else find (index + 1)
              in
              find 1
            in
            let collected = ref [] in
            let block_indent = ref explicit_indent in
            let rec collect () =
              match !lines with
              | [] -> ()
              | line :: tail ->
                  if trim line = "" then begin
                    collected := "" :: !collected;
                    lines := tail;
                    collect ()
                  end
                  else if indent_of line > indent then begin
                    (match !block_indent with
                     | None -> block_indent := Some (indent_of line)
                     | Some _ -> ());
                    collected := line :: !collected;
                    lines := tail;
                    collect ()
                  end
            in
            collect ();
            let dedent =
              match !block_indent with Some value -> value | None -> indent + 2
            in
            let body =
              List.rev !collected
              |> List.map (fun line ->
                     if String.length line >= dedent then
                       String.sub line dedent (String.length line - dedent)
                     else if trim line = "" then ""
                     else
                       String.sub line (indent_of line)
                         (String.length line - indent_of line))
            in
            let trailing_blanks =
              List.fold_left
                (fun (count, seen) line ->
                  if line = "" && not seen then (count + 1, false)
                  else (count, true))
                (0, false) (List.rev body)
              |> fst
            in
            let rec drop_trailing_blank = function
              | [] -> []
              | "" :: tail when List.for_all (fun line -> line = "") tail ->
                  []
              | head :: tail -> head :: drop_trailing_blank tail
            in
            let core = drop_trailing_blank body in
            let text =
              if folded then
                (* Fold single newlines to spaces; blank lines and
                   more-indented lines keep their breaks. *)
                let rec fold acc = function
                  | [] -> acc
                  | [ line ] -> acc ^ line
                  | line :: (next :: _ as rest) ->
                      if line = "" then
                        (* The break before a blank line was already
                           emitted; extra blanks add one each. *)
                        if next = "" then fold (acc ^ "\n") rest
                        else fold acc rest
                      else if next = "" then fold (acc ^ line ^ "\n") rest
                      else if
                        String.length line > 0 && line.[0] = ' '
                        || String.length next > 0 && next.[0] = ' '
                      then fold (acc ^ line ^ "\n") rest
                      else fold (acc ^ line ^ " ") rest
                in
                fold "" core
              else String.concat "\n" core
            in
            match chomp with
            | `Strip -> text
            | `Clip -> if text = "" then text else text ^ "\n"
            | `Keep ->
                if text = "" then String.make trailing_blanks '\n'
                else text ^ "\n" ^ String.make trailing_blanks '\n'
          in
          let rec parse_node indent =
            match peek () with
            | None -> Some YNull
            | Some line ->
                let line_indent = indent_of line in
                if line_indent < indent then Some YNull
                else
                  let text =
                    String.sub line line_indent
                      (String.length line - line_indent)
                  in
                  if text = "-" || String.length text >= 2 && String.sub text 0 2 = "- " then
                    parse_sequence line_indent
                  else if
                    entry_of text <> None || text = "?"
                    || String.length text >= 2
                       && String.sub text 0 2 = "? "
                  then parse_mapping line_indent
                  else None
          and parse_mapping indent =
            let rec entries acc =
              match peek () with
              | None -> yaml_finish_map (List.rev acc)
              | Some line ->
                  let line_indent = indent_of line in
                  if line_indent <> indent then yaml_finish_map (List.rev acc)
                  else
                    let text =
                      String.sub line line_indent
                        (String.length line - line_indent)
                    in
                    if
                      text = "?"
                      || String.length text >= 2
                         && String.sub text 0 2 = "? "
                    then begin
                      (* Explicit key: ? key, then : value. *)
                      advance ();
                      let key_text =
                        if text = "?" then ""
                        else trim (String.sub text 2 (String.length text - 2))
                      in
                      let key =
                        match yaml_scalar key_text with
                        | YString value -> value
                        | YBool value -> string_of_bool value
                        | YNumber value ->
                            if Float.is_integer value then
                              string_of_int (int_of_float value)
                            else Printf.sprintf "%g" value
                        | _ -> key_text
                      in
                      let colon_line =
                        match peek () with
                        | Some line
                          when indent_of line = indent
                               && (trim line = ":"
                                  || String.length (trim line) >= 2
                                     && String.sub (trim line) 0 2 = ": ") ->
                            Some line
                        | _ -> None
                      in
                      match colon_line with
                      | Some line ->
                          advance ();
                          let raw_value =
                            let trimmed = trim line in
                            if trimmed = ":" then ""
                            else
                              String.sub trimmed 2
                                (String.length trimmed - 2)
                          in
                          (match parse_value indent (trim raw_value) with
                           | None -> None
                           | Some value -> entries ((key, value) :: acc))
                      | None -> entries ((key, YNull) :: acc)
                    end
                    else
                      match entry_of text with
                      | None -> None
                      | Some (key, raw_value) -> (
                          advance ();
                          match parse_value indent (trim raw_value) with
                          | None -> None
                          | Some value -> entries ((key, value) :: acc))
            in
            entries []
          and parse_sequence indent =
            let rec items acc =
              match peek () with
              | None -> Some (YList (List.rev acc))
              | Some line ->
                  let line_indent = indent_of line in
                  let text =
                    if line_indent <= String.length line then
                      String.sub line line_indent
                        (String.length line - line_indent)
                    else ""
                  in
                  if
                    line_indent <> indent
                    || not
                         (text = "-"
                         || String.length text >= 2
                            && String.sub text 0 2 = "- ")
                  then Some (YList (List.rev acc))
                  else begin
                    advance ();
                    let item_text =
                      if text = "-" then ""
                      else trim (String.sub text 2 (String.length text - 2))
                    in
                    (* A mapping starting on the dash line continues at
                       the item's content indent. *)
                    let item_indent = indent + 2 in
                    match
                      if item_text = "" then parse_node (indent + 1)
                      else if entry_of item_text <> None then begin
                        lines :=
                          (String.make item_indent ' ' ^ item_text) :: !lines;
                        parse_mapping item_indent
                      end
                      else parse_value indent item_text
                    with
                    | None -> None
                    | Some value -> items (value :: acc)
                  end
            in
            items []
          and parse_value indent raw =
            let anchor, tag, bare = yaml_split_prefix raw in
            let finish value =
              let value = yaml_apply_tag tag value in
              (match anchor with
               | Some name -> Hashtbl.replace yaml_anchors name value
               | None -> ());
              Some value
            in
            if bare = "" then
              (* Empty, or a bare anchor/tag whose node follows. *)
              match peek () with
              | Some line when indent_of line > indent -> (
                  match parse_node (indent_of line) with
                  | Some value -> finish value
                  | None -> None)
              | _ -> finish YNull
            else if
              (bare.[0] = '|' || bare.[0] = '>')
              && (String.length bare = 1
                 || List.mem bare.[1] [ '-'; '+'; ' '; '#'; '1'; '2'; '3';
                                        '4'; '5'; '6'; '7'; '8'; '9' ])
            then finish (YString (block_scalar bare indent))
            else if flow_open bare then begin
              let joined = ref bare in
              let rec join () =
                if not (flow_open !joined) then ()
                else
                  match !lines with
                  | [] -> ()
                  | line :: tail ->
                      lines := tail;
                      joined := !joined ^ "\n" ^ line;
                      join ()
              in
              join ();
              match yaml_scalar !joined with
              | YInvalid -> None
              | value -> finish value
            end
            else if
              (bare.[0] = '"' || bare.[0] = '\'')
              && yaml_unquote bare = None
            then begin
              (* Multi-line quoted scalar: fold breaks to spaces. *)
              let joined = ref bare in
              let rec join () =
                if yaml_unquote !joined <> None then ()
                else
                  match !lines with
                  | [] -> ()
                  | line :: tail ->
                      lines := tail;
                      joined := !joined ^ " " ^ trim line;
                      join ()
              in
              join ();
              match yaml_scalar !joined with
              | YInvalid -> None
              | value -> finish value
            end
            else begin
              (* Plain scalar, possibly continued on more-indented
                 lines (folded with spaces, blank line = newline). *)
              let parts = ref [ bare ] in
              let rec continue () =
                match !lines with
                | line :: tail
                  when trim line <> "" && indent_of line > indent
                       && entry_of (trim line) = None
                       && not
                            (String.length (trim line) >= 2
                            && String.sub (trim line) 0 2 = "- ") ->
                    lines := tail;
                    parts := trim line :: !parts;
                    continue ()
                | "" :: (next :: _ as tail)
                  when trim next <> "" && indent_of next > indent ->
                    lines := tail;
                    parts := "" :: !parts;
                    continue ()
                | _ -> ()
              in
              if
                bare.[0] <> '"' && bare.[0] <> '\'' && bare.[0] <> '['
                && bare.[0] <> '{' && bare.[0] <> '*'
              then continue ();
              let text =
                List.rev !parts
                |> List.fold_left
                     (fun acc part ->
                       if acc = "" then part
                       else if part = "" then acc ^ "\n"
                       else if String.length acc > 0
                               && acc.[String.length acc - 1] = '\n'
                       then acc ^ part
                       else acc ^ " " ^ part)
                     ""
              in
              match yaml_scalar text with
              | YInvalid -> None
              | value -> finish value
            end
          in
          (match parse_node 0 with
           | Some (YMap fields) ->
               let metadata =
                 match List.assoc_opt "metadata" fields with
                 | Some (YMap entries) -> entries
                 | _ -> []
               in
               Some
                 ( { fields; metadata },
                   String.concat "\n" body_lines )
           | Some YNull when List.for_all is_blank yaml_lines ->
               Some
                 ( { fields = []; metadata = [] },
                   String.concat "\n" body_lines )
           | _ -> None))
  | _ -> Some ({ fields = []; metadata = [] }, content)

let boolean_value = function
  | YBool value -> Some value
  | YNumber number ->
      if number = 1. then Some true else if number = 0. then Some false else None
  | YString value -> (
      match String.lowercase_ascii (trim value) with
      | "true" | "yes" | "on" | "1" -> Some true
      | "false" | "no" | "off" | "0" -> Some false
      | _ -> None)
  | YNull | YOther | YInvalid | YList _ | YMap _ -> None

type parse_result =
  | Parsed of skill
  | Skipped_markdown
  | Skipped_frontmatter

