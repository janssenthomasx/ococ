(* The [grep] tool, mirroring opencode's built-in grep tool.
   Source evidence: packages/core/src/tool/plugin/grep.ts,
   packages/core/src/ripgrep.ts, packages/core/src/tool/search.ts and
   packages/core/src/filesystem.ts in the original tree.
   See docs/TOOL-SEARCH.md for the alignment record and remaining gaps.
   Like the original, searching is delegated to a ripgrep binary with the
   same arguments and JSON output, so regex syntax, ignore files and
   matching semantics match ripgrep exactly. *)

let name = "grep"

let id = "opencode.tool.grep"

let description =
  "Search file contents using ripgrep's regular expression syntax or literal text matching. Use it to locate specific code, symbols, or text patterns, and narrow searches with `path` or `include`. Returns matching file paths, line numbers, and line previews."

let default_search_limit = Tool_glob.default_search_limit

let max_submatches = 100

let max_line_chars = 2_000

let max_output_bytes = 50 * 1024

type input = {
  pattern : string;
  path : string option;
  include_ : string option;
  literal : bool option;
  case_sensitive : bool option;
  limit : int option;
}

type submatch = { text : string; start : int; end_ : int }

type match_ = {
  entry_path : string;
  entry_type : string;
  line : int;
  offset : int;
  text : string;
  submatches : submatch list;
}

type result = {
  matches : match_ list;
  truncated : bool;
  count : int;
  content : string;
}

type permission_request = Tool_glob.permission_request

let permission_requests ?project_directory ~cwd (input : input) =
  let search_path = Option.value input.path ~default:"." in
  let absolute = Tool_glob.resolve ~cwd search_path in
  Tool_glob.external_request ?project_directory ~cwd ~kind:None absolute
  @ [
      {
        Tool_glob.action = name;
        resources = [ input.pattern ];
        save = Some [ "*" ];
        metadata =
          [ ("root", Message.String ".") ]
          @ Tool_glob.opt_text "path" input.path
          @ Tool_glob.opt_text "include" input.include_
          @ Tool_glob.opt_bool "literal" input.literal
          @ Tool_glob.opt_bool "caseSensitive" input.case_sensitive
          @ Tool_glob.opt_int "limit" input.limit;
      };
    ]

(* ---------- minimal JSON reader for ripgrep --json rows ---------- *)

type json =
  | Null
  | Bool of bool
  | Number of float
  | String of string
  | Array of json list
  | Object of (string * json) list

let parse_json text =
  let n = String.length text in
  let pos = ref 0 in
  let fail () = raise Exit in
  let peek () = if !pos < n then text.[!pos] else fail () in
  let skip_ws () =
    while
      !pos < n
      && (text.[!pos] = ' ' || text.[!pos] = '\t' || text.[!pos] = '\n'
         || text.[!pos] = '\r')
    do
      incr pos
    done
  in
  let expect word value =
    let len = String.length word in
    if !pos + len <= n && String.sub text !pos len = word then begin
      pos := !pos + len;
      value
    end
    else fail ()
  in
  let utf8 buf code =
    if code < 0x80 then Buffer.add_char buf (Char.chr code)
    else if code < 0x800 then begin
      Buffer.add_char buf (Char.chr (0xc0 lor (code lsr 6)));
      Buffer.add_char buf (Char.chr (0x80 lor (code land 0x3f)))
    end
    else if code < 0x10000 then begin
      Buffer.add_char buf (Char.chr (0xe0 lor (code lsr 12)));
      Buffer.add_char buf (Char.chr (0x80 lor ((code lsr 6) land 0x3f)));
      Buffer.add_char buf (Char.chr (0x80 lor (code land 0x3f)))
    end
    else begin
      Buffer.add_char buf (Char.chr (0xf0 lor (code lsr 18)));
      Buffer.add_char buf (Char.chr (0x80 lor ((code lsr 12) land 0x3f)));
      Buffer.add_char buf (Char.chr (0x80 lor ((code lsr 6) land 0x3f)));
      Buffer.add_char buf (Char.chr (0x80 lor (code land 0x3f)))
    end
  in
  let hex4 () =
    if !pos + 4 > n then fail ();
    let value =
      try int_of_string ("0x" ^ String.sub text !pos 4) with _ -> fail ()
    in
    pos := !pos + 4;
    value
  in
  let parse_string () =
    if peek () <> '"' then fail ();
    incr pos;
    let buf = Buffer.create 64 in
    let rec go () =
      if !pos >= n then fail ();
      match text.[!pos] with
      | '"' -> incr pos
      | '\\' ->
          incr pos;
          if !pos >= n then fail ();
          (match text.[!pos] with
           | '"' -> Buffer.add_char buf '"'
           | '\\' -> Buffer.add_char buf '\\'
           | '/' -> Buffer.add_char buf '/'
           | 'b' -> Buffer.add_char buf '\b'
           | 'f' -> Buffer.add_char buf '\012'
           | 'n' -> Buffer.add_char buf '\n'
           | 'r' -> Buffer.add_char buf '\r'
           | 't' -> Buffer.add_char buf '\t'
           | 'u' ->
               incr pos;
               let code = hex4 () in
               if code >= 0xd800 && code <= 0xdbff then begin
                 if
                   !pos + 6 <= n
                   && text.[!pos] = '\\'
                   && text.[!pos + 1] = 'u'
                 then begin
                   pos := !pos + 2;
                   let low = hex4 () in
                   utf8 buf
                     (0x10000 + ((code - 0xd800) lsl 10) + (low - 0xdc00));
                   pos := !pos - 1
                 end
                 else utf8 buf 0xfffd
               end
               else utf8 buf code;
               pos := !pos - 1
           | _ -> fail ());
          incr pos;
          go ()
      | c ->
          Buffer.add_char buf c;
          incr pos;
          go ()
    in
    go ();
    Buffer.contents buf
  in
  let rec value () =
    skip_ws ();
    match peek () with
    | '{' ->
        incr pos;
        skip_ws ();
        if peek () = '}' then begin
          incr pos;
          Object []
        end
        else
          let rec fields acc =
            skip_ws ();
            let key = parse_string () in
            skip_ws ();
            if peek () <> ':' then fail ();
            incr pos;
            let item = value () in
            skip_ws ();
            match peek () with
            | ',' ->
                incr pos;
                fields ((key, item) :: acc)
            | '}' ->
                incr pos;
                Object (List.rev ((key, item) :: acc))
            | _ -> fail ()
          in
          fields []
    | '[' ->
        incr pos;
        skip_ws ();
        if peek () = ']' then begin
          incr pos;
          Array []
        end
        else
          let rec items acc =
            let item = value () in
            skip_ws ();
            match peek () with
            | ',' ->
                incr pos;
                items (item :: acc)
            | ']' ->
                incr pos;
                Array (List.rev (item :: acc))
            | _ -> fail ()
          in
          items []
    | '"' -> String (parse_string ())
    | 't' -> expect "true" (Bool true)
    | 'f' -> expect "false" (Bool false)
    | 'n' -> expect "null" Null
    | _ ->
        let start = !pos in
        while
          !pos < n
          && (let c = text.[!pos] in
              (c >= '0' && c <= '9') || c = '-' || c = '+' || c = '.'
              || c = 'e' || c = 'E')
        do
          incr pos
        done;
        if start = !pos then fail ();
        Number
          (try float_of_string (String.sub text start (!pos - start))
           with _ -> fail ())
  in
  try
    let parsed = value () in
    skip_ws ();
    if !pos = n then Some parsed else None
  with Exit -> None

let field name = function
  | Object fields -> List.assoc_opt name fields
  | _ -> None

let as_string = function String value -> Some value | _ -> None

let as_int = function Number value -> Some (int_of_float value) | _ -> None

let base64_decode text =
  let table =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let value c =
    match String.index_opt table c with Some i -> i | None -> -1
  in
  let buf = Buffer.create (String.length text * 3 / 4) in
  let acc = ref 0 and bits = ref 0 in
  String.iter
    (fun c ->
      let v = value c in
      if v >= 0 then begin
        acc := (!acc lsl 6) lor v;
        bits := !bits + 6;
        if !bits >= 8 then begin
          bits := !bits - 8;
          Buffer.add_char buf (Char.chr ((!acc lsr !bits) land 0xff))
        end
      end)
    text;
  Buffer.contents buf

(* rg reports non-UTF-8 data as base64 [bytes] instead of [text]. *)
(* Non-UTF-8 data arrives base64; decoding it as UTF-8 replaces
   invalid sequences with U+FFFD, as Buffer.toString does. *)
let raw_text data =
  match field "text" data with
  | Some (String value) -> value
  | _ -> (
      match field "bytes" data with
      | Some (String value) -> Tool_bash.utf8_lossy (base64_decode value)
      | _ -> "")

(* ---------- long-line preview ---------- *)

(* Long-line preview counts UTF-16 code units (JS .length), with
   TextBoundary head/tail: cuts never split a surrogate pair. *)
let codepoints text =
  (* (byte offset, byte length, utf16 units) per code point *)
  let n = String.length text in
  let rec go i acc =
    if i >= n then List.rev acc
    else
      let c = Char.code text.[i] in
      let len =
        if c < 0x80 then 1
        else if c < 0xE0 then 2
        else if c < 0xF0 then 3
        else 4
      in
      let len = min len (n - i) in
      go (i + len) ((i, len, if len = 4 then 2 else 1) :: acc)
  in
  go 0 []

let utf16_length text =
  List.fold_left (fun total (_, _, units) -> total + units) 0
    (codepoints text)

let preview text match_byte =
  let total = utf16_length text in
  if total <= max_line_chars then text
  else
    let points = codepoints text in
    (* Match byte offset to a UTF-16 index: whole code points
       fitting in [match_byte] bytes (encodeInto read). *)
    let at =
      List.fold_left
        (fun units (offset, len, u) ->
          if offset + len <= match_byte then units + u else units)
        0 points
    in
    let start =
      max 0 (min (at - (max_line_chars / 2)) (total - max_line_chars))
    in
    (* Byte offset of a UTF-16 unit index, snapping a cut inside
       a surrogate pair to the pair's far side for the start
       (tail) and near side for the end (head). *)
    let byte_at_unit unit ~snap_forward =
      let rec go units = function
        | [] -> String.length text
        | (offset, len, u) :: rest ->
            if unit < units + u then
              if unit = units then offset
              else if snap_forward then offset + len
              else offset
            else go (units + u) rest
      in
      go 0 points
    in
    let from = byte_at_unit start ~snap_forward:true in
    let upto =
      byte_at_unit (start + max_line_chars) ~snap_forward:false
    in
    (if start > 0 then "..." else "")
    ^ String.sub text from (max 0 (upto - from))
    ^ (if total - start > max_line_chars then "..." else "")

let parse_match ~cwd ~search_cwd line =
  match parse_json line with
  | Some json when field "type" json = Some (String "match") -> (
      match field "data" json with
      | Some data ->
          let path =
            Tool_glob.normalize_entry_path
              (raw_text (Option.value (field "path" data) ~default:Null))
          in
          let submatches =
            match field "submatches" data with
            | Some (Array items) ->
                items
                |> List.filteri (fun i _ -> i < max_submatches)
                |> List.map (fun item ->
                       {
                         text =
                           raw_text
                             (Option.value (field "match" item) ~default:Null);
                         start =
                           Option.value
                             (Option.bind (field "start" item) as_int)
                             ~default:0;
                         end_ =
                           Option.value
                             (Option.bind (field "end" item) as_int)
                             ~default:0;
                       })
            | _ -> []
          in
          let first_start =
            match submatches with [] -> 0 | first :: _ -> first.start
          in
          Some
            {
              entry_path =
                Tool_glob.relative_to ~from:cwd
                  (Tool_glob.normalize (search_cwd ^ "/" ^ path));
              entry_type = "file";
              line =
                Option.value
                  (Option.bind (field "line_number" data) as_int)
                  ~default:0;
              offset =
                Option.value
                  (Option.bind (field "absolute_offset" data) as_int)
                  ~default:0;
              text =
                preview
                  (raw_text (Option.value (field "lines" data) ~default:Null))
                  first_start;
              submatches;
            }
      | None -> None)
  | _ -> None

let is_match_line line =
  match parse_json line with
  | Some json -> field "type" json = Some (String "match")
  | None -> false

(* ---------- model content ---------- *)

let note match_ =
  let count = List.length match_.submatches in
  (* The original counts submatches before the 100 cap in the note only
     through the capped list, and shows [count+] at the cap. *)
  if count < 2 || utf16_length match_.text <= max_line_chars then ""
  else
    Printf.sprintf " (%s matches, showing the first)"
      (if count < max_submatches then string_of_int count
       else string_of_int count ^ "+")

let notice shown =
  Printf.sprintf
    "(Results are truncated: showing first %d results. Consider using a more specific path or pattern.)"
    shown

(* Whole matches up to the tool output byte limit, leaving room for the
   truncation notice, exactly as the original render. *)
let render ?(max_bytes = max_output_bytes) matches truncated =
  let header =
    if matches = [] then "No matches found"
    else Printf.sprintf "Found %d matches" (List.length matches)
  in
  let budget =
    max_bytes - String.length ("\n\n" ^ notice (List.length matches))
  in
  let rec go bytes current shown lines = function
    | [] -> (List.rev lines, shown)
    | match_ :: rest ->
        let heading =
          if current = match_.entry_path then []
          else (if current = "" then [] else [ "" ]) @ [ match_.entry_path ^ ":" ]
        in
        let next =
          heading
          @ [
              Printf.sprintf "  Line %d%s: %s" match_.line (note match_)
                match_.text;
            ]
        in
        let size =
          List.fold_left
            (fun total line -> total + String.length line + 1)
            0 next
        in
        if bytes + size > budget then (List.rev lines, shown)
        else
          go (bytes + size) match_.entry_path (shown + 1)
            (List.rev_append next lines) rest
  in
  let lines, shown = go (String.length header) "" 0 [ header ] matches in
  let cut = truncated || shown < List.length matches in
  let lines = if cut then lines @ [ ""; notice shown ] else lines in
  (String.concat "\n" lines, cut)

let to_model_content ?max_bytes matches truncated =
  fst (render ?max_bytes matches truncated)

(* ---------- execute ---------- *)

let contains_sub haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let execute ?max_bytes ?location ?project_directory ~cwd ~authorize
    (input : input) =
  if input.pattern = "" then Error "Pattern must not be empty"
  else
    match input.limit with
    | Some limit when limit <= 0 -> Error "Limit must be a positive integer"
    | _ ->
        (* grep.ts order: ripgrep availability, external
           directory, the grep permission, then existence. *)
        if Tool_glob.find_rg () = None then
          Error "Search is not available on local yet."
        else
        let requests = permission_requests ?project_directory ~cwd input in
        if not (List.for_all authorize requests) then
          Error (Printf.sprintf "Permission denied: %s %s" name input.pattern)
        else
          let search_path = Option.value input.path ~default:"." in
          let root = Tool_glob.resolve ~cwd search_path in
          match Tool_glob.path_type root with
          | None -> Error ("Search path does not exist: " ^ search_path)
          | Some kind ->
              let search_cwd =
                if kind = "directory" then root else Tool_glob.dirname root
              in
              let limit =
                Option.value input.limit ~default:default_search_limit
              in
              let args =
                [ "--no-config"; "--json"; "--hidden"; "--no-messages" ]
                @ (if input.literal = Some true then [ "--fixed-strings" ]
                   else [])
                @ (if input.case_sensitive = Some false then
                     [ "--ignore-case" ]
                   else [])
                @ (match input.include_ with
                   (* include: "" is falsy in the original and
                      adds no glob. *)
                   | Some include_ when include_ <> "" ->
                       [ "--glob=" ^ include_ ]
                   | _ -> [])
                @ [
                    "--glob=!**/.git/**";
                    "--";
                    input.pattern;
                    (if kind = "file" then Tool_glob.basename root else ".");
                  ]
              in
              (match
                 Tool_glob.run_rg ~cwd:search_cwd ~args ~max_items:limit
                   ~is_item:is_match_line
               with
               | Error message -> Error message
               | Ok outcome ->
                   if outcome.Tool_glob.timed_out then
                     Error Tool_glob.timeout_message
                   else if outcome.code = 2 then
                     match Tool_glob.invalid_glob_message outcome.stderr with
                     | Some message ->
                         Error ("Invalid glob in include " ^ message)
                     | None
                       when contains_sub outcome.stderr "regex parse error"
                            || contains_sub outcome.stderr
                                 "error parsing regex" ->
                         Error
                           ("Invalid regex pattern: "
                           ^ Tool_glob.trim outcome.stderr)
                     | None ->
                         (* exit 2 partial results, as original *)
                         let rows =
                           List.filter_map
                             (parse_match ~cwd:(Option.value location ~default:cwd) ~search_cwd) outcome.lines
                         in
                         let truncated = List.length rows > limit in
                         let matches =
                           List.filteri (fun i _ -> i < limit) rows
                         in
                         let absolute_matches =
                           List.map
                             (fun match_ ->
                               {
                                 match_ with
                                 entry_path =
                                   Tool_glob.normalize
                                     (Tool_glob.resolve
                                        ~cwd:(Option.value location ~default:cwd)
                                        match_.entry_path);
                               })
                             matches
                         in
                         let content, rendered_truncated =
                           render ?max_bytes absolute_matches truncated
                         in
                         Ok
                           {
                             matches;
                             truncated = rendered_truncated;
                             count = List.length matches;
                             content;
                           }
                   else if outcome.code <> 0 && outcome.code <> 1 then
                     Error ("Unable to grep for " ^ input.pattern)
                   else
                     let rows =
                       if outcome.code = 1 then []
                       else
                         List.filter_map
                           (parse_match ~cwd:(Option.value location ~default:cwd) ~search_cwd)
                           outcome.lines
                     in
                     let truncated = List.length rows > limit in
                     let matches =
                       List.filteri (fun i _ -> i < limit) rows
                     in
                     let absolute_matches =
                       List.map
                         (fun match_ ->
                           {
                             match_ with
                             entry_path =
                               Tool_glob.normalize
                                 (Tool_glob.resolve ~cwd match_.entry_path);
                           })
                         matches
                     in
                     let content, rendered_truncated =
                       render ?max_bytes absolute_matches truncated
                     in
                     Ok
                       {
                         matches;
                         truncated = rendered_truncated;
                         count = List.length matches;
                         content;
                       })
