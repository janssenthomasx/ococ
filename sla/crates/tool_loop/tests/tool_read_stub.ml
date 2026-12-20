(* Mirror stub for lib/tool_read.ml: deterministic
   scripted leaf. Every path authorizes first (action
   read, resources [path], save [path]); "SLOW" in the
   path delays before authorize (concurrency timing
   stabilization for the oracle only). Path scripts:
   "ERR:<msg>" fails, "DIR:"/"DIRN:" list a directory,
   "MEDIAIMG"/"MEDIAIMGERR"/"MEDIAIMGBIG"/
   "MEDIAIMGUNAVAIL"/"MEDIATXT" return media,
   "B64:<bytes>" returns octet-stream media,
   "skill://<id>[/<file>]" resolves virtual skills,
   "TRUNC" marks truncated, anything else is text.
   to_model_content mirrors the real wording. *)

let name = "read"
let id = "opencode.tool.read"
let description = "Read a file or directory (stub)."
let codemode_description = "Read a file (stub codemode)."

type input = { path : string; offset : int option; limit : int option }

type oversized_line = { line : int; bytes : int; excerpt : string }

type output =
  | Text of {
      offset : int;
      next : int option;
      content : string;
      line_count : int;
      oversized : oversized_line option;
    }
  | Directory of { next : int option; entries : string list }
  | Media of { mime : string; name : string; uri : string; bytes : string }

type result = { output : output; path : string; truncated : bool }

type permission_request = {
  action : string;
  resources : string list;
  save : string list;
}

type virtual_skill = {
  skill_id : string;
  approval_resources : string list;
  approval_save : string list;
  manifest : string;
  files : (string * string) list;
}

type discover_info = {
  absolute : string;
  is_directory : bool;
  external_ : bool;
}

let starts_with s prefix =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let contains s needle =
  let n = String.length s and m = String.length needle in
  let rec go i = i + m <= n && (String.sub s i m = needle || go (i + 1)) in
  m = 0 || go 0

let media_kind mime =
  if mime = "application/pdf" then "PDF"
  else if starts_with mime "audio/" then "Audio"
  else if starts_with mime "video/" then "Video"
  else "Image"

let to_model_content ~path ~offset output =
  match output with
  | Media { mime; _ } -> media_kind mime ^ " read successfully"
  | Directory { next; entries } ->
      let start = max 1 (Option.value offset ~default:1) in
      let header =
        if entries = [] then
          Printf.sprintf "Read directory %s, 0 entries" path
        else
          Printf.sprintf "Read directory %s, entries %d-%d" path start
            (start + List.length entries - 1)
      in
      let lines = header :: entries in
      let lines =
        match next with
        | Some next ->
            lines
            @ [
                Printf.sprintf
                  "[Output truncated. Continue reading with offset: %d]" next;
              ]
        | None -> lines
      in
      String.concat "\n" lines
  | Text { offset = start; next; content; line_count; oversized } ->
      let past_end =
        match offset with Some requested -> start < requested | None -> false
      in
      let truncated_line =
        match next with
        | Some next ->
            [
              Printf.sprintf
                "[Output truncated. Continue reading with offset: %d]" next;
            ]
        | None -> []
      in
      (match oversized with
       | Some o ->
           let total = o.line in
           let header =
             Printf.sprintf "Read file %s, line %d" path o.line
             ^ (if past_end then
                  Printf.sprintf
                    " (offset %d is past the end; the file has %d %s)"
                    (Option.get offset) total
                    (if total = 1 then "line" else "lines")
                else "")
           in
           String.concat "\n"
             ([
                header;
                Printf.sprintf
                  "%d: [line %d is %d bytes; only its first %s characters \
                   are shown below]"
                  o.line o.line o.bytes "2,000";
                o.excerpt;
              ]
             @ truncated_line)
       | None ->
           let lines =
             if line_count = 0 then []
             else
               String.split_on_char '\n' content
               |> List.filteri (fun i _ -> i < line_count)
           in
           let total = start + List.length lines - 1 in
           let header =
             (if lines = [] then Printf.sprintf "Read file %s, 0 lines" path
              else Printf.sprintf "Read file %s, lines %d-%d" path start total)
             ^ (if past_end then
                  Printf.sprintf
                    " (offset %d is past the end; the file has %d %s)"
                    (Option.get offset) total
                    (if total = 1 then "line" else "lines")
                else "")
           in
           let numbered =
             List.mapi
               (fun i line -> Printf.sprintf "%d: %s" (start + i) line)
               lines
           in
           String.concat "\n" ((header :: numbered) @ truncated_line))

let execute ~cwd ~authorize ?skill_lookup ?(allows_read = fun _ -> false)
    ?discover ?(codemode = false) (input : input) =
  ignore codemode;
  if contains input.path "SLOW" then Thread.delay 0.03;
  if input.limit = Some 0 then Error "Limit must be a positive integer"
  else
    let finish result =
      (match (result, discover) with
       | Ok (res : result), Some discover ->
           discover
             {
               absolute = cwd ^ "/" ^ input.path;
               is_directory =
                 (match res.output with Directory _ -> true | _ -> false);
               external_ = false;
             }
       | _ -> ());
      result
    in
    if starts_with input.path "skill://" then
      let rest =
        String.sub input.path 8 (String.length input.path - 8)
      in
      let skill_id, file =
        match String.index_opt rest '/' with
        | None -> (rest, None)
        | Some i ->
            ( String.sub rest 0 i,
              Some (String.sub rest (i + 1) (String.length rest - i - 1)) )
      in
      match skill_lookup with
      | None -> Error ("File not found: " ^ input.path)
      | Some lookup -> (
          match lookup skill_id with
          | None -> Error ("File not found: " ^ input.path)
          | Some skill ->
              if
                not
                  (authorize
                     {
                       action = "read";
                       resources = skill.approval_resources;
                       save = skill.approval_save;
                     })
              then Error "Permission denied: read"
              else
                let text_result content =
                  finish
                    (Ok
                       {
                         output =
                           Text
                             {
                               offset = 1;
                               next = None;
                               content;
                               line_count =
                                 List.length
                                   (String.split_on_char '\n' content);
                               oversized = None;
                             };
                         path = input.path;
                         truncated = false;
                       })
                in
                (match file with
                 | None -> text_result skill.manifest
                 | Some file -> (
                     match List.assoc_opt file skill.files with
                     | Some content -> text_result content
                     | None -> Error ("File not found: " ^ input.path))))
    else if
      not
        (authorize
           {
             action = "read";
             resources = [ input.path ];
             save = [ input.path ];
           })
    then Error "Permission denied: read"
    else if starts_with input.path "ERR:" then
      Error (String.sub input.path 4 (String.length input.path - 4))
    else if starts_with input.path "DIRN:" then
      finish
        (Ok
           {
             output = Directory { next = Some 3; entries = [ "a.txt"; "b.txt" ] };
             path = input.path;
             truncated = true;
           })
    else if starts_with input.path "DIR:" then
      finish
        (Ok
           {
             output = Directory { next = None; entries = [ "a.txt"; "b.txt" ] };
             path = input.path;
             truncated = false;
           })
    else if starts_with input.path "DIREMPTY" then
      finish
        (Ok
           {
             output = Directory { next = None; entries = [] };
             path = input.path;
             truncated = false;
           })
    else if starts_with input.path "MEDIAIMGERR" then
      finish
        (Ok
           {
             output =
               Media
                 {
                   mime = "image/png";
                   name = "pic.png";
                   uri = "file:///pic.png";
                   bytes = "BAD";
                 };
             path = input.path;
             truncated = false;
           })
    else if starts_with input.path "MEDIAIMGBIG" then
      finish
        (Ok
           {
             output =
               Media
                 {
                   mime = "image/jpeg";
                   name = "big.jpg";
                   uri = "file:///big.jpg";
                   bytes = "BIG";
                 };
             path = input.path;
             truncated = false;
           })
    else if starts_with input.path "MEDIAIMGUNAVAIL" then
      finish
        (Ok
           {
             output =
               Media
                 {
                   mime = "image/gif";
                   name = "anim.gif";
                   uri = "file:///anim.gif";
                   bytes = "UNAVAIL";
                 };
             path = input.path;
             truncated = false;
           })
    else if starts_with input.path "MEDIAIMG" then
      finish
        (Ok
           {
             output =
               Media
                 {
                   mime = "image/png";
                   name = "pic.png";
                   uri = "file:///pic.png";
                   bytes = "PNGDATA";
                 };
             path = input.path;
             truncated = false;
           })
    else if starts_with input.path "MEDIAPDF" then
      finish
        (Ok
           {
             output =
               Media
                 {
                   mime = "application/pdf";
                   name = "doc.pdf";
                   uri = "file:///doc.pdf";
                   bytes = "PDFBYTES";
                 };
             path = input.path;
             truncated = false;
           })
    else if starts_with input.path "B64:" then
      finish
        (Ok
           {
             output =
               Media
                 {
                   mime = "application/octet-stream";
                   name = "b.bin";
                   uri = "file:///b.bin";
                   bytes =
                     String.sub input.path 4 (String.length input.path - 4);
                 };
             path = input.path;
             truncated = false;
           })
    else if starts_with input.path "OVERSIZED" then
      finish
        (Ok
           {
             output =
               Text
                 {
                   offset = 5;
                   next = Some 6;
                   content = "huge";
                   line_count = 1;
                   oversized =
                     Some { line = 5; bytes = 123456; excerpt = "huge..." };
                 };
             path = input.path;
             truncated = true;
           })
    else if starts_with input.path "EMPTYFILE" then
      finish
        (Ok
           {
             output =
               Text
                 {
                   offset = 1;
                   next = None;
                   content = "";
                   line_count = 0;
                   oversized = None;
                 };
             path = input.path;
             truncated = false;
           })
    else
      let start = max 1 (Option.value input.offset ~default:1) in
      let content =
        "alpha " ^ input.path ^ "\nbeta"
        ^ (if allows_read input.path then "\nallowed-hint" else "")
      in
      let line_count = List.length (String.split_on_char '\n' content) in
      let next =
        match input.limit with
        | Some limit -> Some (start + limit)
        | None -> None
      in
      finish
        (Ok
           {
             output =
               Text
                 { offset = start; next; content; line_count; oversized = None };
             path = input.path;
             truncated = contains input.path "TRUNC";
           })
