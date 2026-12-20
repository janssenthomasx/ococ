(* Mirror stub for lib/tool_output.ml truncate: keeps
   the real shape (already-truncated metadata passes
   through; within limits appends truncated:false; over
   limits shows a line/byte-bounded prefix plus the
   showing marker and outputPath) with a deterministic
   stub file name and simplified content rebuild
   (first text becomes the shown prefix, marker follows
   it, later texts drop, files keep position). See
   sla/GAPS.md G342. *)

type content = Text of string | File of Json.t

type result = { content : content list; metadata : (string * Json.t) list }

type limits = { mutable max_lines : int; mutable max_bytes : int }

type t = { directory : string; limits : limits }

let create ~data ?(max_lines = 2_000) ?(max_bytes = 50 * 1024) () =
  {
    directory = data ^ "/tool-output";
    limits = { max_lines; max_bytes };
  }

let count_lines text =
  if text = "" then 0
  else
    let count = ref 0 in
    String.iter (fun c -> if c = '\n' then incr count) text;
    if text.[String.length text - 1] = '\n' then !count else !count + 1

let after_lines text count =
  let rec go i seen =
    if seen >= count then i
    else if i >= String.length text then String.length text
    else if text.[i] = '\n' then go (i + 1) (seen + 1)
    else go (i + 1) seen
  in
  go 0 0

let truncate t result =
  if List.mem_assoc "truncated" result.metadata then result
  else
    let result =
      {
        result with
        metadata =
          List.filter (fun (key, _) -> key <> "truncated") result.metadata;
      }
    in
    let text =
      List.fold_left
        (fun joined item ->
          match item with
          | File _ -> joined
          | Text text ->
              if joined = "" || joined.[String.length joined - 1] = '\n'
              then joined ^ text
              else joined ^ "\n" ^ text)
        "" result.content
    in
    let limits = t.limits in
    let total_lines = count_lines text in
    if total_lines <= limits.max_lines && String.length text <= limits.max_bytes
    then
      {
        result with
        metadata = result.metadata @ [ ("truncated", Json.Bool false) ];
      }
    else
      let end_ =
        min (after_lines text limits.max_lines) limits.max_bytes
      in
      let shown =
        let stop =
          if end_ >= 2 && String.sub text (end_ - 2) 2 = "\r\n" then end_ - 2
          else if end_ >= 1 && text.[end_ - 1] = '\n' then end_ - 1
          else end_
        in
        String.sub text 0 stop
      in
      let file = t.directory ^ "/tool_stub" in
      let shown_lines = count_lines (String.sub text 0 end_) in
      let last_line_cut =
        shown_lines > 0
        && String.length shown < String.length text
        && text.[String.length shown] <> '\n'
        && not
             (String.length text - String.length shown >= 2
             && String.sub text (String.length shown) 2 = "\r\n")
      in
      let range =
        if shown_lines = 0 then "0 lines"
        else Printf.sprintf "lines 1-%d" shown_lines
      in
      let marker =
        Printf.sprintf "[showing %s of %d%s; %s]" range total_lines
          (if last_line_cut then " (last line cut)" else "")
          ("full output saved to " ^ file)
      in
      let seen_text = ref false in
      let bounded =
        List.concat_map
          (fun item ->
            match item with
            | File _ -> [ item ]
            | Text _ ->
                if !seen_text then []
                else begin
                  seen_text := true;
                  [ Text shown; Text marker ]
                end)
          result.content
      in
      let bounded =
        if !seen_text then bounded else bounded @ [ Text marker ]
      in
      {
        content = bounded;
        metadata =
          result.metadata
          @ [ ("truncated", Json.Bool true); ("outputPath", Json.String file) ];
      }
