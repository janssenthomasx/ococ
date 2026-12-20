(* Mirror stub for the formatter differential:
   Tool_edit.mkdir_p (lib/tool_edit.ml) with
   Tool_read.dirname inlined verbatim (lib/tool_read.ml). *)

let dirname path =
  match String.rindex_opt path '/' with
  | None -> "."
  | Some 0 -> "/"
  | Some i -> String.sub path 0 i

let rec mkdir_p dir =
  if dir = "" || dir = "." || dir = "/" then ()
  else if Sys.file_exists dir then ()
  else (
    mkdir_p (dirname dir);
    Unix.mkdir dir 0o755)
