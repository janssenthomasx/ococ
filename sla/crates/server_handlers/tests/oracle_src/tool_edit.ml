(* Oracle stub for Tool_edit: the file_diff record and status
   rendering copied from lib/tool_edit.ml. *)

type status = Added | Deleted | Modified

let status_to_string = function
  | Added -> "added"
  | Deleted -> "deleted"
  | Modified -> "modified"

type file_diff = {
  file : string;
  patch : string;
  additions : int;
  deletions : int;
  status : status;
}
