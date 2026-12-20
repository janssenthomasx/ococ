type status = Added | Deleted | Modified

let status_to_string = function
  | Added -> "added"
  | Deleted -> "deleted"
  | Modified -> "modified"

(* FileDiff.Info *)
type file_diff = {
  file : string;
  patch : string;
  additions : int;
  deletions : int;
  status : status;
}
