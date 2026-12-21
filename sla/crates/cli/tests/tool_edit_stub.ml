type status = Modified | Added | Deleted
type file_diff = { file : string; additions : int; deletions : int; patch : string; status : status }
let file_diff ?(status=Modified) path _before _after = { file=path; additions=0; deletions=0; patch=""; status }
let status_to_string = function Modified -> "modified" | Added -> "added" | Deleted -> "deleted"
