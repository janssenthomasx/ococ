type status = Modified | Added | Deleted
type diff = { additions : int; deletions : int; patch : string }
let file_diff ~status:_ _path _before _after = { additions=0; deletions=0; patch="" }
