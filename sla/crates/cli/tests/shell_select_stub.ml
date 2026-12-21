let name path = let base = match String.rindex_opt path '/' with Some i -> String.sub path (i+1) (String.length path-i-1) | None -> path in
  let base = String.lowercase_ascii base in if String.length base>4 && String.sub base (String.length base-4) 4=".exe" then String.sub base 0 (String.length base-4) else base
type mode = Compat | Native
let uname_field _field = ""
let resolve_service shell _mode = shell
