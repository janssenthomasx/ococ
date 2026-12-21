type t = { home : string; data : string; cache : string; config : string; state : string; tmp : string; bin : string; log : string; repos : string; db : string }
let of_env _getenv = { home="/home"; data="/data"; cache="/cache"; config="/config"; state="/state"; tmp="/tmp"; bin="/bin"; log="/log"; repos="/repos"; db="/db" }
let current () = of_env (fun _ -> None)
let join a b = if a = "" then b else if String.length a > 0 && a.[String.length a - 1] = '/' then a ^ b else a ^ "/" ^ b
let ensure_directories _paths = ()
let ensure_dirs _paths = ()
let entries paths = [("home", paths.home); ("data", paths.data)]
let get paths name = match name with "home" -> Some paths.home | "data" -> Some paths.data | _ -> None
let home paths = paths.home
let data paths = paths.data
let cache paths = paths.cache
let config paths = paths.config
let state paths = paths.state
let log paths = paths.log
let join_all base parts = List.fold_left Filename.concat base parts
