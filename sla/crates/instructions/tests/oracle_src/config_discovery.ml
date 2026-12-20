(* Verbatim extract of lib/config_discovery.ml: join/is_dir/exists/normalize/resolve (16-38). *)
let join = Global_paths.join

let is_dir path = try Sys.is_directory path with Sys_error _ -> false

let exists path = Sys.file_exists path

let normalize path =
  let absolute =
    if String.length path > 0 && path.[0] = '/' then path
    else join (Sys.getcwd ()) path
  in
  let parts = String.split_on_char '/' absolute in
  let rec go acc = function
    | [] -> List.rev acc
    | "" :: rest | "." :: rest -> go acc rest
    | ".." :: rest -> (
        match acc with _ :: tail -> go tail rest | [] -> go [] rest)
    | part :: rest -> go (part :: acc) rest
  in
  "/" ^ String.concat "/" (go [] parts)

let resolve path =
  try Unix.realpath path with Unix.Unix_error _ -> normalize path
