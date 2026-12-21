let names = [ "opencode.json"; "opencode.jsonc" ]
let normalize path =
  let parts = String.split_on_char '/' path in
  let rec go acc = function
    | [] -> List.rev acc
    | "" :: rest -> go acc rest
    | "." :: rest -> go acc rest
    | ".." :: rest -> go (match acc with _::t -> t | [] -> []) rest
    | part :: rest -> go (part :: acc) rest
  in
  let joined = String.concat "/" (go [] parts) in
  if String.length path > 0 && path.[0] = '/' then "/" ^ joined else joined
let dedup items =
  List.fold_left (fun acc item -> if List.mem item acc then acc else acc @ [item]) [] items
type sources = { system : (string * bool) option; global : string option; explicit : string option; direct : string list; project : (string * bool) list; claude : string list; agents : string list }
let empty_sources = { system=None; global=None; explicit=None; direct=[]; project=[]; claude=[]; agents=[] }
let discover ~paths:_ ~start:_ ~project_enabled:_ ~claude_enabled:_ ?explicit:_ () = empty_sources
let agents _sources = []
let claude _sources = []
let join a b = if a = "" then b else if String.length a > 0 && a.[String.length a - 1] = '/' then a ^ b else a ^ "/" ^ b
