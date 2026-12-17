(* Locating a system [bun]. The original ships on Bun, so it never
   looks; this build must not bundle it (user rule) and uses the
   system one for provider requests (free gateway fingerprint),
   codemode and the plugin host. PATH alone misses the common
   installs: the official bun installer puts it in ~/.bun/bin and
   only edits shell rc files, so non-login shells, systemd units
   and GUI-launched processes often have a PATH without it while
   bun is installed. Search PATH first, then the well-known
   install locations. *)

let executable candidate =
  try
    Unix.access candidate [ Unix.X_OK ];
    Some candidate
  with Unix.Unix_error _ -> None

let in_dirs dirs name =
  List.find_map
    (fun dir ->
      let dir = if dir = "" then "." else dir in
      executable (Filename.concat dir name))
    dirs

let path_dirs = function
  | None -> []
  | Some path -> String.split_on_char ':' path

(* Well-known bun install locations, in order: BUN_INSTALL (the
   installer's own override), ~/.bun/bin (official installer),
   ~/.local/bin, /usr/local/bin, Homebrew, ~/.opencode/bin (where
   the original installer drops its binary; users often keep bun
   beside it). *)
let common_dirs ?(getenv = Sys.getenv_opt) () =
  let home = getenv "HOME" in
  let under suffix =
    match home with
    | Some home when home <> "" -> [ Filename.concat home suffix ]
    | _ -> []
  in
  (match getenv "BUN_INSTALL" with
   | Some dir when dir <> "" -> [ Filename.concat dir "bin" ]
   | _ -> [])
  @ under ".bun/bin"
  @ under ".local/bin"
  @ [ "/usr/local/bin"; "/opt/homebrew/bin" ]
  @ under ".opencode/bin"

let find ?path ?getenv () =
  let path =
    match path with Some p -> Some p | None -> Sys.getenv_opt "PATH"
  in
  match in_dirs (path_dirs path) "bun" with
  | Some _ as found -> found
  | None -> in_dirs (common_dirs ?getenv ()) "bun"

let present ?path ?getenv () =
  Option.is_some (find ?path ?getenv ())
