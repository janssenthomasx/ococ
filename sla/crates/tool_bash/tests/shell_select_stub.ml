(* Face stub for lib/shell_select.ml: the real module
   reads the platform through a C stub (ocaml_uname_field
   in lib/pty_stubs.c), SHELL/PATH from the process
   environment and executables from the live filesystem.
   This face copies the real name/meta/args/compatible/
   rooted logic verbatim (platform fixed to Unix, as on
   the differential host) and reads environment,
   executables, files and realpaths from refs the oracle
   sets per case, mirroring the SLA SsFacts surface
   (G287). *)

type platform = Unix | Darwin | Win32

let platform = Unix

let shell_env_ref : string option ref = ref (Some "/bin/sh")
let path_env_ref : string option ref = ref (Some "/usr/bin:/bin")
let path_alt_env_ref : string option ref = ref None
let execs_ref : string list ref = ref []
let files_ref : string list ref = ref []
let realpaths_ref : (string * string) list ref = ref []

let reset () =
  shell_env_ref := Some "/bin/sh";
  path_env_ref := Some "/usr/bin:/bin";
  path_alt_env_ref := None;
  execs_ref :=
    [ "/bin/sh"; "/bin/bash"; "/usr/bin/bash"; "/usr/bin/dash" ];
  files_ref :=
    [ "/bin/sh"; "/bin/bash"; "/usr/bin/bash"; "/usr/bin/dash" ];
  realpaths_ref :=
    [ ("/bin/sh", "/usr/bin/dash"); ("/bin/bash", "/usr/bin/bash") ]

type meta = { deny : bool; login : bool; ps : bool }

let meta_table =
  [
    ("bash", { deny = false; login = true; ps = false });
    ("dash", { deny = false; login = true; ps = false });
    ("fish", { deny = true; login = true; ps = false });
    ("ksh", { deny = false; login = true; ps = false });
    ("nu", { deny = true; login = false; ps = false });
    ("powershell", { deny = false; login = false; ps = true });
    ("pwsh", { deny = false; login = false; ps = true });
    ("sh", { deny = false; login = true; ps = false });
    ("zsh", { deny = false; login = true; ps = false });
  ]

let windows_path file = String.map (fun c -> if c = '\\' then '/' else c) file

let is_windows_named file =
  let lower = String.lowercase_ascii file in
  String.contains file '\\'
  || (String.length lower >= 4
     && String.sub lower (String.length lower - 4) 4 = ".exe")
  || (String.length file >= 3
     && (match file.[0] with 'A' .. 'Z' | 'a' .. 'z' -> true | _ -> false)
     && file.[1] = ':'
     && (file.[2] = '\\' || file.[2] = '/'))

let name file =
  let base =
    if is_windows_named file then Filename.basename (windows_path file)
    else Filename.basename file
  in
  let lower = String.lowercase_ascii base in
  if
    is_windows_named file
    && String.length lower > 4
    && String.sub lower (String.length lower - 4) 4 = ".exe"
  then String.sub lower 0 (String.length lower - 4)
  else lower

let meta file = List.assoc_opt (name file) meta_table
let compatible file = match meta file with Some m -> not m.deny | None -> true
let login file = match meta file with Some m -> m.login | None -> false
let ps file = match meta file with Some m -> m.ps | None -> false

let args file command =
  match name file with
  | "cmd" -> [ "/c"; command ]
  | _ when ps file ->
      [ "-NoLogo"; "-NoProfile"; "-NonInteractive"; "-Command"; command ]
  | "zsh" -> [ "+o"; "nomatch"; "-c"; command ]
  | _ -> [ "-c"; command ]

let is_executable path = List.mem path !execs_ref

let is_file path = List.mem path !files_ref

let realpath path =
  match List.assoc_opt path !realpaths_ref with
  | Some resolved -> resolved
  | None -> path

let split_path value =
  String.split_on_char ':' value |> List.filter (fun d -> d <> "")

let find_executable ?bin cmd =
  let base =
    match !path_env_ref with
    | Some v -> v
    | None -> (match !path_alt_env_ref with Some v -> v | None -> "")
  in
  let dirs = split_path base in
  let dirs = match bin with Some b -> dirs @ [ b ] | None -> dirs in
  if String.contains cmd '/' then
    if is_executable cmd then Some cmd else None
  else
    List.find_map
      (fun dir ->
        let candidate = Filename.concat dir cmd in
        if is_executable candidate then Some candidate else None)
      dirs

let rooted file =
  let path = windows_path file in
  Filename.is_relative path = false
  || (String.length path >= 3 && path.[1] = ':' && path.[2] = '/')

let executable file =
  if rooted file then
    if is_file file then Some (realpath file) else None
  else find_executable file

let fallback () =
  match find_executable "bash" with
  | Some bash -> bash
  | None -> "/bin/sh"

let select ?compatible_only file =
  let from file =
    if
      Option.value compatible_only ~default:false && not (compatible file)
    then None
    else executable file
  in
  match Option.bind file from with
  | Some shell -> shell
  | None -> fallback ()

let environment ?compatible_only () = select ?compatible_only !shell_env_ref
