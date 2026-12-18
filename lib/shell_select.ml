(* shell/select.ts: configured/environment shell resolution.
   Windows branches (gitbash, COMSPEC, app execution aliases) keep
   their shape behind [platform]; the Linux target resolves through
   executable checks and PATH like the original unix path. *)

type platform = Unix | Darwin | Win32

let platform =
  match Sys.os_type with
  | "Win32" | "Cygwin" -> Win32
  | _ -> (
      try
        let channel = Unix.open_process_in "uname -s 2>/dev/null" in
        let line = try input_line channel with End_of_file -> "" in
        ignore (Unix.close_process_in channel);
        if line = "Darwin" then Darwin else Unix
      with _ -> Unix)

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
  platform = Win32
  ||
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

let find_executable ?bin name = Which_util.which ?bin name

let is_file path =
  try (Unix.stat path).Unix.st_kind = Unix.S_REG with Unix.Unix_error _ -> false

let rooted file =
  let path = windows_path file in
  Filename.is_relative path = false
  || (String.length path >= 3 && path.[1] = ':' && path.[2] = '/')

let gitbash ?options_gitbash ?bin () =
  if platform <> Win32 then None
  else
    match options_gitbash with
    | Some file -> Some file
    | None -> (
        match find_executable ?bin "git" with
        | None -> None
        | Some git ->
            let file =
              Filename.concat
                (Filename.dirname (Filename.dirname git))
                (Filename.concat "bin" "bash.exe")
            in
            try
              if (Unix.stat file).Unix.st_size > 0 then Some file else None
            with Unix.Unix_error _ -> None)

let full ?options_gitbash ?bin file =
  if platform <> Win32 then file
  else
    let shell = windows_path file in
    if Filename.dirname shell <> "." then
      if String.length shell > 0 && shell.[0] = '/' && name shell = "bash"
      then Option.value (gitbash ?options_gitbash ?bin ()) ~default:shell
      else shell
    else if name shell = "bash" then
      match gitbash ?options_gitbash ?bin () with
      | Some file -> file
      | None -> Option.value (find_executable ?bin shell) ~default:shell
    else Option.value (find_executable ?bin shell) ~default:shell

let executable ?options_gitbash ?bin file =
  let shell = full ?options_gitbash ?bin file in
  if rooted shell then
    if is_file shell then
      Some (try Unix.realpath shell with _ -> shell)
    else None
  else find_executable ?bin shell

let win ?options_gitbash ?bin () =
  let candidates =
    [
      find_executable ?bin "pwsh";
      find_executable ?bin "powershell";
      gitbash ?options_gitbash ?bin ();
      Some (Option.value (Sys.getenv_opt "COMSPEC") ~default:"cmd.exe");
    ]
    |> List.filter_map Fun.id
    |> List.map (full ?options_gitbash ?bin)
  in
  List.fold_left
    (fun acc item -> if List.mem item acc then acc else acc @ [ item ])
    [] candidates

let unix_shells () =
  let text =
    try
      let channel = open_in "/etc/shells" in
      let buffer = Buffer.create 256 in
      (try
         while true do
           Buffer.add_channel buffer channel 256
         done
       with End_of_file -> ());
      close_in channel;
      Buffer.contents buffer
    with Sys_error _ -> ""
  in
  if text <> "" then
    text |> String.split_on_char '\n'
    |> List.filter (fun line ->
           String.trim line <> ""
           && not (String.length line > 0 && line.[0] = '#'))
    |> List.fold_left
         (fun acc item -> if List.mem item acc then acc else acc @ [ item ])
         []
  else [ "/bin/bash"; "/bin/zsh"; "/bin/sh" ]

let fallback ?bin () =
  if platform = Darwin then "/bin/zsh"
  else
    match find_executable ?bin "bash" with
    | Some bash -> bash
    | None -> "/bin/sh"

let select ?options_gitbash ?bin ?compatible_only file =
  let from file =
    if
      Option.value compatible_only ~default:false && not (compatible file)
    then None
    else executable ?options_gitbash ?bin file
  in
  match Option.bind file from with
  | Some shell -> shell
  | None -> if platform = Win32 then List.hd (win ?options_gitbash ?bin ()) else fallback ?bin ()

let environment ?bin ?compatible_only () =
  select ?bin ?compatible_only (Sys.getenv_opt "SHELL")

type priority = Config | Compat

let default_configured : (string option * string) option ref = ref None
let default_compatible : (string option * string) option ref = ref None

let resolve_reset () =
  default_configured := None;
  default_compatible := None

let resolve ?options_gitbash ?bin priority config_shell =
  let compatible_only = priority = Compat in
  match config_shell with
  | Some shell -> select ?options_gitbash ?bin ~compatible_only (Some shell)
  | None ->
      if options_gitbash <> None then
        select ?options_gitbash ?bin ~compatible_only (Sys.getenv_opt "SHELL")
      else
        let cache =
          if priority = Compat then default_compatible else default_configured
        in
        match !cache with
        | Some (cached_bin, value) when cached_bin = bin -> value
        | _ ->
            let value = environment ?bin ~compatible_only () in
            cache := Some (bin, value);
            value

type item = { path : string; name : string; acceptable : bool }

let info ?options_gitbash ?bin file =
  let item = full ?options_gitbash ?bin file in
  let n = name item in
  {
    path = item;
    name = (if executable ?options_gitbash ?bin n <> None then n else item);
    acceptable = compatible item;
  }

let list ?options_gitbash ?bin () =
  let shells =
    if platform = Win32 then win ?options_gitbash ?bin () else unix_shells ()
  in
  shells
  |> List.filter (fun shell -> executable ?options_gitbash ?bin shell <> None)
  |> List.map (info ?options_gitbash ?bin)

(* Service state: configured shell via transform editors, reload
   replays them; resolve reads the current value afresh. *)
type t = {
  mutable shell : string option;
  mutable transforms : (string option ref -> unit) list;
  bin : string option;
  options_gitbash : string option;
  on_updated : unit -> unit;
}

let create ?bin ?options_gitbash ?(on_updated = fun () -> ()) () =
  { shell = None; transforms = []; bin; options_gitbash; on_updated }

let reload t =
  let before = t.shell in
  let editor = ref None in
  List.iter (fun transform -> transform editor) t.transforms;
  t.shell <- !editor;
  if t.shell <> before then t.on_updated ()

let transform t editor =
  t.transforms <- t.transforms @ [ (fun cell -> editor (fun shell -> cell := Some shell)) ];
  reload t

let resolve_service t priority =
  resolve ?options_gitbash:t.options_gitbash ?bin:t.bin priority t.shell

let list_service t = list ?options_gitbash:t.options_gitbash ?bin:t.bin ()
