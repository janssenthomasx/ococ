(* Oracle for bun_path: lib/bun_path.ml. Runner sets FIXDIR,
   process PATH=$FIXDIR/pathbin2 and HOME=$FIXDIR/home4. *)
let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" b))
    s;
  Buffer.contents buf

let bool_s b = if b then "true" else "false"
let opt_esc = function Some s -> esc s | None -> "-"
let fixdir = Sys.getenv "FIXDIR"
let in_fix name = Filename.concat fixdir name
let dirs_canon dirs = "[" ^ String.concat ";" (List.map esc dirs) ^ "]"

let common_case env tag =
  Printf.printf "common_dirs[%s]=%s\n" tag
    (dirs_canon
       (Bun_path.common_dirs ~getenv:(fun n -> List.assoc_opt n env) ()))

let find_case path env tag =
  let getenv =
    match env with
    | Some pairs -> fun n -> List.assoc_opt n pairs
    | None -> Sys.getenv_opt
  in
  Printf.printf "find[%s]=%s,present:%s\n" tag
    (opt_esc (Bun_path.find ?path ~getenv ()))
    (bool_s (Bun_path.present ?path ~getenv ()))

let exec_case path tag =
  Printf.printf "executable[%s]=%s\n" tag (opt_esc (Bun_path.executable path))

let () =
  exec_case (Filename.concat (in_fix "pathbin2") "bun") "exec";
  exec_case (Filename.concat (in_fix "pathbin") "bun") "nonexec";
  exec_case (Filename.concat (in_fix "pathbin3") "bun") "dir";
  exec_case (Filename.concat (in_fix "emptydir") "bun") "missing";
  common_case [ ("HOME", in_fix "home") ] "home";
  common_case [ ("HOME", "") ] "home-empty";
  common_case [] "no-home";
  common_case
    [ ("HOME", in_fix "home"); ("BUN_INSTALL", in_fix "install") ]
    "install";
  common_case [ ("HOME", in_fix "home"); ("BUN_INSTALL", "") ] "install-empty";
  find_case (Some (in_fix "pathbin2")) (Some [ ("HOME", in_fix "home") ]) "path-wins";
  find_case (Some (in_fix "pathbin")) (Some [ ("HOME", in_fix "home") ]) "path-nonexec-falls";
  find_case (Some (in_fix "pathbin3")) (Some [ ("HOME", in_fix "home") ]) "path-dir";
  find_case (Some (in_fix "emptydir")) (Some [ ("HOME", in_fix "home") ]) "bun-bin";
  find_case (Some (in_fix "emptydir")) (Some [ ("HOME", in_fix "home2") ]) "local-bin";
  find_case (Some (in_fix "emptydir")) (Some [ ("HOME", in_fix "home3") ]) "opencode-bin";
  find_case (Some (in_fix "emptydir")) (Some [ ("HOME", in_fix "home4") ]) "nowhere";
  find_case (Some (in_fix "emptydir"))
    (Some [ ("HOME", in_fix "home4"); ("BUN_INSTALL", in_fix "install") ])
    "install-dir";
  find_case (Some "") (Some [ ("HOME", in_fix "home") ]) "path-empty-string";
  find_case None (Some [ ("HOME", in_fix "home4") ]) "sys-path";
  find_case (Some (in_fix "emptydir")) None "sys-env-home"
