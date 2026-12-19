(* Oracle for which_util: lib/which_util.ml. Runner sets
   FIXDIR and process PATH=$FIXDIR/binB. *)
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
let bin_a = Filename.concat fixdir "binA"
let bin_b = Filename.concat fixdir "binB"

let exec_case path tag =
  Printf.printf "is_executable[%s]=%s\n" tag
    (bool_s (Which_util.is_executable path))

let which_case env bin cmd tag =
  Printf.printf "which[%s]=%s\n" tag
    (opt_esc (Which_util.which ?env ?bin cmd))

let () =
  exec_case (Filename.concat bin_a "mycmd") "exec";
  exec_case (Filename.concat bin_a "plain") "plain";
  exec_case (Filename.concat bin_a "dircmd") "dir";
  exec_case (Filename.concat bin_a "missing") "missing";
  exec_case (Filename.concat bin_a "linkcmd") "symlink-exec";
  Printf.printf "alias=%s\n" (bool_s (Which_util.is_app_execution_alias "x"));
  let path_ab = bin_a ^ ":" ^ bin_b in
  which_case (Some [ ("PATH", path_ab) ]) None "mycmd" "path-ab";
  which_case (Some [ ("PATH", bin_b) ]) None "mycmd" "path-b";
  which_case (Some [ ("PATH", bin_a) ]) None "onlyb" "not-in-a";
  which_case (Some [ ("PATH", bin_a) ]) (Some bin_b) "onlyb" "bin-append";
  which_case (Some [ ("PATH", "") ]) (Some bin_b) "onlyb" "bin-empty-base";
  which_case (Some [ ("PATH", bin_a) ]) (Some "") "mycmd" "bin-empty";
  which_case (Some [ ("Path", bin_b) ]) None "onlyb" "Path-casing";
  which_case (Some []) None "onlyb" "sys-fallback";
  which_case None None "onlyb" "sys-env";
  which_case (Some [ ("PATH", ":" ^ bin_a) ]) None "mycmd" "empty-elem";
  which_case (Some [ ("PATH", ":") ]) None "mycmd" "only-empty-elems";
  which_case (Some [ ("PATH", bin_a) ]) None
    (Filename.concat bin_a "mycmd") "slash-exec";
  which_case (Some [ ("PATH", bin_a) ]) None
    (Filename.concat bin_a "plain") "slash-plain";
  which_case (Some [ ("PATH", bin_a) ]) None "./mycmd" "slash-dot";
  which_case (Some [ ("PATH", bin_a) ]) None "plain" "plain-in-path";
  which_case (Some [ ("PATH", bin_a) ]) None "dircmd" "dir-in-path";
  which_case (Some [ ("PATH", bin_a) ]) None "linkcmd" "symlink-in-path"
