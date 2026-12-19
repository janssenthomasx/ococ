(* Oracle for fs_util: Unix.stat / Unix.access. Runner sets FIXDIR. *)
let bool_s b = if b then "true" else "false"
let fixdir = Sys.getenv "FIXDIR"
let in_fix name = Filename.concat fixdir name

let stat_case path tag =
  let stat_s =
    try
      let st = Unix.stat path in
      Printf.sprintf "dir:%s,file:%s,mode:%d"
        (bool_s (st.Unix.st_kind = Unix.S_DIR))
        (bool_s (st.Unix.st_kind = Unix.S_REG))
        st.Unix.st_perm
    with Unix.Unix_error _ -> "-"
  in
  let xok =
    try
      Unix.access path [ Unix.X_OK ];
      true
    with Unix.Unix_error _ -> false
  in
  Printf.printf "stat[%s]=%s,xok:%s\n" tag stat_s (bool_s xok)

let () =
  stat_case (in_fix "dir1") "dir";
  stat_case (in_fix "file1") "file";
  stat_case (in_fix "exec1") "exec";
  stat_case (in_fix "linkdir") "linkdir";
  stat_case (in_fix "linkexec") "linkexec";
  stat_case (in_fix "dangling") "dangling";
  stat_case (in_fix "loop") "loop";
  stat_case (in_fix "missing") "missing";
  stat_case "" "empty"
