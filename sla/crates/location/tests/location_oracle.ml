(* Oracle for location: lib/location.ml. Runner sets FIXDIR. *)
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

let is_dir_case path tag =
  Printf.printf "is_dir[%s]=%s\n" tag (bool_s (Location.is_dir path))

(* bind with a recording resolver: captures persist/local. *)
let decision_case host_available workspace_id directory tag =
  let seen = ref ("?", "?") in
  let resolve _directory ~persist ~local =
    seen := (bool_s local, bool_s persist);
    Location.resolve_remote _directory ~persist ~local
  in
  let _t =
    Location.bind ~host_available ~resolve
      { Location.directory; workspace_id }
  in
  let local, persist = !seen in
  Printf.printf "decision[%s]=local:%s,persist:%s\n" tag local persist

let project_canon (p : Location.project) =
  "(" ^ esc p.Location.id ^ "," ^ esc p.Location.directory ^ ","
  ^ esc p.Location.canonical ^ ")"

let vcs_canon = function
  | Some (v : Location.vcs) ->
      "(" ^ esc v.Location.type_ ^ "," ^ esc v.Location.store ^ ")"
  | None -> "-"

let resolved_canon (r : Location.resolved_project) =
  "project:" ^ project_canon r.Location.project ^ ",vcs:"
  ^ vcs_canon r.Location.vcs

let t_canon (t : Location.t) =
  "dir:" ^ esc t.Location.directory ^ ",ws:"
  ^ opt_esc t.Location.workspace_id ^ ",project:"
  ^ project_canon t.Location.project ^ ",vcs:" ^ vcs_canon t.Location.vcs

let bind_remote_case host_available workspace_id directory tag =
  let t =
    Location.bind ~host_available ~resolve:Location.resolve_remote
      { Location.directory; workspace_id }
  in
  Printf.printf "bind_remote[%s]=%s\n" tag (t_canon t)

let () =
  is_dir_case (in_fix "dir1") "dir";
  is_dir_case (in_fix "file1") "file";
  is_dir_case (in_fix "missing") "missing";
  is_dir_case (in_fix "linkdir") "symlink-dir";
  is_dir_case "" "empty";
  is_dir_case fixdir "fixdir";
  decision_case true None (in_fix "dir1") "host,nows,isdir";
  decision_case true None (in_fix "file1") "host,nows,notdir";
  decision_case false None (in_fix "dir1") "nohost,nows,isdir";
  decision_case false None (in_fix "file1") "nohost,nows,notdir";
  decision_case true (Some "ws1") (in_fix "dir1") "host,ws,isdir";
  decision_case true (Some "ws1") (in_fix "file1") "host,ws,notdir";
  decision_case false (Some "ws1") (in_fix "dir1") "nohost,ws,isdir";
  decision_case false (Some "ws1") (in_fix "file1") "nohost,ws,notdir";
  Printf.printf "resolve_remote=%s\n"
    (resolved_canon
       (Location.resolve_remote (in_fix "dir1") ~persist:false ~local:false));
  bind_remote_case true None (in_fix "dir1") "local-dir";
  bind_remote_case false (Some "ws1") (in_fix "file1") "remote-file";
  bind_remote_case true None (in_fix "missing") "local-missing"
