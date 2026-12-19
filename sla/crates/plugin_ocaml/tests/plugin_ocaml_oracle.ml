(* Differential oracle for plugin_ocaml. Pure functions direct;
   classify/resolve use real temp files (executable bit set) so
   the SLA side can mirror the probe results through
   plugin_classify_with / plugin_resolve_entry_with. *)

open Plugin_ocaml

let kind = function
  | Ocaml_executable -> "Ocaml_executable"
  | Js_entry -> "Js_entry"
  | Ocaml_source -> "Ocaml_source"
  | Other -> "Other"

let opt = function None -> "-" | Some s -> s

let () =
  let paths =
    [
      "plugin.js"; "PLUGIN.JS"; "a/b/c.mjs"; "x.cjs"; "x.jsx"; "x.ts";
      "x.tsx"; "x.mts"; "x.cts"; "x.TS"; "x.js.map"; "js"; ".js";
      "x.ml"; "x.ML"; "dir/x.ml"; "server"; "tui"; "index"; "x.txt";
      ""; "a/b/"; "x.mli"; "x.json"; "x.jsx.bak"; "UPPER.MJS";
    ]
  in
  List.iteri
    (fun i p ->
      Printf.printf "js %d %s\n" i (if has_js_extension p then "true" else "false");
      Printf.printf "classify %d %s\n" i (kind (classify p));
      Printf.printf "mig %d %s\n" i (migration_error p);
      Printf.printf "tuimig %d %s\n" i (tui_migration_error p);
      Printf.printf "srcerr %d %s\n" i (source_error p))
    paths;
  (* classify with a real executable file *)
  let dir = Filename.temp_file "ococ-plugin" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let mk name exec =
    let path = Filename.concat dir name in
    let oc = open_out path in
    output_string oc "#!/bin/sh\n";
    close_out oc;
    Unix.chmod path (if exec then 0o755 else 0o644);
    path
  in
  let server = mk "server" true in
  let _index = mk "index" false in
  let _tui = mk "tui" true in
  let plain = mk "plain" false in
  let script_js = mk "evil.js" true in
  Printf.printf "classify-exec server %s\n" (kind (classify server));
  Printf.printf "classify-exec plain %s\n" (kind (classify plain));
  Printf.printf "classify-exec evil.js %s\n" (kind (classify script_js));
  Printf.printf "classify-exec dir %s\n" (kind (classify dir));
  Printf.printf "resolve-server %s\n" (opt (resolve_server_entry dir));
  Printf.printf "resolve-tui %s\n" (opt (resolve_tui_entry dir));
  Printf.printf "resolve-custom %s\n"
    (opt (resolve_entry dir [ "nope"; "index"; "tui" ]));
  Printf.printf "resolve-none %s\n" (opt (resolve_entry dir [ "nope" ]));
  (* Filename.concat shapes the port reproduces *)
  List.iter
    (fun (d, b) -> Printf.printf "concat [%s] [%s] = [%s]\n" d b (Filename.concat d b))
    [ ("a", "b"); ("a/", "b"); ("", "b"); ("a", "/abs"); ("/", "b"); ("a//", "b") ]
