(* Oracle for config_discovery: lib/config_discovery.ml over
   lib/global_paths.ml. Runner builds the fixture tree under
   $FIXDIR and chdirs into $FIXDIR/proj so relative starts
   resolve identically on both sides. *)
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

let opt_esc = function Some s -> esc s | None -> "-"
let bool_s b = if b then "true" else "false"
let fixdir = Sys.getenv "FIXDIR"
let in_fix name = Filename.concat fixdir name

let paths =
  Global_paths.of_env (fun n ->
      List.assoc_opt n [ ("HOME", in_fix "home") ])

let sources_canon (s : Config_discovery.sources) =
  let system =
    match s.system with
    | Some (path, is_dir) -> esc path ^ ":" ^ bool_s is_dir
    | None -> "-"
  in
  let strs l = "[" ^ String.concat ";" (List.map esc l) ^ "]" in
  let project =
    "["
    ^ String.concat ";"
        (List.map (fun (p, b) -> esc p ^ ":" ^ bool_s b) s.project)
    ^ "]"
  in
  Printf.sprintf "system=%s global=%s explicit=%s direct=%s project=%s claude=%s agents=%s"
    system (opt_esc s.global) (opt_esc s.explicit) (strs s.direct) project
    (strs s.claude) (strs s.agents)

let discover_case ?(global_enabled = true) ?(project_enabled = true)
    ?(claude_enabled = true) ?explicit start tag =
  Printf.printf "discover[%s]=%s\n" tag
    (sources_canon
       (Config_discovery.discover ~global_enabled ~project_enabled
          ~claude_enabled ?explicit ~paths ~start ()))

let () =
  Printf.printf "names=%s\n" (String.concat "," Config_discovery.names);
  let norm_case p tag =
    Printf.printf "normalize[%s]=%s\n" tag (esc (Config_discovery.normalize p))
  in
  norm_case "/a/b/../c" "abs";
  norm_case "rel/path" "rel";
  norm_case "" "empty";
  norm_case "/" "root";
  norm_case "/a//b/./c/" "dots";
  let resolve_case p tag =
    Printf.printf "resolve[%s]=%s\n" tag (esc (Config_discovery.resolve p))
  in
  resolve_case (in_fix "proj/a") "dir";
  resolve_case (in_fix "proj/linkdir") "symlink-dir";
  resolve_case (in_fix "proj/linkdir/b") "symlink-component";
  resolve_case (in_fix "proj/missing") "missing";
  resolve_case (in_fix "proj/dangling") "dangling";
  resolve_case (in_fix "proj/loop1") "loop";
  resolve_case (in_fix "proj/a/../a") "dots";
  resolve_case "a" "relative";
  let parent_case p tag =
    Printf.printf "parent[%s]=%s\n" tag (esc (Config_discovery.parent p))
  in
  parent_case "/a/b" "abs";
  parent_case "/" "root";
  parent_case "/a" "one";
  parent_case "rel" "rel";
  Printf.printf "up=%s\n"
    (String.concat ";"
       (List.map esc (Config_discovery.directories_up (in_fix "proj/a/b/c"))));
  Printf.printf "up_root=%s\n"
    (String.concat ";" (List.map esc (Config_discovery.directories_up "/")));
  Printf.printf "dedup=%s\n"
    (String.concat ","
       (Config_discovery.dedup [ "a"; "b"; "a"; "c"; "b"; "a" ]));
  Printf.printf "global_files=%s\n"
    (String.concat ";"
       (List.map esc (Config_discovery.global_files paths)));
  discover_case (in_fix "proj/a/b/c") "deep";
  discover_case (in_fix "proj/a/b") "mid";
  discover_case (in_fix "proj") "proj-root";
  discover_case paths.config "at-config";
  discover_case (in_fix "home") "at-home";
  discover_case (in_fix "proj/linkdir/b") "via-symlink";
  discover_case "a/b/c" "relative-start";
  discover_case ~global_enabled:false (in_fix "proj/a/b/c") "no-global";
  discover_case ~project_enabled:false (in_fix "proj/a/b/c") "no-project";
  discover_case ~claude_enabled:false (in_fix "proj/a/b/c") "no-claude";
  discover_case ~explicit:(in_fix "elsewhere/custom.json")
    (in_fix "proj/a/b/c") "explicit";
  discover_case ~explicit:"rel/custom.json" (in_fix "proj/a/b/c")
    "explicit-rel";
  discover_case ~global_enabled:false ~project_enabled:false
    (in_fix "proj/a/b/c") "bare"
