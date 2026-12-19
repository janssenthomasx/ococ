(* Oracle for config_watch: lib/config_watch.ml over
   lib/config_discovery.ml + lib/global_paths.ml. Synthetic
   sources cover the plan branches; one case runs the real
   discover over the fixture tree. Runner chdirs into
   $FIXDIR/proj. *)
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
let fixdir = Sys.getenv "FIXDIR"
let in_fix name = Filename.concat fixdir name

let target_canon = function
  | Config_watch.Directory { path; ignore } ->
      "dir(" ^ esc path ^ ")[" ^ String.concat ";" (List.map esc ignore) ^ "]"
  | Config_watch.Entries { path; names } ->
      "entries(" ^ esc path ^ ")[" ^ String.concat ";" (List.map esc names) ^ "]"

let plan_case sources tag =
  Printf.printf "plan[%s]=%s\n" tag
    (String.concat " | " (List.map target_canon (Config_watch.plan sources)))

let sources ?system ?global ?explicit ?(direct = []) ?(project = [])
    ?(claude = []) ?(agents = []) () : Config_discovery.sources =
  { system; global; explicit; direct; project; claude; agents }

let () =
  Printf.printf "ignored=%s\n"
    (String.concat "," Config_watch.ignored_directories);
  Printf.printf "globs=%s\n"
    (String.concat ";" (List.map esc Config_watch.ignore_globs));
  let contains_case p c tag =
    Printf.printf "contains[%s]=%s\n" tag (bool_s (Config_watch.contains p c))
  in
  contains_case "/a/b" "/a/b" "same";
  contains_case "/a/b" "/a/b/c" "under";
  contains_case "/a/b" "/a/bc" "prefix-not-under";
  contains_case "/" "/anything" "root";
  contains_case "/a/b/" "/a/b/c" "trailing";
  contains_case "/a/./b" "/a/b/c" "dots";
  contains_case "rel" "rel/x" "relative";
  contains_case "/a/b" "/a" "parent-is-child";
  plan_case (sources ()) "empty";
  plan_case (sources ~system:("/etc/opencode", true) ()) "system-dir";
  plan_case (sources ~system:("/etc/opencode", false) ()) "system-nodir";
  plan_case (sources ~global:"/g/config" ()) "global";
  plan_case
    (sources ~system:("/etc/opencode", true) ~global:"/g/config"
       ~direct:[ "/g/config/opencode.json"; "/p/opencode.json" ]
       ~project:[ ("/p/.opencode", true); ("/q/.opencode", false) ]
       ~claude:[ "/p/.claude" ] ~agents:[ "/p/.agents" ]
       ~explicit:"/x/custom.json" ())
    "full";
  plan_case
    (sources ~global:"/g/config"
       ~direct:
         [
           "/g/config/opencode.json";
           "/g/config/sub/opencode.jsonc";
           "/g/config";
           "/other/opencode.json";
           "/other/opencode.jsonc";
           "/other/opencode.json";
         ]
       ())
    "covered-and-dup";
  plan_case
    (sources
       ~project:
         [ ("/p/.opencode", true); ("/p/.opencode", true); ("/p/sub/.opencode", false) ]
       ~direct:[ "/p/.opencode/opencode.json"; "/p/sub/opencode.json" ] ())
    "dup-targets";
  plan_case
    (sources ~direct:[ "rel/opencode.json"; "/abs/opencode.json"; "rel/opencode.jsonc" ] ())
    "relative-files";
  let paths =
    Global_paths.of_env (fun n -> List.assoc_opt n [ ("HOME", in_fix "home") ])
  in
  let discovered =
    Config_discovery.discover ~paths ~start:(in_fix "proj/a/b/c") ()
  in
  plan_case discovered "discovered";
  let inputs_case sources references tag probes =
    let pred = Config_watch.inputs sources references in
    Printf.printf "inputs[%s]=%s\n" tag
      (String.concat ";"
         (List.map (fun f -> esc f ^ ":" ^ bool_s (pred f)) probes))
  in
  inputs_case discovered [] "discovered"
    [
      in_fix "proj/a/opencode.json";
      in_fix "proj/a/OPENCODE.JSON";
      in_fix "proj/a/b/c/opencode.jsonc";
      in_fix "home/.config/opencode/opencode.json";
      in_fix "proj/nope.json";
      "/etc/opencode/opencode.json";
    ];
  inputs_case
    (sources ~global:"/g/config" ~project:[ ("/p/.opencode", false) ]
       ~explicit:"/x/custom.json" ())
    [ "/refs/one.json" ] "synthetic"
    [
      "/g/config";
      "/g/config/opencode.jsonc";
      "/p/.opencode/opencode.json";
      "/x/custom.json";
      "/refs/one.json";
      "/refs/two.json";
      "rel/refs/one.json";
    ];
  let pred =
    Config_watch.inputs
      ~real_path:(fun p -> if p = "/refs/one.json" then "/real/one.json" else p)
      (sources ()) [ "/refs/one.json" ]
  in
  Printf.printf "inputs[realpath]=%s\n"
    (String.concat ";"
       (List.map
          (fun f -> esc f ^ ":" ^ bool_s (pred f))
          [ "/refs/one.json"; "/real/one.json"; "/real/two.json" ]))
