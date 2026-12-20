(* Differential oracle for the plugin crate: runs the real
   lib/plugin.ml (+ real lib/json.ml, mirror stubs for
   Config / Plugin_ocaml) against the fixture tree the
   runner builds under ./fix. Mirrors plugin_harness.sla
   line for line: same scenarios, same canonical prints. *)

open Plugin

(* ---- canonical printing (mirrored in the harness) ---- *)

let cwd = Sys.getcwd ()

let replace_all s needle repl =
  let n = String.length needle in
  if n = 0 then s
  else
    let buf = Buffer.create (String.length s) in
    let len = String.length s in
    let rec go i =
      if i >= len then ()
      else if i + n <= len && String.sub s i n = needle then begin
        Buffer.add_string buf repl;
        go (i + n)
      end
      else begin
        Buffer.add_char buf s.[i];
        go (i + 1)
      end
    in
    go 0;
    Buffer.contents buf

let strip_cwd s = replace_all s (cwd ^ "/") "@/"

let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      let n = Char.code c in
      if c = '\\' then Buffer.add_string buf "\\\\"
      else if n >= 32 && n < 127 then Buffer.add_char buf c
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" n))
    s;
  Buffer.contents buf

let hash s =
  let h = ref 5381 in
  String.iter (fun c -> h := ((!h * 33) + Char.code c) mod 1000000007) s;
  !h

let canon s =
  let s = strip_cwd s in
  let len = String.length s in
  if len <= 160 then esc s
  else
    Printf.sprintf "len=%d h=%d head=%s tail=%s" len (hash s)
      (esc (String.sub s 0 40))
      (esc (String.sub s (len - 40) 40))

let line parts = print_endline (String.concat " " parts)

let jprint j = canon (Json.to_string j)
let bool_str b = if b then "true" else "false"
let opt_c = function None -> "-" | Some s -> canon s

let parse text =
  match Json.parse text with
  | Ok v -> v
  | Error e -> failwith ("parse: " ^ text ^ " -> " ^ e.Json.message)

let nasty =
  "a\"b\\c\nd\re\tf\bg\x01h\x1fi\x7fj\x80k\xffl m~n\x0bo\x0cp"

let entry_c = function
  | Ok e -> "ok:" ^ canon (entry_target e) ^ ":" ^ jprint (entry_to_json e)
  | Error e -> "err:" ^ canon e

let op_c = function
  | Add { target; options } ->
      "add:" ^ canon target ^ ":" ^ jprint (Json.Object options)
  | Remove t -> "remove:" ^ canon t

let op_res_c = function Ok op -> op_c op | Error e -> "err:" ^ canon e

let ops_c ops =
  Printf.sprintf "n=%d [%s]" (List.length ops)
    (String.concat "|" (List.map op_c ops))

let strs_c strs =
  Printf.sprintf "n=%d [%s]" (List.length strs)
    (String.concat "|" (List.map canon strs))

let entries_c (entries, diagnostics) =
  Printf.sprintf "entries=[%s] diags=[%s]"
    (String.concat "|"
       (List.map (fun e -> jprint (entry_to_json e)) entries))
    (String.concat "|" (List.map canon diagnostics))

let pres_c f = try opt_c (f ()) with Sys_error _ -> "RAISED"

let manifest_c dir =
  try
    match package_manifest dir with
    | None -> "none"
    | Some v -> "some:" ^ jprint v
  with Sys_error _ -> "RAISED"

let manifest_string_c dir key =
  try opt_c (manifest_string (package_manifest dir) key)
  with Sys_error _ -> "RAISED"

let entrypoints_c f =
  try
    let e : entrypoints = f () in
    Printf.sprintf "server=%s tui=%s rpc=%s gui=%s gui_error=%s"
      (opt_c e.server) (opt_c e.tui) (opt_c e.rpc) (opt_c e.gui)
      (opt_c e.gui_error)
  with Sys_error _ -> "RAISED"

let infos_c (pre, post) =
  let ids infos =
    String.concat ","
      (List.map (fun i -> Option.value i.id ~default:"-") infos)
  in
  Printf.sprintf "pre=%d post=%d pre_ids=%s post_ids=%s" (List.length pre)
    (List.length post) (canon (ids pre)) (canon (ids post))

(* ---- pure scenarios ---- *)

let p01 () =
  let texts =
    [
      "\"hello\"";
      "{\"package\":\"pkg\"}";
      "{\"package\":\"pkg\",\"options\":{\"a\":1,\"b\":\"x\"}}";
      "{\"package\":\"pkg\",\"options\":[1]}";
      "{\"package\":\"pkg\",\"options\":\"s\"}";
      "{\"package\":\"pkg\",\"options\":null}";
      "{\"package\":42}";
      "{\"options\":{}}";
      "42";
      "true";
      "null";
      "[\"x\"]";
      "{\"package\":\"\"}";
      "{\"package\":\"p\",\"package\":\"q\"}";
      "{\"package\":\"p\",\"options\":{},\"extra\":[1,2]}";
    ]
  in
  List.iteri
    (fun i text ->
      line [ "P01"; string_of_int i; entry_c (decode_entry (parse text)) ])
    texts

let p02 () =
  let values =
    List.map parse
      [
        "\"hello\"";
        "{\"package\":\"pkg\",\"options\":[1]}";
        "{\"package\":\"pkg\"}";
        "42";
        "{\"package\":\"pkg\",\"options\":{\"a\":1}}";
      ]
  in
  line [ "P02"; "mixed"; entries_c (decode_entries values) ];
  line [ "P02"; "empty"; entries_c (decode_entries []) ]

let p03 () =
  line
    [
      "P03";
      "none";
      entries_c (entries_of_config { Config.plugins = None });
    ];
  line
    [
      "P03";
      "some";
      entries_c
        (entries_of_config
           {
             Config.plugins =
               Some
                 (List.map parse
                    [ "{\"package\":\"pkg\"}"; "42"; "\"x\"" ]);
           });
    ];
  line [ "P03"; "spec-json"; jprint (entry_to_json (Spec "s")) ];
  line
    [
      "P03";
      "entry-json";
      jprint
        (entry_to_json
           (Entry
              {
                package = "pkg";
                options =
                  [
                    ("a", Json.Number "1.50");
                    ("b", Json.Array [ Json.Bool true; Json.Null ]);
                  ];
              }));
    ];
  line
    [
      "P03";
      "entry-empty-opts";
      jprint (entry_to_json (Entry { package = "pkg"; options = [] }));
    ]

let p04 () =
  let cases =
    [
      Spec "pkg";
      Spec "-pkg";
      Spec "-";
      Spec "--x";
      Spec "-./rel";
      Spec "";
      Spec "-*";
      Entry { package = "pkg"; options = [ ("k", Json.String "v") ] };
    ]
  in
  List.iteri
    (fun i e ->
      line [ "P04"; string_of_int i; op_res_c (operation_of_entry e) ])
    cases

let p05 () =
  let targets =
    [
      "file:///abs/p";
      "file://rel/p";
      "file://";
      "./x";
      "../x";
      "./";
      "../";
      "pkg";
      "/abs";
      "";
      "filex://y";
      ".x";
      "..x";
    ]
  in
  List.iteri
    (fun i t ->
      line
        [
          "P05";
          string_of_int i;
          canon (resolve_target ~config_directory:"/cfg/dir" t);
        ])
    targets;
  line
    [ "P05"; "empty-dir"; canon (resolve_target ~config_directory:"" "./x") ];
  line
    [
      "P05";
      "rel-dir";
      canon (resolve_target ~config_directory:"rel/dir" "../x");
    ]

let p06 () =
  line
    [
      "P06";
      "add";
      op_c
        (operation_resolved ~config_directory:"/cfg"
           (Add { target = "./x"; options = [ ("k", Json.Number "1") ] }));
    ];
  line
    [
      "P06";
      "remove";
      op_c (operation_resolved ~config_directory:"/cfg" (Remove "./x"));
    ];
  line
    [
      "P06";
      "file";
      op_c
        (operation_resolved ~config_directory:"/cfg"
           (Add { target = "file:///a"; options = [] }));
    ]

let p07 () =
  let add t = Add { target = t; options = [] } in
  let cases =
    [
      [
        add "a";
        add "b";
        Remove "a";
        Add { target = "a"; options = [ ("k", Json.Number "2") ] };
        Remove "c";
      ];
      [ Remove "a"; add "a" ];
      [ add "a"; add "a"; Remove "a" ];
      [];
      [ add "a"; Remove "a"; Remove "a"; add "b" ];
    ]
  in
  List.iteri
    (fun i ops -> line [ "P07"; string_of_int i; ops_c (apply_operations ops) ])
    cases

let p08 () =
  let targets =
    [
      "-x";
      "*";
      "foo.*";
      "opencode.x";
      "opencode";
      "foo.*x";
      ".*";
      "-";
      "opencode.";
      "x";
      "**";
      "a.*b";
      ".*x";
    ]
  in
  List.iteri
    (fun i t ->
      line [ "P08"; string_of_int i; bool_str (is_skipped_target t) ])
    targets

let p09 () =
  let paths =
    [
      "";
      "/";
      "a";
      "a/b";
      "a//b";
      "./a";
      "a/./b";
      "a/../b";
      "../a";
      "../../a";
      "/../a";
      "/a/../../b";
      "a/b/../../..";
      ".";
      "..";
      "a/";
      "/a/";
      "..a";
      "a/..b";
      "///";
      "a///../..//b";
      "a/b/c/../../d";
      "/a/b/../../../c";
      "./";
      "../";
      "a/.";
      "a/..";
      "x//..//y";
    ]
  in
  List.iteri
    (fun i p -> line [ "P09"; string_of_int i; canon (normalize_path p) ])
    paths

let p10 () =
  List.iteri
    (fun i p -> line [ "P10"; string_of_int i; canon (absolutize p) ])
    [ "a/b"; "/a/b"; "."; ".."; "a/../b" ]

let p11 () =
  let specs =
    [
      "name";
      "name/sub";
      "name/a/b";
      "@scope/name";
      "@scope/name/sub/deep";
      "@scope";
      "@/name";
      "@s/";
      "";
      "/abs";
      "./rel";
      "@scope/";
      "name/";
      "//";
      "@a/b/c";
      "a//b";
      "@scope//x";
    ]
  in
  List.iteri
    (fun i s ->
      let r =
        match split_bare_specifier s with
        | Some (p, sub) -> "some:" ^ canon p ^ ":" ^ canon sub
        | None -> "none"
      in
      line [ "P11"; string_of_int i; r ])
    specs

let p12 () =
  let cases =
    [
      (None, "./x/*.js");
      (Some "mid", "./x/*.js");
      (Some "m", "*/*");
      (Some "", "a*b");
      (Some "long-middle", "no-star");
      (Some "a/b", "./*");
    ]
  in
  List.iteri
    (fun i (capture, target) ->
      line
        [
          "P12";
          string_of_int i;
          canon (substitute_capture capture target);
        ])
    cases

let map_match_c fields key =
  match match_map_key fields key with
  | None -> "none"
  | Some (capture, target) ->
      Printf.sprintf "some cap=%s target=%s" (opt_c capture) (jprint target)

let fields_of text =
  match parse text with Json.Object fields -> fields | _ -> []

let p13 () =
  line
    [
      "P13";
      "exact";
      map_match_c (fields_of "{\"./server\":\"./srv.js\",\"./*\":\"./lib/*.js\"}")
        "./server";
    ];
  line
    [
      "P13";
      "pattern";
      map_match_c (fields_of "{\"./server\":\"./srv.js\",\"./*\":\"./lib/*.js\"}")
        "./tui";
    ];
  line
    [
      "P13";
      "longest-prefix";
      map_match_c
        (fields_of
           "{\"./features/*.js\":\"./a/*.js\",\"./features/special/*.js\":\"./b/*.js\"}")
        "./features/special/x.js";
    ];
  line
    [
      "P13";
      "longest-key";
      map_match_c (fields_of "{\"./a/*.js\":\"./x/*.js\",\"./a/*\":\"./y/*\"}")
        "./a/b.js";
    ];
  line
    [
      "P13";
      "stable";
      map_match_c
        [ ("./a/*x", Json.String "./1/*"); ("./a/*x", Json.String "./2/*") ]
        "./a/bx";
    ];
  line
    [
      "P13";
      "empty-middle";
      map_match_c (fields_of "{\"./a/*.js\":\"./x/*.js\"}") "./a/.js";
    ];
  line
    [ "P13"; "nomatch"; map_match_c (fields_of "{\"./a\":\"./x\"}") "./b" ];
  line
    [
      "P13";
      "short";
      map_match_c (fields_of "{\"./ab*cd\":\"./x\"}") "./ab";
    ];
  line
    [
      "P13";
      "exact-middle";
      map_match_c (fields_of "{\"./ab*cd\":\"./x\"}") "./abcd";
    ];
  line
    [
      "P13";
      "multi-star";
      map_match_c (fields_of "{\"./a/*.*\":\"./x/*\"}") "./a/b.*";
    ];
  line
    [
      "P13";
      "multi-star-nomatch";
      map_match_c (fields_of "{\"./a/*.*\":\"./x/*\"}") "./a/b.js";
    ];
  line
    [
      "P13";
      "exact-beats";
      map_match_c (fields_of "{\"./*\":\"./p/*\",\"./server\":\"./srv.js\"}")
        "./server";
    ]

let p14 () =
  line
    [
      "P14";
      "dup-fields";
      bool_str
        (exports_declares
           (Json.Object
              [
                ("./gui-experimental", Json.Null);
                ("./gui-experimental", Json.String "./g.js");
              ])
           "gui-experimental");
    ];
  let cases =
    [
      "{\"./gui-experimental\":\"./g.js\"}";
      "{\"./gui-experimental\":null}";
      "{\"./server\":\"./s.js\"}";
      "\"str\"";
      "[1]";
      "{\"./gui-experimental\":0}";
      "{\"./gui-experimental\":false}";
    ]
  in
  List.iteri
    (fun i text ->
      line
        [
          "P14";
          string_of_int i;
          bool_str (exports_declares (parse text) "gui-experimental");
        ])
    cases

let p15 () =
  let hex40 = "0123456789abcdef0123456789abcdef01234567" in
  let hex64 = hex40 ^ "0123456789abcdef01234567" in
  let cases =
    [
      hex40;
      hex64;
      String.sub hex40 0 39;
      "0123456789abcdefg123456789abcdef01234567";
      "0123456789ABCDEF0123456789ABCDEF01234567";
      "1.2.3";
      "";
      hex40 ^ "0";
    ]
  in
  List.iteri
    (fun i v -> line [ "P15"; string_of_int i; canon (display_version v) ])
    cases

let mk_info ?id source =
  { id; source; features = no_features; state = Active }

let p16 () =
  let hex40 = "0123456789abcdef0123456789abcdef01234567" in
  let hex64 = hex40 ^ "0123456789abcdef01234567" in
  line [ "P16"; "empty"; canon (list_output [] []) ];
  let plugins =
    [
      mk_info ~id:"zeta"
        (Package
           {
             target = "zeta@1";
             version = Some hex40;
             outdated = false;
             updating = false;
           });
      mk_info (Local "/path/to/plug");
      mk_info ~id:"sdkp" Sdk;
      mk_info ~id:"opencode.x" Builtin;
    ]
  in
  line [ "P16"; "mixed"; canon (format_list plugins []) ];
  line [ "P16"; "builtin"; canon (format_list ~builtin:true plugins []) ];
  let plugins2 =
    [
      mk_info ~id:"p1"
        (Package
           { target = "t1"; version = None; outdated = false; updating = false });
    ]
  in
  let tui =
    [
      { target = "t1"; version = Some "1" };
      { target = "t2"; version = None };
      { target = "t2"; version = Some "2" };
      { target = "t3"; version = Some hex64 };
    ]
  in
  line [ "P16"; "tui-dedup"; canon (format_list plugins2 tui) ];
  let plugins3 =
    [
      mk_info ~id:"b" (Local "z");
      mk_info ~id:"a" (Local "y");
      mk_info ~id:"a" (Local "x");
    ]
  in
  line
    [
      "P16";
      "sort";
      canon (format_list plugins3 [ { target = "aaa"; version = None } ]);
    ];
  let plugins4 =
    [ mk_info ~id:"verylongpluginid" (Local "/some/path") ]
  in
  line [ "P16"; "pad"; canon (format_list plugins4 []) ]

let p17 () =
  line [ "P17"; "empty"; canon (check_output []) ];
  let items =
    [
      {
        runtime = Server;
        target = "a";
        name = "a";
        version = Some "1.0";
        outdated = false;
        error = None;
      };
      {
        runtime = Server;
        target = "b";
        name = "b";
        version = None;
        outdated = true;
        error = None;
      };
      {
        runtime = Tui;
        target = "c";
        name = "c";
        version = Some "2";
        outdated = false;
        error = Some "boom";
      };
      {
        runtime = Tui;
        target = "d";
        name = "d";
        version = None;
        outdated = false;
        error = None;
      };
    ]
  in
  line [ "P17"; "mixed"; canon (format_inventory items) ];
  line
    [
      "P17";
      "tui-only";
      canon (format_inventory (List.filter (fun i -> i.runtime = Tui) items));
    ]

let p18 () =
  let item =
    {
      runtime = Server;
      target = "t";
      name = nasty;
      version = None;
      outdated = false;
      error = None;
    }
  in
  line
    [
      "P18";
      "added-true";
      canon (added_message ~package:nasty ~config_path:"/cfg/opencode.json" ~changed:true);
    ];
  line
    [
      "P18";
      "added-false";
      canon (added_message ~package:nasty ~config_path:"/cfg/opencode.json" ~changed:false);
    ];
  line
    [
      "P18";
      "tui-added";
      canon (tui_added_message ~package:nasty ~config_path:"/cfg/tui.json");
    ];
  line [ "P18"; "removed-none"; canon (removed_message ~package:nasty ~paths:[]) ];
  line
    [
      "P18";
      "removed";
      canon (removed_message ~package:nasty ~paths:[ "/a"; "/b c" ]);
    ];
  line [ "P18"; "updated"; canon (updated_message item) ];
  line [ "P18"; "check-failed"; canon (check_failed_message item "net down") ];
  line
    [
      "P18";
      "update-failed";
      canon (update_failed_message { item with runtime = Tui } nasty);
    ];
  line [ "P18"; "legacy-gui"; canon (legacy_gui_warning nasty) ];
  line [ "P18"; "not-configured"; canon (not_configured "pkg") ];
  line [ "P18"; "invalid-global"; canon (invalid_global_configuration "/x") ];
  line [ "P18"; "invalid-plugins"; canon (invalid_plugins_configuration "/y") ];
  line [ "P18"; "add-target-error"; canon add_target_error ];
  line [ "P18"; "no-updates"; canon no_updates_available ];
  line [ "P18"; "entrypoint-not-found"; canon (entrypoint_not_found "tgt") ];
  line [ "P18"; "invalid-definition"; canon invalid_definition ];
  line
    [
      "P18";
      "configured-dir";
      canon configured_path_must_be_directory;
    ];
  line [ "P18"; "options-json"; canon options_must_be_json ];
  line [ "P18"; "no-entrypoint"; canon (no_entrypoint_package "pkg") ];
  line [ "P18"; "updated-event"; canon updated_event_type ]

let p19 () =
  line [ "P19"; "builtin"; jprint (info_to_json (builtin_info "opencode.x")) ];
  line
    [
      "P19";
      "package-full";
      jprint
        (info_to_json
           {
             id = Some "i";
             source =
               Package
                 {
                   target = "t";
                   version = Some "1";
                   outdated = true;
                   updating = true;
                 };
             features = { server = true; tui = true; rpc = true; gui = true };
             state = Failed { error = "e"; ref_ = Some "r" };
           });
    ];
  line
    [
      "P19";
      "package-min";
      jprint
        (info_to_json
           {
             id = None;
             source =
               Package
                 {
                   target = "t";
                   version = None;
                   outdated = false;
                   updating = false;
                 };
             features = no_features;
             state = Active;
           });
    ];
  line
    [
      "P19";
      "local-failed";
      jprint
        (info_to_json
           {
             id = Some "l";
             source = Local "/p";
             features = { no_features with tui = true };
             state = failed_state "boom";
           });
    ];
  line
    [
      "P19";
      "sdk";
      jprint (info_to_json { (mk_info ~id:"s" Sdk) with state = Active });
    ];
  line
    [
      "P19";
      "features-of";
      jprint
        (features_to_json
           (features_of_entrypoints
              {
                server = Some "s";
                tui = None;
                rpc = None;
                gui = Some "g";
                gui_error = Some "e";
              }));
    ];
  line [ "P19"; "state-failed"; jprint (state_to_json (failed_state nasty)) ]

let p20 () =
  line
    [
      "P20";
      "counts";
      Printf.sprintf "pre=%d post=%d all=%d" (List.length builtin_pre_ids)
        (List.length builtin_post_ids) (List.length builtin_ids);
    ];
  line
    [
      "P20";
      "ends";
      Printf.sprintf "%s|%s|%s|%s" (List.hd builtin_pre_ids)
        (List.hd (List.rev builtin_pre_ids)) (List.hd builtin_post_ids)
        (List.hd (List.rev builtin_post_ids));
    ];
  let cases =
    [
      ("*", "opencode.agent");
      ("*", "opencode.provider.opencode");
      ("*", "opencode.config.policy");
      ("opencode.provider.*", "opencode.provider.opencode");
      ("opencode.provider.*", "opencode.provider.openai");
      ("opencode.agent", "opencode.agent");
      ("opencode.agent", "opencode.agents");
      ("opencode.*", "opencode.agent");
      ("", "opencode.agent");
      (".*", "opencode.agent");
      ("opencode.provider.*", "opencode.provider");
    ]
  in
  List.iteri
    (fun i (t, id) ->
      line [ "P20"; string_of_int i; bool_str (remove_matches t id) ])
    cases

let p21 () =
  line [ "P21"; "none"; infos_c (builtin_infos ~removes:[]) ];
  line [ "P21"; "star"; infos_c (builtin_infos ~removes:[ "*" ]) ];
  line
    [
      "P21";
      "wildcards";
      infos_c
        (builtin_infos
           ~removes:[ "opencode.provider.*"; "opencode.tool.*" ]);
    ];
  line
    [ "P21"; "one"; infos_c (builtin_infos ~removes:[ "opencode.agent" ]) ]

let p22 () =
  let add t = Add { target = t; options = [] } in
  let cases =
    [
      ([], "opencode.agent");
      ([ Remove "*" ], "opencode.agent");
      ([ Remove "*"; add "opencode.agent" ], "opencode.agent");
      ( [ Remove "opencode.*"; add "opencode.provider.*" ],
        "opencode.provider.openai" );
      ([ Remove "opencode.*"; add "opencode.provider.*" ], "opencode.agent");
      ([ Remove "*" ], "opencode.provider.opencode");
      ([ add "opencode.agent"; Remove "opencode.agent" ], "opencode.agent");
      ([ Remove "opencode.provider.*" ], "opencode.provider.opencode");
    ]
  in
  List.iteri
    (fun i (ops, id) ->
      line [ "P22"; string_of_int i; bool_str (builtin_enabled ops id) ])
    cases

let p23 () =
  let cases =
    [
      ([ "-opencode.agent" ], "opencode.agent");
      ([ "-opencode.agent"; "opencode.agent" ], "opencode.agent");
      ([ "-*" ], "opencode.agent");
      ([ "-*" ], "opencode.config.policy");
      ([ "-" ], "opencode.agent");
      ([ "opencode.*"; "-opencode.tool.*" ], "opencode.tool.shell");
      ([ "opencode.*"; "-opencode.tool.*" ], "opencode.agent");
      ([ "-opencode.*"; "opencode.agent" ], "opencode.agent");
    ]
  in
  List.iteri
    (fun i (targets, id) ->
      line
        [ "P23"; string_of_int i; bool_str (tui_enabled_of_targets targets id) ])
    cases

let p24 () =
  let cfg plugins = { Config.plugins } in
  line
    [
      "P24";
      "remove";
      bool_str
        (builtin_enabled_of_config
           (cfg (Some [ Json.String "-opencode.agent" ]))
           "opencode.agent");
    ];
  line
    [
      "P24";
      "readd";
      bool_str
        (builtin_enabled_of_config
           (cfg
              (Some
                 [ Json.String "-opencode.agent"; Json.String "opencode.agent" ]))
           "opencode.agent");
    ];
  line
    [
      "P24";
      "none";
      bool_str (builtin_enabled_of_config (cfg None) "opencode.agent");
    ];
  line
    [
      "P24";
      "bad-op";
      bool_str
        (builtin_enabled_of_config (cfg (Some [ Json.String "-" ])) "opencode.agent");
    ];
  line
    [
      "P24";
      "object-readd";
      bool_str
        (builtin_enabled_of_config
           (cfg
              (Some
                 [
                   Json.String "-opencode.agent";
                   parse "{\"package\":\"opencode.agent\"}";
                 ]))
           "opencode.agent");
    ];
  line
    [
      "P24";
      "infos-of-ops";
      infos_c
        (builtin_infos_of_operations
           [ Remove "*"; Add { target = "opencode.agent"; options = [] } ]);
    ]

let p25 () =
  let ok =
    List.fold_left
      (fun n (d, name) -> if is_hook_point d name then n + 1 else n)
      0 hook_points
  in
  line [ "P25"; "all"; Printf.sprintf "%d/%d" ok (List.length hook_points) ];
  let negatives =
    [ ("tool", "execute"); ("Tool", "execute.before"); ("", ""); ("session", "prompt ") ]
  in
  List.iteri
    (fun i (d, n) ->
      line [ "P25"; "neg" ^ string_of_int i; bool_str (is_hook_point d n) ])
    negatives;
  line [ "P25"; "may-fail-1"; bool_str (hook_may_fail "tool" "execute.before") ];
  line [ "P25"; "may-fail-2"; bool_str (hook_may_fail "tool" "execute.after") ];
  line [ "P25"; "may-fail-3"; bool_str (hook_may_fail "session" "prompt") ]

let p26 () =
  let trig_c reg ~domain ~name ?provider_id () =
    let ev = ref "" in
    match trigger reg ~domain ~name ?provider_id ev with
    | Ok _ -> "ok trace=" ^ canon !ev
    | Error e -> "err:" ^ canon e ^ " trace=" ^ canon !ev
  in
  let cb tag fail ev =
    ev := !ev ^ tag ^ ";";
    match fail with Some e -> Error e | None -> Ok ()
  in
  let reg = create_registry () in
  let _da = register reg ~domain:"tool" ~name:"execute.before" (cb "a" None) in
  let db =
    register reg ~domain:"tool" ~name:"execute.before" (cb "b" (Some "nope"))
  in
  let dc = register reg ~domain:"session" ~name:"prompt" (cb "c" None) in
  let _dd =
    register reg ~domain:"tool" ~name:"execute.before" (cb "d" None)
  in
  line
    [
      "P26";
      "has-tool";
      bool_str (has reg ~domain:"tool" ~name:"execute.before" ());
    ];
  line
    [ "P26"; "has-session"; bool_str (has reg ~domain:"session" ~name:"prompt" ()) ];
  line
    [
      "P26";
      "has-shell";
      bool_str (has reg ~domain:"shell" ~name:"create.before" ());
    ];
  line [ "P26"; "trig-tool"; trig_c reg ~domain:"tool" ~name:"execute.before" () ];
  line [ "P26"; "trig-session"; trig_c reg ~domain:"session" ~name:"prompt" () ];
  db ();
  line [ "P26"; "trig-after-dispose"; trig_c reg ~domain:"tool" ~name:"execute.before" () ];
  db ();
  line [ "P26"; "trig-double-dispose"; trig_c reg ~domain:"tool" ~name:"execute.before" () ];
  dc ();
  line
    [
      "P26";
      "has-after-dispose";
      bool_str (has reg ~domain:"session" ~name:"prompt" ());
    ];
  line [ "P26"; "trig-after-dc"; trig_c reg ~domain:"session" ~name:"prompt" () ];
  let reg2 = create_registry () in
  let _ =
    register reg2 ~domain:"session" ~name:"model.request" ~provider_id:"openai"
      (cb "o" None)
  in
  let _ = register reg2 ~domain:"session" ~name:"model.request" (cb "u" None) in
  let _ =
    register reg2 ~domain:"session" ~name:"model.request" ~provider_id:"anthropic"
      (cb "a" None)
  in
  line
    [
      "P26";
      "trig-openai";
      trig_c reg2 ~domain:"session" ~name:"model.request" ~provider_id:"openai" ();
    ];
  line
    [ "P26"; "trig-none"; trig_c reg2 ~domain:"session" ~name:"model.request" () ];
  line
    [
      "P26";
      "trig-anthropic";
      trig_c reg2 ~domain:"session" ~name:"model.request" ~provider_id:"anthropic" ();
    ];
  line
    [
      "P26";
      "has-openai";
      bool_str (has reg2 ~domain:"session" ~name:"model.request" ~provider_id:"openai" ());
    ];
  line
    [
      "P26";
      "has-x";
      bool_str (has reg2 ~domain:"session" ~name:"model.request" ~provider_id:"x" ());
    ];
  line
    [
      "P26";
      "has-none";
      bool_str (has reg2 ~domain:"session" ~name:"model.request" ());
    ];
  let reg3 = create_registry () in
  let d1 = register reg3 ~domain:"push" ~name:"send" (cb "x" None) in
  let _d2 = register reg3 ~domain:"push" ~name:"send" (cb "x" None) in
  d1 ();
  line [ "P26"; "trig-one-left"; trig_c reg3 ~domain:"push" ~name:"send" () ];
  let _ = register reg3 ~domain:"push" ~name:"send" (cb "y" None) in
  line [ "P26"; "trig-readded"; trig_c reg3 ~domain:"push" ~name:"send" () ];
  let reg4 = create_registry () in
  line [ "P26"; "trig-empty"; trig_c reg4 ~domain:"push" ~name:"send" () ]

let p27 () =
  let ct e =
    match configuration_target e with
    | Some Server_config -> "server"
    | Some Tui_config -> "tui"
    | None -> "none"
  in
  line
    [
      "P27";
      "server";
      ct { no_entrypoints with server = Some "s" };
    ];
  line [ "P27"; "gui"; ct { no_entrypoints with gui = Some "g" } ];
  line [ "P27"; "tui"; ct { no_entrypoints with tui = Some "t" } ];
  line [ "P27"; "rpc"; ct { no_entrypoints with rpc = Some "r" } ];
  line [ "P27"; "none"; ct no_entrypoints ]

(* ---- filesystem scenarios ---- *)

let root = "fix"
let aroot = cwd ^ "/fix"

let f01 () =
  line [ "F01"; "disc1"; strs_c (discover_in (root ^ "/disc1")) ];
  line [ "F01"; "disc1-abs"; strs_c (discover_in (aroot ^ "/disc1")) ];
  line [ "F01"; "disc2"; strs_c (discover_in (root ^ "/disc2")) ];
  line [ "F01"; "disc3"; strs_c (discover_in (root ^ "/disc3")) ];
  line [ "F01"; "disc4"; strs_c (discover_in (root ^ "/disc4")) ];
  line [ "F01"; "missing"; strs_c (discover_in (root ^ "/missing")) ];
  line [ "F01"; "file"; strs_c (discover_in (root ^ "/files/f.txt")) ];
  line [ "F01"; "trailing"; strs_c (discover_in (root ^ "/disc1/")) ]

let f02 () =
  let paths =
    [
      "disc1/plugin/a.ts";
      "disc1/plugin/c.txt";
      "disc1/plugin/f";
      "disc1/plugin/e";
      "disc1/plugin/UPPER.TS";
      "disc1/plugin/linkexec";
      "disc1/plugin/linktxt";
      "disc1/plugin/x.mjs";
      "disc1/plugin/d.ml";
      "files/noexec1";
      "files/exec1";
      "missing.ts";
    ]
  in
  List.iteri
    (fun i p ->
      line
        [
          "F02";
          string_of_int i;
          bool_str (has_source_extension (root ^ "/" ^ p));
        ])
    paths

let f03 () =
  let files =
    [
      "files/f.txt";
      "files/dir1";
      "files/linkf";
      "files/linkd";
      "files/broken";
      "files/fifo1";
      "files/missing";
      "files/f.txt/sub";
    ]
  in
  List.iteri
    (fun i p ->
      line [ "F03"; "isfile" ^ string_of_int i; bool_str (is_file (root ^ "/" ^ p)) ])
    files;
  let dirs = [ "files/dir1"; "files/linkd"; "files/f.txt"; "files/broken" ] in
  List.iteri
    (fun i p ->
      line
        [
          "F03";
          "isdir" ^ string_of_int i;
          bool_str (is_directory (root ^ "/" ^ p));
        ])
    dirs;
  let guis =
    [
      "gui/plugin.toml";
      "gui/x.js";
      "gui/x.cjs";
      "gui/x.ts";
      "gui/tomldir/plugin.toml";
      "gui/link.js";
      "gui/linkplain";
      "gui/fifo.js";
      "gui/missing.js";
    ]
  in
  List.iteri
    (fun i p ->
      line [ "F03"; "gui" ^ string_of_int i; opt_c (classify_gui (root ^ "/" ^ p)) ])
    guis

let f04 () =
  let rf p = line [ "F04"; "rf:" ^ p; opt_c (resolve_file p) ] in
  let rp p = line [ "F04"; "rp:" ^ p; opt_c (resolve_path p) ] in
  rf (root ^ "/files/x");
  rf (root ^ "/files/only");
  rf (root ^ "/files/only.js");
  rf (root ^ "/files/only.txt");
  rf (root ^ "/files/nothere");
  rf (root ^ "/files/a/../only");
  rp (root ^ "/files/idx");
  rp (root ^ "/files/idx2");
  rp (root ^ "/files/idx3");
  rp (root ^ "/files/f.txt");
  rp (root ^ "/files/dir1");
  rf (root ^ "/files");
  rp (aroot ^ "/files/x")

let f05 () =
  let dirs =
    [
      "m1"; "m2"; "m3"; "m4"; "m5"; "m6"; "m7"; "m8"; "m9"; "m10"; "m11";
      "m12"; "m13"; "m14"; "m15"; "m23";
    ]
  in
  List.iter
    (fun d ->
      line [ "F05"; d; manifest_c (root ^ "/man/" ^ d) ];
      line [ "F05"; d ^ "-name"; manifest_string_c (root ^ "/man/" ^ d) "name" ])
    dirs;
  List.iter
    (fun d ->
      line [ "F05"; d ^ "-main"; manifest_string_c (root ^ "/man/" ^ d) "main" ])
    [ "m16"; "m17"; "m18"; "m19"; "m20"; "m21"; "m22" ]

let f06 () =
  let name_c dir = try opt_c (package_name dir) with Sys_error _ -> "RAISED" in
  let id_c ?name dir = try canon (package_id ?name dir) with Sys_error _ -> "RAISED" in
  line [ "F06"; "m1-name"; name_c (root ^ "/man/m1") ];
  line [ "F06"; "m12-name"; name_c (root ^ "/man/m12") ];
  line [ "F06"; "m12-id"; id_c (root ^ "/man/m12") ];
  line [ "F06"; "m13-name"; name_c (root ^ "/man/m13") ];
  line [ "F06"; "m14-name"; name_c (root ^ "/man/m14") ];
  line [ "F06"; "m15-id"; id_c (root ^ "/man/m15") ];
  line [ "F06"; "m5-name"; name_c (root ^ "/man/m5") ];
  line [ "F06"; "m5-id"; id_c (root ^ "/man/m5") ];
  line [ "F06"; "given"; id_c ~name:"given" (root ^ "/man/m1") ];
  line [ "F06"; "given-empty"; id_c ~name:"" (root ^ "/man/m1") ];
  line [ "F06"; "root-id"; id_c "/" ];
  line [ "F06"; "trailing-id"; id_c (root ^ "/man/m1/") ]

let f07 () =
  let scope_c dir = opt_c (package_scope dir) in
  line [ "F07"; "deep-none"; scope_c (root ^ "/nm/root/sub/deep") ];
  line [ "F07"; "imp"; scope_c (root ^ "/nm/imp/sub/deep") ];
  line [ "F07"; "dep1-lib"; scope_c (root ^ "/nm/root/node_modules/dep1/lib") ];
  line [ "F07"; "nm-itself"; scope_c (root ^ "/nm/root/node_modules") ];
  line
    [
      "F07";
      "nested-nm";
      scope_c (root ^ "/nm/root/node_modules/dep1/node_modules/x");
    ];
  line [ "F07"; "manifest-dir"; scope_c (root ^ "/man/m5/sub") ];
  line [ "F07"; "slash"; scope_c "/" ];
  line [ "F07"; "pkg1"; scope_c (root ^ "/pkgs/pkg1") ]

let exports_of dir =
  match package_manifest dir with
  | Some v -> Json.find "exports" v
  | None -> None

let f08 () =
  let re dir sub =
    line
      [
        "F08";
        dir ^ ":" ^ sub;
        pres_c (fun () ->
            match exports_of (root ^ "/pkgs/" ^ dir) with
            | Some e -> resolve_exports (root ^ "/pkgs/" ^ dir) e sub
            | None -> None);
      ]
  in
  re "pkg2" "";
  re "pkg2b" "";
  re "pkg2c" "";
  re "pkg3" "";
  re "pkg3" "server";
  re "pkg4" "";
  re "pkg4" "server";
  re "pkg4b" "";
  re "pkg5" "server";
  re "pkg5b" "features/special/x.js";
  re "pkg5b" "features/y.js";
  re "pkg6" "server";
  re "pkg14" "";
  re "pkg14" "server";
  re "pkg15" "server";
  re "pkg15" "";
  re "pkg16" "server"

let f09 () =
  List.iter
    (fun d ->
      line
        [
          "F09";
          "main-" ^ d;
          pres_c (fun () -> main_entrypoint (root ^ "/man/" ^ d));
        ])
    [ "m16"; "m17"; "m18"; "m19"; "m20"; "m21"; "m22" ];
  let rpd dir sub =
    line
      [
        "F09";
        "rpd:" ^ dir ^ ":" ^ sub;
        pres_c (fun () -> resolve_package_directory ~directory:dir ~subpath:sub);
      ]
  in
  rpd (root ^ "/nm/root/node_modules/dep1") "";
  rpd (root ^ "/nm/root/node_modules/dep1") "server";
  rpd (root ^ "/nm/root/node_modules/dep1") "extra";
  rpd (root ^ "/nm/root/node_modules/dep2") "";
  rpd (root ^ "/nm/root/node_modules/dep2") "sub";
  rpd (root ^ "/nm/root/node_modules/dep2") "subdir";
  rpd (root ^ "/nm/root/node_modules/dep2") "missing";
  rpd (root ^ "/pkgs/pkg12") ""

let f10 () =
  let rm from spec =
    line
      [
        "F10";
        from ^ " :: " ^ spec;
        pres_c (fun () -> resolve_module ~from_directory:from spec);
      ]
  in
  let deep = root ^ "/nm/root/sub/deep" in
  rm deep "dep1";
  rm deep "dep1/server";
  rm deep "dep1/extra";
  rm deep "dep2";
  rm deep "dep2/server";
  rm deep "@scope/spkg";
  rm deep "@scope/spkg/sub";
  rm deep "missing-pkg";
  rm deep "dep3";
  rm deep "dep1/server.js";
  rm (root ^ "/nm/self") "self/server";
  rm (root ^ "/nm/self") "self";
  rm (root ^ "/nm/self2") "self2";
  rm (root ^ "/pkgs/pkg17") "pkg17/server";
  rm (root ^ "/pkgs/pkg17") "pkg17/server.js";
  let sub = root ^ "/files/sub" in
  rm sub "";
  rm sub "#";
  rm sub "#/";
  rm sub "node:fs";
  rm sub ("file://" ^ aroot ^ "/files/f.txt");
  rm sub "file://fix/files/f.txt";
  rm sub ".";
  rm sub "..";
  rm sub "./f2.js";
  rm sub "../only";
  rm sub "/nonexistent/abs";
  rm sub (aroot ^ "/files/only");
  rm sub "only";
  rm sub "./missing";
  rm sub "../idx";
  rm sub ("file://" ^ aroot ^ "/files/idx");
  rm deep "filepkg";
  rm deep "linkpkg/server"

let f11 () =
  let ri from spec =
    line
      [
        "F11";
        from ^ " :: " ^ spec;
        pres_c (fun () -> resolve_imports ~from_directory:from spec);
      ]
  in
  let deep = root ^ "/nm/imp/sub/deep" in
  ri deep "#util";
  ri deep "#cfg/x";
  ri deep "#cond";
  ri deep "#bare";
  ri deep "#nested";
  ri deep "#node";
  ri deep "#up";
  ri deep "#arr";
  ri deep "#missing";
  ri deep "#cfg";
  ri deep "#abs";
  ri (root ^ "/nm/imp2") "#foo";
  line
    [
      "F11";
      "module-#util";
      pres_c (fun () -> resolve_module ~from_directory:deep "#util");
    ]

let f12 () =
  let pkgs =
    [
      "pkg1"; "pkg2"; "pkg2b"; "pkg2c"; "pkg3"; "pkg4"; "pkg4b"; "pkg5";
      "pkg6"; "pkg7"; "pkg7b"; "pkg7c"; "pkg7d"; "pkg7e"; "pkg8"; "pkg9";
      "pkg10"; "pkg11"; "pkg12"; "pkg13"; "pkg14"; "pkg15"; "pkg16"; "pkg17";
      "pkg7f";
    ]
  in
  List.iter
    (fun p ->
      line
        [
          "F12";
          p;
          entrypoints_c (fun () -> resolve_entrypoints (root ^ "/pkgs/" ^ p));
        ])
    pkgs;
  line
    [
      "F12";
      "pkg1-other";
      entrypoints_c (fun () ->
          resolve_entrypoints ~name:"other" (root ^ "/pkgs/pkg1"));
    ];
  line
    [
      "F12";
      "pkg1-named";
      entrypoints_c (fun () ->
          resolve_entrypoints ~name:"pkg1" (root ^ "/pkgs/pkg1"));
    ];
  line
    [
      "F12";
      "missing";
      entrypoints_c (fun () -> resolve_entrypoints (root ^ "/nope"));
    ];
  line
    [
      "F12";
      "file";
      entrypoints_c (fun () -> resolve_entrypoints (root ^ "/files/f.txt"));
    ]

let f13 () =
  let convs =
    [
      "conv1"; "conv2"; "conv3"; "conv4"; "conv5"; "conv6"; "conv7";
      "conv8"; "conv9"; "conv10";
    ]
  in
  List.iter
    (fun c ->
      line
        [
          "F13";
          c;
          entrypoints_c (fun () -> resolve_entrypoints (root ^ "/conv/" ^ c));
        ])
    convs

let f14 () =
  line
    [
      "F14";
      "imports-manifest-dir-scope";
      pres_c (fun () -> resolve_module ~from_directory:(root ^ "/man/m5/sub") "#x");
    ];
  line
    [
      "F14";
      "bare-manifest-dir";
      pres_c (fun () ->
          resolve_module ~from_directory:(root ^ "/nm/root/node_modules/dep3/sub")
            "dep3");
    ]

let () =
  p01 ();
  p02 ();
  p03 ();
  p04 ();
  p05 ();
  p06 ();
  p07 ();
  p08 ();
  p09 ();
  p10 ();
  p11 ();
  p12 ();
  p13 ();
  p14 ();
  p15 ();
  p16 ();
  p17 ();
  p18 ();
  p19 ();
  p20 ();
  p21 ();
  p22 ();
  p23 ();
  p24 ();
  p25 ();
  p26 ();
  p27 ();
  f01 ();
  f02 ();
  f03 ();
  f04 ();
  f05 ();
  f06 ();
  f07 ();
  f08 ();
  f09 ();
  f10 ();
  f11 ();
  f12 ();
  f13 ();
  f14 ();
  flush stdout
