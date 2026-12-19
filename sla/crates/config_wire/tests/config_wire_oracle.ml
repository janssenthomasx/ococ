(* Differential oracle for lib/config_wire.ml. Mirrors
   config_wire_harness.sla: the log lines are reconstructed
   from the real state in Config_wire.create/reload order;
   every value printed comes from the original modules. *)
module CW = Config_wire
module CO = Config_observers

let root = "__ROOT__"

let rel s =
  let n = String.length root in
  let buf = Buffer.create (String.length s) in
  let rec go i =
    if i + n <= String.length s && String.sub s i n = root then begin
      Buffer.add_string buf "<ROOT>";
      go (i + n)
    end
    else if i < String.length s then begin
      Buffer.add_char buf s.[i];
      go (i + 1)
    end
  in
  go 0;
  Buffer.contents buf

let pr fmt = Printf.ksprintf (fun s -> print_endline (rel s)) fmt

let opt_str = function Some s -> s | None -> "-"
let opt_bool = function Some true -> "true" | Some false -> "false" | None -> "-"
let opt_int = function Some n -> string_of_int n | None -> "-"
let bool_s b = if b then "true" else "false"

let render_entry = function
  | CO.Document c -> "doc:" ^ c.Config.id
  | CO.Integration_document c -> "idoc:" ^ c.Config.id
  | CO.Directory path -> "dir:" ^ path

let render_entries entries =
  "[" ^ String.concat "," (List.map render_entry entries) ^ "]"

let render_selection = function
  | Some CO.Disabled -> "disabled"
  | Some CO.Random -> "random"
  | Some (CO.Provider id) -> "provider:" ^ id
  | None -> "-"

let render_image (l : CO.image_limits) =
  Printf.sprintf "image=%s/%s/%s/%s" (opt_bool l.auto_resize)
    (opt_int l.max_width) (opt_int l.max_height)
    (opt_int l.max_base64_bytes)

let render_compaction (c : CO.compaction_settings) =
  Printf.sprintf "compaction=%s/%s/%s/%s" (opt_bool c.auto)
    (opt_bool c.background) (opt_int c.buffer) (opt_int c.keep)

let render_strs v = "[" ^ String.concat "," v ^ "]"

let jobj fields = Json.Object fields
let jstr s = Json.String s
let jnum s = Json.Number s
let jbool b = Json.Bool b
let jarr items = Json.Array items

let cfg_a : Config.t =
  {
    id = "A";
    shell = Some "zsh";
    snapshots = Some true;
    extra =
      [
        ( "media",
          jobj
            [
              ( "image",
                jobj
                  [
                    ("auto_resize", jbool true);
                    ("max_width", jnum "800");
                    ("max_height", jnum "600.0");
                    ("max_base64_bytes", jstr "x");
                  ] );
            ] );
        ( "compaction",
          jobj
            [
              ("auto", jbool true);
              ("background", jbool false);
              ("buffer", jnum "2048");
              ("keep", jobj [ ("tokens", jnum "1000") ]);
            ] );
        ("watcher", jobj [ ("ignore", jarr [ jstr "*.log"; jnum "5"; jstr "tmp" ]) ]);
        ("worktree", jobj [ ("directory", jstr "~/wt") ]);
        ( "tool_output",
          jobj [ ("max_lines", jnum "50"); ("max_bytes", jnum "4096.5") ] );
        ("websearch", jobj [ ("provider", jstr "exa") ]);
      ];
  }

let cfg_b : Config.t =
  {
    id = "B";
    shell = None;
    snapshots = Some false;
    extra =
      [
        ("media", jobj [ ("image", jobj [ ("max_width", jnum "1024") ]) ]);
        ("watcher", jobj [ ("ignore", jarr [ jstr "build" ]) ]);
        ("worktree", jobj [ ("directory", jstr "rel/path") ]);
        ("websearch", jbool false);
      ];
  }

let cfg_c : Config.t =
  {
    id = "C";
    shell = Some "fish";
    snapshots = None;
    extra =
      [
        ("media", jobj [ ("image", jobj [ ("max_height", jnum "1200") ]) ]);
        ("compaction", jobj [ ("keep", jobj [ ("tokens", jstr "900") ]) ]);
      ];
  }

let cfg_d : Config.t =
  {
    id = "D";
    shell = Some "bash";
    snapshots = None;
    extra =
      [
        ("media", jobj [ ("image", jobj [ ("max_width", jnum "640") ]) ]);
        ("websearch", jobj [ ("provider", jstr "random") ]);
        ("tool_output", jobj [ ("max_bytes", jnum "8192") ]);
        ("watcher", jobj [ ("ignore", jarr []) ]);
        ("worktree", jobj [ ("directory", jstr "/abs/wt") ]);
      ];
  }

let cfg_e : Config.t = { id = "E"; shell = None; snapshots = None; extra = [] }

let doc info : Config_load.entry = Config_load.Document { path = None; info }

let entries1 : Config_load.entry list =
  [
    doc cfg_a;
    Config_load.Directory (root ^ "/d1");
    Config_load.Integration
      { integration_id = "console"; organization = None; info = cfg_b };
    Config_load.Wellknown { integration_id = "https://example.com"; info = cfg_c };
  ]

let paths : Global_paths.paths = { home = root ^ "/home"; data = root ^ "/data" }

let directory = root ^ "/proj/sub"

let print_create_log (t : CW.t) =
  pr "shell_create";
  pr "websearch_create";
  pr "tool_output_create:data=%s" paths.data;
  pr "is_git_directory=%s" (bool_s t.snapshot.vcs_git);
  pr "snapshot_create:directory=%s,project_directory=%s,data=%s,project_id=%s"
    t.snapshot.directory t.snapshot.project_directory t.snapshot.data
    t.snapshot.project_id;
  pr "observe:entries=%s" (render_entries t.loaded.entries);
  pr "subscribe:observe";
  pr "observe:reread=%s" (render_entries t.loaded.entries);
  pr "apply_shell";
  pr "shell_reload:shell=%s" (opt_str t.shell.shell);
  pr "apply_websearch";
  pr "websearch_reload:selection=%s" (render_selection t.websearch.selection);
  pr "apply_tool_output";
  pr "tool_output_reload:limits=%d/%d" t.tool_output.limits.max_lines
    t.tool_output.limits.max_bytes;
  pr "apply_snapshot";
  pr "snapshot_reload:enabled=%s" (bool_s (Snapshot.enabled t.snapshot));
  pr "apply_image:%s" (render_image t.image_limits);
  pr "apply_compaction:%s" (render_compaction t.compaction);
  pr "apply_location_watcher:ignore=%s" (render_strs !(t.watcher_ignore));
  pr "apply_worktree:directory=%s" (opt_str !(t.worktree_directory));
  pr "tool_output_cleanup"

let print_final (t : CW.t) =
  pr "final_shell=%s" (opt_str t.shell.shell);
  pr "final_snapshot_enabled=%s" (bool_s (Snapshot.enabled t.snapshot));
  pr "final_limits=%d/%d" t.tool_output.limits.max_lines
    t.tool_output.limits.max_bytes;
  pr "final_selection=%s" (render_selection t.websearch.selection);
  pr "final_ws_default=%s"
    (match CO.websearch_default t.websearch with
     | Error e -> "error:" ^ e
     | Ok (Some (id, _)) -> "ok:" ^ id
     | Ok None -> "ok:-");
  pr "final_ws_available=%s" (bool_s (CO.websearch_available t.websearch));
  pr "final_%s" (render_image t.image_limits);
  pr "final_%s" (render_compaction t.compaction);
  pr "final_watcher=%s" (render_strs !(t.watcher_ignore));
  pr "final_worktree=%s" (opt_str !(t.worktree_directory));
  pr "final_loaded=%s" (render_entries t.loaded.entries);
  pr "final_subscribers=%d" (List.length !(t.subscribers))

let print_reload_log (t : CW.t) =
  pr "reload:entries=%s" (render_entries t.loaded.entries);
  pr "shell_reload:shell=%s" (opt_str t.shell.shell);
  pr "websearch_reload:selection=%s" (render_selection t.websearch.selection);
  pr "tool_output_reload:limits=%d/%d" t.tool_output.limits.max_lines
    t.tool_output.limits.max_bytes;
  pr "snapshot_reload:enabled=%s" (bool_s (Snapshot.enabled t.snapshot));
  pr "apply_image:%s" (render_image t.image_limits);
  pr "apply_compaction:%s" (render_compaction t.compaction);
  pr "apply_location_watcher:ignore=%s" (render_strs !(t.watcher_ignore));
  pr "apply_worktree:directory=%s" (opt_str !(t.worktree_directory));
  pr "subscriber:99";
  pr "refresh:entries=%s" (render_entries t.loaded.entries)

let () =
  let t = CW.create ~paths ~directory ~project_id:"prj1" ~entries:entries1 in
  print_create_log t;
  print_final t;
  CO.websearch_add t.websearch "exa" "Exa";
  CO.websearch_add t.websearch "brave" "Brave";
  pr "after_add_default=%s"
    (match CO.websearch_default t.websearch with
     | Error e -> "error:" ^ e
     | Ok (Some (id, _)) -> "ok:" ^ id
     | Ok None -> "ok:-");
  pr "after_add_available=%s" (bool_s (CO.websearch_available t.websearch));
  t.subscribers := (fun () -> ()) :: !(t.subscribers);
  CW.reload t [ doc cfg_d ];
  print_reload_log t;
  print_final t;
  CW.reload t [ doc cfg_e ];
  print_reload_log t;
  print_final t

let () =
  let cfg_i : Config.t =
    {
      id = "I";
      shell = None;
      snapshots = None;
      extra =
        [ ("media", jobj [ ("image", jobj [ ("max_width", jnum "100") ]) ]) ];
    }
  in
  let cfg_j : Config.t =
    {
      id = "J";
      shell = None;
      snapshots = None;
      extra =
        [ ("media", jobj [ ("image", jobj [ ("max_width", jnum "200") ]) ]) ];
    }
  in
  let limits1 : CO.image_limits =
    { auto_resize = None; max_width = None; max_height = None; max_base64_bytes = None }
  in
  CO.apply_image limits1
    { CO.entries = [ CO.Integration_document cfg_i; CO.Document cfg_j ] };
  pr "layers1:%s" (render_image limits1);
  let limits2 : CO.image_limits =
    { auto_resize = None; max_width = None; max_height = None; max_base64_bytes = None }
  in
  CO.apply_image limits2
    { CO.entries = [ CO.Document cfg_j; CO.Integration_document cfg_i ] };
  pr "layers2:%s" (render_image limits2)

let () =
  List.iteri
    (fun i raw ->
      pr "ai%d=%s" i (opt_int (Json.as_int (Json.Number raw))))
    [
      "600.0";
      "4096.5";
      "1e3";
      "-5";
      "9007199254740992";
      "9007199254740991";
      "0.5e1";
      "10e-1";
      "15e-1";
      "0";
      "-0";
    ]

let () =
  let t2 =
    CW.create ~paths ~directory:(root ^ "2/plain") ~project_id:"prj2"
      ~entries:[]
  in
  print_create_log t2
