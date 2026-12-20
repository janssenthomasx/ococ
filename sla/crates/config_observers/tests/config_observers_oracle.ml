open Config_observers

let line label value = Printf.printf "%s=%s\n%!" label value
let bool_s b = if b then "true" else "false"

let opt_str_s = function
  | Some text -> "[" ^ text ^ "]"
  | None -> "none"

let opt_bool_s = function Some b -> bool_s b | None -> "none"
let opt_i64_s = function Some n -> string_of_int n | None -> "none"

let opt_json_s = function
  | Some value -> Json.to_string value
  | None -> "none"

let cfg ?shell ?snapshots ?(extra = []) () =
  { Config.empty with Config.shell = shell; snapshots; extra }

let doc ?shell ?snapshots ?extra () = document (cfg ?shell ?snapshots ?extra ())
let intg ?shell ?snapshots ?extra () = Integration_document (cfg ?shell ?snapshots ?extra ())

let jnum raw = Json.Number raw
let jstr text = Json.String text
let jbool b = Json.Bool b
let jobj1 k1 v1 = Json.Object [ (k1, v1) ]
let jobj2 k1 v1 k2 v2 = Json.Object [ (k1, v1); (k2, v2) ]
let jobj3 k1 v1 k2 v2 k3 v3 = Json.Object [ (k1, v1); (k2, v2); (k3, v3) ]

let layers_indices entries key =
  let kept = layers entries key in
  entries
  |> List.mapi (fun i e -> (i, e))
  |> List.filter (fun (_i, e) -> List.exists (fun k -> k == e) kept)
  |> List.map fst
  |> List.map string_of_int
  |> String.concat ","

let strs_s items = "[" ^ String.concat "," items ^ "]"

(* scripted entries source: pops in order, clamps at the last *)
let scripted script =
  let remaining = ref script in
  fun () ->
    match !remaining with
    | [] -> []
    | [ last ] -> last
    | head :: tail ->
        remaining := tail;
        head

let shell_entries shell = [ doc ?shell () ]
let k_entries = function
  | Some v -> [ doc ~extra:[ ("k", v) ] () ]
  | None -> [ doc () ]

let () =
  let entries =
    [ doc ~shell:"a" (); Directory "/x"; doc (); intg ~shell:"b" () ]
  in
  line "l01" (opt_str_s (latest (fun c -> c.Config.shell) entries));
  line "l02"
    (opt_str_s (latest (fun c -> c.Config.shell) [ doc (); Directory "/x" ]));
  line "l03"
    (opt_bool_s
       (latest (fun c -> c.Config.snapshots)
          [ doc ~snapshots:true (); doc ~snapshots:false () ]));
  line "l04"
    (opt_bool_s
       (latest (fun c -> c.Config.snapshots)
          [ doc ~snapshots:false (); doc () ]));
  line "l05"
    (opt_json_s
       (latest (extra "k")
          [
            doc ~extra:[ ("k", jnum "1") ] ();
            Directory "/x";
            intg ~extra:[ ("k", jnum "2") ] ();
            doc ~extra:[ ("other", jnum "9") ] ();
          ]));
  line "l06"
    (opt_json_s
       (latest (extra "k") [ doc ~extra:[ ("k", jnum "1"); ("k", jnum "2") ] () ]));
  let media_entries =
    [
      intg ~extra:[ ("media", jobj1 "image" (jobj1 "max_width" (jnum "100"))) ] ();
      doc ~extra:[ ("media", jobj1 "image" (jobj1 "max_height" (jnum "50"))) ] ();
      intg ~extra:[ ("media", jobj1 "image" (jobj1 "max_width" (jnum "200"))) ] ();
    ]
  in
  line "layers1" (layers_indices media_entries "media");
  line "layers2" (layers_indices [ intg (); doc () ] "media");
  line "layers3"
    (layers_indices
       [ doc ~extra:[ ("k", jnum "1") ] (); intg ~extra:[ ("k", jnum "2") ] () ]
       "k");
  line "layers4"
    (layers_indices [ intg ~extra:[ ("k", jnum "1") ] (); intg () ] "k");
  let dir_entries = [ Directory "/cfg"; doc () ] in
  let names = [ "opencode"; "config" ] in
  line "dir1" (bool_s (is_directory_source dir_entries "/cfg/opencode" names));
  line "dir2" (bool_s (is_directory_source dir_entries "/cfg/opencode/x.json" names));
  line "dir3" (bool_s (is_directory_source dir_entries "/cfg/opencode2" names));
  line "dir4" (bool_s (is_directory_source dir_entries "/cfg/config/a" names));
  line "dir5" (bool_s (is_directory_source dir_entries "/other/opencode" names));
  line "dir6" (bool_s (is_directory_source dir_entries "/cfg" names));
  line "dir7" (bool_s (is_directory_source dir_entries "/cfg/opencode/" names));
  line "dir8" (bool_s (is_directory_source [ Directory "/cfg/" ] "/cfg/opencode" names));
  line "dir9" (bool_s (is_directory_source [ Directory "/cfg" ] "/cfg/opencode" []));
  line "dir10" (bool_s (is_directory_source [ doc () ] "/cfg/opencode" [ "opencode" ]));
  (* observe, no select *)
  let reload_count = ref 0 in
  let refresh = ref (fun () -> ()) in
  let loaded =
    observe
      ~entries:(scripted [ shell_entries (Some "e0"); shell_entries (Some "e1"); shell_entries (Some "e2"); shell_entries (Some "e3") ])
      ~subscribe:(fun cb -> refresh := cb)
      ~reload:(fun () -> incr reload_count)
      ()
  in
  line "ob1a" (opt_str_s (latest (fun c -> c.Config.shell) loaded.entries));
  line "ob1b" "true";
  line "ob1c" (string_of_int !reload_count);
  !refresh ();
  line "ob1d"
    (opt_str_s (latest (fun c -> c.Config.shell) loaded.entries)
    ^ "|" ^ string_of_int !reload_count);
  !refresh ();
  line "ob1e"
    (opt_str_s (latest (fun c -> c.Config.shell) loaded.entries)
    ^ "|" ^ string_of_int !reload_count);
  !refresh ();
  line "ob1f"
    (opt_str_s (latest (fun c -> c.Config.shell) loaded.entries)
    ^ "|" ^ string_of_int !reload_count);
  (* observe, shell select *)
  let reload_count = ref 0 in
  let refresh = ref (fun () -> ()) in
  let _loaded =
    observe
      ~entries:
        (scripted
           [
             shell_entries (Some "a");
             shell_entries (Some "a");
             shell_entries (Some "a");
             shell_entries (Some "b");
             shell_entries (Some "b");
             shell_entries None;
           ])
      ~subscribe:(fun cb -> refresh := cb)
      ~reload:(fun () -> incr reload_count)
      ~select:(fun entries -> latest (fun c -> c.Config.shell) entries)
      ()
  in
  line "ob2a" (string_of_int !reload_count);
  !refresh ();
  line "ob2b" (string_of_int !reload_count);
  !refresh ();
  line "ob2c" (string_of_int !reload_count);
  !refresh ();
  line "ob2d" (string_of_int !reload_count);
  !refresh ();
  line "ob2e" (string_of_int !reload_count);
  (* observe, extra select (structural compare) *)
  let reload_count = ref 0 in
  let refresh = ref (fun () -> ()) in
  let _loaded =
    observe
      ~entries:
        (scripted
           [
             k_entries (Some (jnum "1"));
             k_entries (Some (jnum "1.0"));
             k_entries (Some (jnum "1.0"));
             k_entries (Some (jnum "1"));
             k_entries None;
             k_entries (Some (jobj2 "a" (jnum "1") "b" (jnum "2")));
             k_entries (Some (jobj2 "b" (jnum "2") "a" (jnum "1")));
           ])
      ~subscribe:(fun cb -> refresh := cb)
      ~reload:(fun () -> incr reload_count)
      ~select:(fun entries -> latest (extra "k") entries)
      ()
  in
  !refresh ();
  line "ob3a" (string_of_int !reload_count);
  !refresh ();
  line "ob3b" (string_of_int !reload_count);
  !refresh ();
  line "ob3c" (string_of_int !reload_count);
  !refresh ();
  line "ob3d" (string_of_int !reload_count);
  !refresh ();
  line "ob3e" (string_of_int !reload_count);
  (* sources *)
  let reload_count = ref 0 in
  let change_cb = ref (fun (_ : string) -> ()) in
  let updated_cb = ref (fun () -> ()) in
  let load_script = scripted [ [ "a" ]; [ "b" ]; [ "c" ] ] in
  let state =
    observe_sources
      ~entries:
        (scripted
           [
             [ Directory "/cfg" ];
             [ Directory "/cfg" ];
             [ Directory "/other" ];
             [ Directory "/cfg" ];
           ])
      ~directories:[ "opencode" ]
      ~load:load_script
      ~reload:(fun () -> incr reload_count)
      ~subscribe_updated:(fun cb -> updated_cb := cb)
      ~subscribe_changes:(fun cb -> change_cb := cb)
  in
  line "src1a"
    (strs_s !(state.loaded_documents) ^ "|" ^ bool_s state.pending);
  !change_cb "/cfg/opencode/x";
  line "src1b" (bool_s state.pending);
  flush_sources state;
  line "src1c" (strs_s !(state.loaded_documents) ^ "|" ^ string_of_int !reload_count);
  !change_cb "/cfg/opencode/x";
  !change_cb "/zzz";
  line "src1d" (bool_s state.pending);
  flush_sources state;
  line "src1e" (strs_s !(state.loaded_documents) ^ "|" ^ string_of_int !reload_count);
  !change_cb "/cfg/opencode";
  !updated_cb ();
  flush_sources state;
  line "src1f" (strs_s !(state.loaded_documents) ^ "|" ^ string_of_int !reload_count);
  flush_sources state;
  line "src1g" (strs_s !(state.loaded_documents) ^ "|" ^ string_of_int !reload_count);
  (* shell face *)
  let updated = ref 0 in
  let shell = Shell_select.create ~on_updated:(fun () -> incr updated) () in
  let loaded = { entries = shell_entries (Some "bash") } in
  apply_shell shell loaded;
  line "sh1a" (opt_str_s shell.Shell_select.shell ^ "|" ^ string_of_int !updated);
  loaded.entries <- shell_entries (Some "zsh");
  Shell_select.reload shell;
  line "sh1b" (opt_str_s shell.Shell_select.shell ^ "|" ^ string_of_int !updated);
  Shell_select.reload shell;
  line "sh1c" (opt_str_s shell.Shell_select.shell ^ "|" ^ string_of_int !updated);
  loaded.entries <- shell_entries None;
  Shell_select.reload shell;
  line "sh1d" (opt_str_s shell.Shell_select.shell ^ "|" ^ string_of_int !updated);
  let updated = ref 0 in
  let shell = Shell_select.create ~on_updated:(fun () -> incr updated) () in
  let loaded = { entries = shell_entries (Some "a") } in
  apply_shell shell loaded;
  Shell_select.transform shell (fun configure -> configure "b");
  line "sh2a" (opt_str_s shell.Shell_select.shell ^ "|" ^ string_of_int !updated);
  loaded.entries <- shell_entries (Some "c");
  Shell_select.reload shell;
  line "sh2b" (opt_str_s shell.Shell_select.shell ^ "|" ^ string_of_int !updated);
  Shell_select.transform shell (fun _configure -> ());
  line "sh2c" (opt_str_s shell.Shell_select.shell ^ "|" ^ string_of_int !updated);
  Shell_select.transform shell (fun configure -> configure "d");
  line "sh2d" (opt_str_s shell.Shell_select.shell ^ "|" ^ string_of_int !updated);
  (* shell + observe integration *)
  let updated = ref 0 in
  let shell = Shell_select.create ~on_updated:(fun () -> incr updated) () in
  let refresh = ref (fun () -> ()) in
  let loaded =
    observe
      ~entries:
        (scripted
           [
             shell_entries (Some "a");
             shell_entries (Some "a");
             shell_entries (Some "b");
             shell_entries (Some "b");
           ])
      ~subscribe:(fun cb -> refresh := cb)
      ~reload:(fun () -> Shell_select.reload shell)
      ~select:(fun entries -> latest (fun c -> c.Config.shell) entries)
      ()
  in
  apply_shell shell loaded;
  line "sh3a" (opt_str_s shell.Shell_select.shell ^ "|" ^ string_of_int !updated);
  !refresh ();
  line "sh3b" (opt_str_s shell.Shell_select.shell ^ "|" ^ string_of_int !updated);
  !refresh ();
  line "sh3c" (opt_str_s shell.Shell_select.shell ^ "|" ^ string_of_int !updated);
  (* tool output face *)
  let tool_s tool =
    string_of_int tool.Tool_output.limits.max_lines ^ "|"
    ^ string_of_int tool.Tool_output.limits.max_bytes
  in
  let tool_entries = function
    | Some v -> [ doc ~extra:[ ("tool_output", v) ] () ]
    | None -> [ doc () ]
  in
  let tool = Tool_output.create () in
  let loaded =
    { entries = tool_entries (Some (jobj2 "max_lines" (jnum "10") "max_bytes" (jnum "99"))) }
  in
  apply_tool_output tool loaded;
  line "to1a" (tool_s tool);
  loaded.entries <- tool_entries (Some (jobj1 "max_lines" (jnum "5")));
  Tool_output.reload tool;
  line "to1b" (tool_s tool);
  loaded.entries <- tool_entries (Some (Json.Object []));
  Tool_output.reload tool;
  line "to1c" (tool_s tool);
  loaded.entries <- tool_entries None;
  Tool_output.reload tool;
  line "to1d" (tool_s tool);
  let tool = Tool_output.create () in
  let loaded =
    { entries = tool_entries (Some (jobj2 "max_lines" (jnum "1.5") "max_bytes" (jnum "1e3"))) }
  in
  apply_tool_output tool loaded;
  line "to2a" (tool_s tool);
  loaded.entries <-
    tool_entries (Some (jobj2 "max_lines" (jnum "9007199254740991") "max_bytes" (jnum "-5")));
  Tool_output.reload tool;
  line "to2b" (tool_s tool);
  loaded.entries <-
    tool_entries (Some (jobj2 "max_lines" (jnum "9007199254740992") "max_bytes" (jstr "x")));
  Tool_output.reload tool;
  line "to2c" (tool_s tool);
  loaded.entries <- tool_entries (Some (jobj1 "max_lines" (jbool true)));
  Tool_output.reload tool;
  line "to2d" (tool_s tool);
  let tool = Tool_output.create () in
  let loaded = { entries = tool_entries (Some (jobj1 "max_bytes" (jnum "42"))) } in
  Tool_output.transform tool (fun limits -> Tool_output.configure ~max_lines:7 limits);
  apply_tool_output tool loaded;
  line "to3a" (tool_s tool);
  loaded.entries <- tool_entries (Some (jobj1 "max_lines" (jnum "100")));
  Tool_output.reload tool;
  line "to3b" (tool_s tool);
  (* snapshot face *)
  let snap_s snap =
    bool_s snap.Snapshot.enabled ^ "|" ^ bool_s (Snapshot.enabled snap)
  in
  let snap_entries = function
    | Some v -> [ doc ~snapshots:v () ]
    | None -> [ doc () ]
  in
  let snap = Snapshot.create ~vcs_git:true ~local:true () in
  let loaded = { entries = snap_entries (Some false) } in
  line "sn1a" (snap_s snap);
  apply_snapshot snap loaded;
  line "sn1b" (snap_s snap);
  loaded.entries <- snap_entries (Some true);
  Snapshot.reload snap;
  line "sn1c" (snap_s snap);
  loaded.entries <- snap_entries None;
  Snapshot.reload snap;
  line "sn1d" (snap_s snap);
  Snapshot.transform snap (fun configure -> configure false);
  line "sn1e" (snap_s snap);
  loaded.entries <- snap_entries (Some true);
  Snapshot.reload snap;
  line "sn1f" (snap_s snap);
  let snap = Snapshot.create ~vcs_git:true ~local:false () in
  apply_snapshot snap { entries = snap_entries (Some true) };
  line "sn2a" (snap_s snap);
  let snap = Snapshot.create ~vcs_git:false ~local:true () in
  apply_snapshot snap { entries = snap_entries (Some true) };
  line "sn2b" (snap_s snap);
  (* websearch *)
  let selection_s = function
    | Some Disabled -> "disabled"
    | Some Random -> "random"
    | Some (Provider id) -> "provider:" ^ id
    | None -> "none"
  in
  let default_s = function
    | Ok (Some (id, name)) -> id ^ ":" ^ name
    | Ok None -> "none"
    | Error message -> "err:" ^ message
  in
  let providers_s providers =
    "[" ^ String.concat "," (List.map (fun (id, name) -> id ^ ":" ^ name) providers) ^ "]"
  in
  let ws_entries = function
    | Some v -> [ doc ~extra:[ ("websearch", v) ] () ]
    | None -> [ doc () ]
  in
  let stored = ref None in
  let ws = websearch_create ~stored:(fun () -> !stored) () in
  let loaded = { entries = ws_entries None } in
  websearch_add ws "p2" "Beta";
  websearch_add ws "p1" "alpha";
  websearch_add ws "p2" "Dup";
  line "ws1a" (providers_s (websearch_providers ws));
  line "ws1b" (selection_s (websearch_selection ws));
  line "ws1c" (default_s (websearch_default ws));
  line "ws1d" (bool_s (websearch_available ws));
  loaded.entries <- ws_entries (Some (jbool false));
  apply_websearch ws loaded;
  line "ws2a" (selection_s (websearch_selection ws));
  line "ws2b" (default_s (websearch_default ws));
  line "ws2c" (bool_s (websearch_available ws));
  loaded.entries <- ws_entries (Some (jobj1 "provider" (jstr "random")));
  websearch_reload ws;
  line "ws3a" (selection_s (websearch_selection ws));
  line "ws3b" (default_s (websearch_default ws));
  loaded.entries <- ws_entries (Some (jobj1 "provider" (jstr "p1")));
  websearch_reload ws;
  line "ws4a" (default_s (websearch_default ws));
  websearch_transform ws (fun editor -> websearch_add editor "p3" "Gamma");
  line "ws4b" (providers_s (websearch_providers ws));
  websearch_transform ws (fun editor -> editor.providers <- []);
  line "ws4c" (providers_s (websearch_providers ws));
  stored := Some (Provider "p2");
  websearch_transform ws (fun editor -> editor.selection <- Some (Provider "ghost"));
  line "ws4d" (selection_s (websearch_selection ws));
  line "ws4e" (default_s (websearch_default ws));
  let stored = ref None in
  let ws = websearch_create ~stored:(fun () -> !stored) () in
  let loaded = { entries = ws_entries (Some (jobj1 "provider" (jnum "5"))) } in
  websearch_add ws "p1" "alpha";
  apply_websearch ws loaded;
  line "ws5a" (selection_s (websearch_selection ws));
  loaded.entries <- ws_entries (Some (jstr "x"));
  websearch_reload ws;
  line "ws5b" (selection_s (websearch_selection ws));
  loaded.entries <- ws_entries (Some (jbool true));
  websearch_reload ws;
  line "ws5c" (selection_s (websearch_selection ws));
  loaded.entries <- ws_entries (Some (Json.Array []));
  websearch_reload ws;
  line "ws5d" (selection_s (websearch_selection ws));
  loaded.entries <- ws_entries None;
  websearch_reload ws;
  line "ws5e" (selection_s (websearch_selection ws));
  let stored = ref (Some Random) in
  let ws = websearch_create ~stored:(fun () -> !stored) () in
  line "ws6a" (default_s (websearch_default ws));
  line "ws6b" (bool_s (websearch_available ws));
  websearch_add ws "p1" "alpha";
  stored := Some Disabled;
  line "ws6c" (bool_s (websearch_available ws));
  line "ws6d" (default_s (websearch_default ws));
  let stored = ref (Some (Provider "p9")) in
  let ws = websearch_create ~stored:(fun () -> !stored) () in
  let loaded = { entries = ws_entries (Some (jobj1 "provider" (jstr "p1"))) } in
  websearch_add ws "p1" "alpha";
  apply_websearch ws loaded;
  websearch_transform ws (fun editor -> editor.selection <- None);
  line "ws7a" (selection_s (websearch_selection ws));
  loaded.entries <- ws_entries (Some (jobj1 "provider" (jstr "random")));
  websearch_reload ws;
  line "ws7b" (selection_s (websearch_selection ws));
  let ws = websearch_create () in
  websearch_add ws "a" "Same";
  websearch_add ws "b" "Same";
  websearch_add ws "c" "Another";
  line "ws8a" (providers_s (websearch_providers ws));
  (* image *)
  let image_s limits =
    opt_bool_s limits.auto_resize ^ "|" ^ opt_i64_s limits.max_width ^ "|"
    ^ opt_i64_s limits.max_height ^ "|" ^ opt_i64_s limits.max_base64_bytes
  in
  let fresh_image () =
    { auto_resize = None; max_width = None; max_height = None; max_base64_bytes = None }
  in
  let limits = fresh_image () in
  apply_image limits
    {
      entries =
        [
          intg
            ~extra:
              [ ("media", jobj1 "image" (jobj2 "max_width" (jnum "100") "auto_resize" (jbool true))) ]
            ();
          doc ~extra:[ ("media", jobj1 "image" (jobj1 "max_height" (jnum "50"))) ] ();
          intg ~extra:[ ("media", jobj1 "image" (jobj1 "max_width" (jnum "200"))) ] ();
        ];
    };
  line "im1" (image_s limits);
  let limits = fresh_image () in
  apply_image limits
    {
      entries =
        [
          doc ~extra:[ ("media", jobj1 "image" (jobj1 "max_width" (jnum "100"))) ] ();
          doc ~extra:[ ("media", jobj1 "image" (jobj1 "max_width" (jstr "x"))) ] ();
        ];
    };
  line "im2a" (image_s limits);
  let limits = fresh_image () in
  apply_image limits
    {
      entries =
        [
          doc ~extra:[ ("media", jobj1 "image" (jobj1 "max_width" (jnum "100"))) ] ();
          doc ~extra:[ ("media", jobj1 "image" (jobj1 "max_width" (jnum "1.5"))) ] ();
        ];
    };
  line "im2b" (image_s limits);
  let limits = fresh_image () in
  apply_image limits
    {
      entries =
        [
          doc ~extra:[ ("media", jobj1 "image" (jobj1 "max_width" (jnum "100"))) ] ();
          doc ~extra:[ ("media", Json.Object []) ] ();
          doc ~extra:[ ("media", jobj1 "image" Json.Null) ] ();
          doc ~extra:[ ("media", jstr "x") ] ();
        ];
    };
  line "im2c" (image_s limits);
  let limits = fresh_image () in
  apply_image limits
    {
      entries =
        [
          doc
            ~extra:
              [ ("media", jobj1 "image" (jobj2 "max_base64_bytes" (jnum "12345") "auto_resize" (jbool false))) ]
            ();
        ];
    };
  line "im3" (image_s limits);
  (* compaction *)
  let compaction_s settings =
    opt_bool_s settings.auto ^ "|" ^ opt_bool_s settings.background ^ "|"
    ^ opt_i64_s settings.buffer ^ "|" ^ opt_i64_s settings.keep
  in
  let fresh_compaction () =
    { auto = None; background = None; buffer = None; keep = None }
  in
  let settings = fresh_compaction () in
  apply_compaction settings
    {
      entries =
        [
          doc
            ~extra:
              [
                ( "compaction",
                  jobj3 "auto" (jbool true) "buffer" (jnum "10") "keep"
                    (jobj1 "tokens" (jnum "500")) );
              ]
            ();
          intg
            ~extra:
              [ ("compaction", jobj2 "auto" (jbool false) "background" (jbool true)) ]
            ();
        ];
    };
  line "cp1" (compaction_s settings);
  let settings = fresh_compaction () in
  apply_compaction settings
    {
      entries =
        [
          intg ~extra:[ ("compaction", jobj1 "auto" (jbool false)) ] ();
          doc ~extra:[ ("compaction", jobj1 "buffer" (jnum "3")) ] ();
        ];
    };
  line "cp2" (compaction_s settings);
  let settings = fresh_compaction () in
  apply_compaction settings
    {
      entries =
        [
          doc ~extra:[ ("compaction", jobj1 "keep" (jobj1 "tokens" (jnum "500"))) ] ();
          doc ~extra:[ ("compaction", jobj1 "keep" (jobj1 "tokens" (jstr "x"))) ] ();
        ];
    };
  line "cp3a" (compaction_s settings);
  let settings = fresh_compaction () in
  apply_compaction settings
    {
      entries =
        [
          doc ~extra:[ ("compaction", jobj1 "keep" (jobj1 "tokens" (jnum "500"))) ] ();
          doc ~extra:[ ("compaction", jobj1 "keep" (jnum "5")) ] ();
          doc ~extra:[ ("compaction", jobj1 "keep" (Json.Object [])) ] ();
          doc ~extra:[ ("compaction", jobj1 "buffer" (jnum "2.5")) ] ();
        ];
    };
  line "cp3b" (compaction_s settings);
  (* location watcher *)
  let trace = ref [] in
  apply_location_watcher
    (fun items -> trace := strs_s items :: !trace)
    {
      entries =
        [
          doc
            ~extra:
              [
                ( "watcher",
                  jobj1 "ignore"
                    (Json.Array [ jstr "a"; jnum "1"; jstr "b"; Json.Null; jbool true ]) );
              ]
            ();
          intg ~extra:[ ("watcher", jobj1 "ignore" (Json.Array [])) ] ();
          doc ~extra:[ ("watcher", jobj1 "ignore" (jstr "x")) ] ();
          doc ();
          doc ~extra:[ ("watcher", Json.Object []) ] ();
        ];
    };
  line "lw1" (String.concat ";" (List.rev !trace));
  let trace = ref [] in
  apply_location_watcher
    (fun items -> trace := strs_s items :: !trace)
    { entries = [ doc ~extra:[ ("watcher", jstr "x") ] (); Directory "/cfg" ] };
  line "lw2" (String.concat ";" (List.rev !trace));
  (* worktree *)
  let trace = ref [] in
  let wt_entry directory = doc ~extra:[ ("worktree", jobj1 "directory" directory) ] () in
  apply_worktree ~home:"/home/u" ~project_canonical:"/proj"
    (fun directory -> trace := directory :: !trace)
    {
      entries =
        [
          wt_entry (jstr "~/wt");
          wt_entry (jstr "rel/path");
          wt_entry (jstr "/abs/path");
          wt_entry (jstr "~");
          wt_entry (jstr "~/");
          wt_entry (jstr "");
          wt_entry (jstr "a//b");
          wt_entry (jnum "5");
          doc ~extra:[ ("worktree", Json.Object []) ] ();
          Directory "/cfg";
        ];
    };
  line "wt1" (String.concat ";" (List.rev !trace))
