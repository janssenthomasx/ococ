open Ocaml_opencode_lib
(* plugin disable/uninstall/enable parity:
   - cli config "-target" disables TUI plugin id, later add re-enables
     (tui plugin/context.tsx reconcile fold)
   - config "-target" remove operation drops earlier server add,
     later add re-adds (core/config/plugin/source.ts)
   - builtin server plugin disable/re-enable sequential, guarded stays
   - serve plugin API routes exist (list/gui/check/update only,
     original has no disable/uninstall endpoint) *)

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let () =
  (* TUI config fold *)
  assert_true "default enabled"
    (Plugin.tui_enabled_of_targets [] "opencode.diff");
  assert_true "-id disables"
    (not (Plugin.tui_enabled_of_targets [ "-opencode.diff" ] "opencode.diff"));
  assert_true "-id other unaffected"
    (Plugin.tui_enabled_of_targets [ "-opencode.diff" ] "opencode.stats");
  assert_true "later add re-enables"
    (Plugin.tui_enabled_of_targets
       [ "-opencode.diff"; "opencode.diff" ] "opencode.diff");
  assert_true "later remove disables again"
    (not
       (Plugin.tui_enabled_of_targets
          [ "-opencode.diff"; "opencode.diff"; "-opencode.diff" ]
          "opencode.diff"));
  assert_true "wildcard disables"
    (not (Plugin.tui_enabled_of_targets [ "-opencode.*" ] "opencode.diff"));
  assert_true "star disables external"
    (not (Plugin.tui_enabled_of_targets [ "-*" ] "my.plugin"));
  assert_true "external -id disables"
    (not (Plugin.tui_enabled_of_targets [ "my-pkg"; "-my.plugin" ] "my.plugin"));
  (* server config operations *)
  let ops entries =
    List.filter_map
      (fun e ->
        match Plugin.operation_of_entry e with
        | Ok op -> Some op
        | Error _ -> None)
      entries
  in
  let targets entries =
    Plugin.apply_operations (ops entries)
    |> List.filter_map (function
         | Plugin.Add { target; _ } -> Some target
         | Plugin.Remove _ -> None)
  in
  assert_true "server -target removes earlier add"
    (targets [ Plugin.Spec "foo"; Plugin.Spec "-foo" ] = []);
  assert_true "server later add re-adds"
    (targets [ Plugin.Spec "foo"; Plugin.Spec "-foo"; Plugin.Spec "foo" ]
     = [ "foo" ]);
  (* builtin sequential *)
  assert_true "builtin disabled by -id"
    (not
       (Plugin.builtin_enabled (ops [ Plugin.Spec "-opencode.goal" ])
          "opencode.goal"));
  assert_true "builtin re-enabled by later add"
    (Plugin.builtin_enabled
       (ops [ Plugin.Spec "-opencode.goal"; Plugin.Spec "opencode.goal" ])
       "opencode.goal");
  assert_true "guarded builtin stays"
    (Plugin.builtin_enabled
       (ops [ Plugin.Spec "-opencode.provider.opencode" ])
       "opencode.provider.opencode");
  (* serve routes: exactly list/gui/check/update *)
  let plugin_routes =
    List.filter
      (fun (r : Protocol.route) -> r.group = "server.plugin")
      Protocol.routes
    |> List.map (fun (r : Protocol.route) -> r.operation)
    |> List.sort String.compare
  in
  assert_true "serve plugin routes"
    (plugin_routes
     = [ "plugin.check"; "plugin.gui"; "plugin.list"; "plugin.update" ]);
  print_endline "test_plugstate ok"
