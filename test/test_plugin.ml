open Ocaml_opencode_lib

let must_parse text =
  match Json.parse text with
  | Ok value -> value
  | Error error -> failwith (Json.error_to_string error)

let () =
  (* Config entry shapes: string, or { package, options? }. *)
  let entries, diagnostics =
    Plugin.decode_entries
      (match
         must_parse
           {|["opencode-foo", {"package":"@acme/bar","options":{"x":1}},
              {"package":"baz"}, {"options":{}}, 42,
              {"package":"qux","options":[1]}]|}
       with
      | Json.Array items -> items
      | _ -> assert false)
  in
  assert (List.length entries = 3);
  assert (List.length diagnostics = 3);
  assert (Plugin.entry_target (List.nth entries 0) = "opencode-foo");
  assert (
    Json.to_string (Plugin.entry_to_json (List.nth entries 1))
    = {|{"package":"@acme/bar","options":{"x":1}}|});
  assert (
    Json.to_string (Plugin.entry_to_json (List.nth entries 2))
    = {|{"package":"baz"}|});
  (* Remove operations: "-target" removes, "-" alone errors verbatim. *)
  (match Plugin.operation_of_entry (Plugin.Spec "-opencode-foo") with
  | Ok (Plugin.Remove "opencode-foo") -> ()
  | _ -> assert false);
  (match Plugin.operation_of_entry (Plugin.Spec "-") with
  | Error "Plugin remove operation requires a target" -> ()
  | _ -> assert false);
  (* Relative and file:// targets resolve against the config dir. *)
  assert (
    Plugin.resolve_target ~config_directory:"/cfg" "./mine"
    = "/cfg/./mine");
  assert (
    Plugin.resolve_target ~config_directory:"/cfg" "file:///abs/mine"
    = "/abs/mine");
  assert (
    Plugin.resolve_target ~config_directory:"/cfg" "opencode-foo"
    = "opencode-foo");
  (* Explicit config applied last removes auto-discovered plugins. *)
  let applied =
    Plugin.apply_operations
      [
        Plugin.Add { target = "a"; options = [] };
        Plugin.Add { target = "b"; options = [] };
        Plugin.Remove "a";
        Plugin.Add { target = "a"; options = [] };
      ]
  in
  assert (
    List.map
      (function Plugin.Add { target; _ } -> target | Plugin.Remove t -> "-" ^ t)
      applied
    = [ "b"; "a" ]);
  (* Skipped list targets. *)
  assert (Plugin.is_skipped_target "-x");
  assert (Plugin.is_skipped_target "*");
  assert (Plugin.is_skipped_target "acme.*");
  assert (Plugin.is_skipped_target "opencode.tool.read");
  assert (not (Plugin.is_skipped_target "opencode-foo"));
  (* Discovery: plugin/ and plugins/, .ts/.js files and directories,
     sorted by target; other files ignored. *)
  let root = Filename.temp_file "plugin-test" "" in
  Sys.remove root;
  Unix.mkdir root 0o755;
  let mkdir path = Unix.mkdir path 0o755 in
  mkdir (Filename.concat root "plugin");
  mkdir (Filename.concat root "plugins");
  let touch path =
    let channel = open_out path in
    close_out channel
  in
  touch (Filename.concat root "plugin/b.ts");
  touch (Filename.concat root "plugin/a.js");
  touch (Filename.concat root "plugin/skip.txt");
  mkdir (Filename.concat root "plugins/pkg");
  touch (Filename.concat root "plugins/c.ts");
  let discovered = Plugin.discover_in root in
  assert (
    List.map Filename.basename discovered = [ "a.js"; "b.ts"; "c.ts"; "pkg" ]);
  (* Entrypoints and package id fallbacks. *)
  let pkg = Filename.concat root "plugins/pkg" in
  touch (Filename.concat pkg "index.ts");
  touch (Filename.concat pkg "tui.ts");
  let entrypoints = Plugin.resolve_entrypoints pkg in
  assert (entrypoints.Plugin.server <> None);
  assert (entrypoints.Plugin.tui <> None);
  assert (entrypoints.Plugin.rpc = None);
  assert (Plugin.package_id pkg = "pkg");
  assert (Plugin.package_id ~name:"@acme/pkg" pkg = "@acme/pkg");
  assert (Plugin.configuration_target entrypoints = Some Plugin.Server_config);
  assert (
    Plugin.configuration_target
      { Plugin.no_entrypoints with Plugin.tui = Some "tui.ts" }
    = Some Plugin.Tui_config);
  assert (Plugin.configuration_target Plugin.no_entrypoints = None);
  (* Info JSON: optional fields omitted, discriminators exact. *)
  let info =
    {
      Plugin.id = Some "acme";
      source =
        Plugin.Package
          {
            target = "@acme/bar@1.0.0";
            version = Some "1.0.0";
            outdated = true;
            updating = false;
          };
      features = { Plugin.no_features with Plugin.server = true };
      state = Plugin.failed_state "boom";
    }
  in
  assert (
    Json.to_string (Plugin.info_to_json info)
    = {|{"id":"acme","source":{"type":"package","target":"@acme/bar@1.0.0","version":"1.0.0","outdated":true},"features":{"server":true},"state":{"status":"failed","error":"boom"}}|});
  (* List output: table, builtin filter, dedupe, hash shortening. *)
  let builtin =
    {
      Plugin.id = Some "opencode.core";
      source = Plugin.Builtin;
      features = Plugin.no_features;
      state = Plugin.Active;
    }
  in
  let local =
    {
      Plugin.id = None;
      source = Plugin.Local "/cfg/plugin/mine";
      features = Plugin.no_features;
      state = Plugin.Active;
    }
  in
  assert (Plugin.list_output [] [] = "No plugins found");
  assert (Plugin.format_list [ builtin ] [] = "");
  let output =
    Plugin.format_list ~builtin:true [ builtin; info; local ]
      [
        { Plugin.target = "/cfg/plugin/mine"; version = Some "local" };
        { Plugin.target = "tui-only"; version = None };
        { Plugin.target = "tui-only"; version = None };
      ]
  in
  assert (
    output
    = "ID             VERSION  SOURCE\n\
       -              local    /cfg/plugin/mine\n\
       -              -        tui-only\n\
       acme           1.0.0    @acme/bar@1.0.0\n\
       opencode.core  -        builtin");
  assert (Plugin.display_version (String.make 40 'a') = "aaaaaaa");
  assert (Plugin.display_version "1.2.3" = "1.2.3");
  (* Inventory wording. *)
  let items =
    [
      {
        Plugin.runtime = Plugin.Server;
        target = "a";
        name = "a";
        version = Some "1.0.0";
        outdated = true;
        error = None;
      };
      {
        Plugin.runtime = Plugin.Tui;
        target = "b";
        name = "b";
        version = None;
        outdated = false;
        error = Some "offline";
      };
    ]
  in
  assert (
    Plugin.format_inventory items
    = "Server\n  a 1.0.0 (update available)\nTUI\n  b (check failed)");
  assert (Plugin.check_output [] = "No package plugins found");
  assert (Plugin.not_configured "x" = "Plugin is not configured: x");
  (* Add/remove wording. *)
  assert (
    Plugin.added_message ~package:"p" ~config_path:"/cfg/opencode.json"
      ~changed:true
    = {|Plugin "p" installed and added to /cfg/opencode.json|});
  assert (
    Plugin.added_message ~package:"p" ~config_path:"/cfg/opencode.json"
      ~changed:false
    = {|Plugin "p" is already configured in /cfg/opencode.json|});
  assert (
    Plugin.removed_message ~package:"p" ~paths:[]
    = {|Plugin "p" is not configured|});
  assert (
    Plugin.removed_message ~package:"p" ~paths:[ "/a.json"; "/b.json" ]
    = {|Plugin "p" removed from /a.json, /b.json|});
  (* Load diagnostics verbatim. *)
  assert (
    Plugin.entrypoint_not_found "x" = "Plugin entrypoint not found: x");
  assert (
    Plugin.invalid_definition
    = "Plugin must export a default definition with an id and an effect or \
       setup function.");
  (* Hooks: points, failure channel, order, provider scope, dispose. *)
  assert (Plugin.is_hook_point "tool" "execute.before");
  assert (Plugin.is_hook_point "session" "experimental.model.resolve");
  assert (not (Plugin.is_hook_point "session" "bogus"));
  assert (Plugin.hook_may_fail "tool" "execute.before");
  assert (not (Plugin.hook_may_fail "tool" "execute.after"));
  let registry = Plugin.create_registry () in
  let event = ref [] in
  let dispose_first =
    Plugin.register registry ~domain:"session" ~name:"context" (fun event ->
        event := "first" :: !event;
        Ok ())
  in
  let _dispose =
    Plugin.register registry ~domain:"session" ~name:"context"
       ~provider_id:"anthropic" (fun event ->
         event := "anthropic" :: !event;
         Ok ()) in
  assert (Plugin.has registry ~domain:"session" ~name:"context" ());
  (match
     Plugin.trigger registry ~domain:"session" ~name:"context"
       ~provider_id:"openai" event
   with
  | Ok _ -> assert (!event = [ "first" ])
  | Error _ -> assert false);
  event := [];
  (match
     Plugin.trigger registry ~domain:"session" ~name:"context"
       ~provider_id:"anthropic" event
   with
  | Ok _ -> assert (!event = [ "anthropic"; "first" ])
  | Error _ -> assert false);
  dispose_first ();
  event := [];
  (match
     Plugin.trigger registry ~domain:"session" ~name:"context"
       ~provider_id:"anthropic" event
   with
  | Ok _ -> assert (!event = [ "anthropic" ])
  | Error _ -> assert false);
  (* A failing execute.before rejects and stops later callbacks. *)
  let tool_registry = Plugin.create_registry () in
  let _dispose =
    Plugin.register tool_registry ~domain:"tool" ~name:"execute.before"
       (fun _ -> Error "blocked") in
  let _dispose =
    Plugin.register tool_registry ~domain:"tool" ~name:"execute.before"
       (fun _ -> failwith "must not run") in
  (match
     Plugin.trigger tool_registry ~domain:"tool" ~name:"execute.before" ()
   with
  | Error "blocked" -> ()
  | _ -> assert false);
  print_endline "test_plugin ok"
