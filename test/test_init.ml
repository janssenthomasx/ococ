(* Batch22 init: home footer MCP + plugin-failed status
   (feature-plugins/home/footer.tsx) and async startup data
   (update check off the first frame). *)

open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let home_state ~width ~mcp_servers ~plugin_failed =
  let session = Session.create_new () in
  let tui =
    Tui.create ~model:"mock-1" ~provider:"mock" ~directory:"/tmp/proj"
      ~color_enabled:false session
  in
  Tui_app.create ~width ~height:40 ~mcp_servers ~plugin_failed tui

let mcp name status : Tui_dialogs.mcp_server =
  { name; status; error = None; integration_id = None }

let () =
  (* footer: connected MCP + 1 failed plugin, commands shown *)
  let state =
    home_state ~width:160
      ~mcp_servers:[ mcp "echo" "connected" ]
      ~plugin_failed:1
  in
  let screen =
    String.concat "\n"
      (Tui_app.render_lines ~color:false ~width:160 ~height:40 state)
  in
  assert (contains screen "⊙ 1 MCP /mcps");
  assert (contains screen "⊙ 1 plugin failed /plugins");
  assert (contains screen "2.5.1");
  (* plural + failed MCP wins over connected count *)
  let state =
    home_state ~width:160
      ~mcp_servers:[ mcp "a" "connected"; mcp "b" "failed" ]
      ~plugin_failed:2
  in
  let screen =
    String.concat "\n"
      (Tui_app.render_lines ~color:false ~width:160 ~height:40 state)
  in
  assert (contains screen "1 MCP failed /mcps");
  assert (contains screen "2 plugins failed /plugins");
  (* no MCP rows and no failures: footer is version only *)
  let state = home_state ~width:160 ~mcp_servers:[] ~plugin_failed:0 in
  let screen =
    String.concat "\n"
      (Tui_app.render_lines ~color:false ~width:160 ~height:40 state)
  in
  assert (not (contains screen "/mcps"));
  assert (not (contains screen "/plugins"));
  (* narrow: /plugins hidden below 80, /mcps below 64 *)
  let state =
    home_state ~width:70
      ~mcp_servers:[ mcp "echo" "connected" ]
      ~plugin_failed:1
  in
  let screen =
    String.concat "\n"
      (Tui_app.render_lines ~color:false ~width:70 ~height:40 state)
  in
  assert (contains screen "1 MCP /mcps");
  assert (contains screen "1 plugin failed");
  assert (not (contains screen "/plugins"));
  (* update check is async: a slow fetch does not block the
     first screens build, and the landed state is read later *)
  let started = Unix.gettimeofday () in
  let check : Tui_data.update_check =
    {
      fetch =
        (fun _ ->
          Thread.delay 0.4;
          Ok {|{"version":"9.9.9"}|});
      current = "0.0.1-test-init";
      channel = "latest";
    }
  in
  let first = Tui_data.update_state_async check in
  let elapsed = Unix.gettimeofday () -. started in
  assert (elapsed < 0.2);
  assert (first = Tui_screens.Update_current);
  assert (Tui_data.update_pending ());
  Thread.delay 0.6;
  assert (not (Tui_data.update_pending ()));
  assert (
    Tui_data.update_state_async check
    = Tui_screens.Update_available_version "9.9.9");
  print_endline "test_init ok"
