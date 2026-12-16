(* Tui_slash registry vs original app.tsx / prompt/index.tsx /
   routes/session/index.tsx / session-frame.tsx / feature-plugins /
   autocomplete.tsx / mini footer.prompt.tsx. *)

open Ocaml_opencode_lib

let names =
  List.map (fun c -> c.Tui_slash.name) Tui_slash.registry

let () =
  (* full original list, in registry order *)
  assert (
    names
    = [
        "sessions"; "new"; "clear"; "open"; "models"; "agents"; "usage";
        "mcps"; "variants"; "connect"; "highlights"; "settings";
        "status"; "update"; "pair"; "restart"; "reload"; "debug";
        "themes"; "help"; "exit"; "cd"; "editor"; "skills"; "worktrees";
        "rename"; "timeline"; "find"; "fork"; "compact"; "undo"; "redo";
        "copy"; "export"; "terminal"; "btw"; "diff"; "plugins"; "stats";
      ]);
  (* aliases resolve to the same command id *)
  let id name =
    (Option.get (Tui_slash.resolve name)).Tui_slash.id
  in
  assert (id "resume" = "session.list" && id "continue" = "session.list");
  assert (id "projects" = "open.menu" && id "project" = "open.menu");
  assert (id "thinking" = "variant.list" && id "effort" = "variant.list");
  assert (id "login" = "provider.connect" && id "auth" = "provider.connect");
  assert (id "web" = "server.pair");
  assert (id "quit" = "app.exit" && id "q" = "app.exit");
  assert (id "connect" = "provider.connect");
  assert (id "btw" = "session.aside");
  assert (id "worktrees" = "session.move");
  assert (id "model" = "model.list" && id "agent" = "agent.list");
  assert (id "session" = "session.list" && id "theme" = "theme.switch");
  (* demo-only names do not exist *)
  List.iter
    (fun name -> assert (Tui_slash.resolve name = None))
    [ "worktree"; "fmt"; "form"; "permission" ];
  (* argument commands insert instead of running *)
  let args name = (Option.get (Tui_slash.resolve name)).Tui_slash.arguments in
  assert (args "cd" && args "rename" && args "btw");
  assert (not (args "new" || args "compact" || args "exit"));
  (* completion options: sorted, /name display, padded, conditional
     and session-only filtering, server commands queueable *)
  let options =
    Tui_slash.completion_options
      ~server:
        [ { Tui_slash.server_name = "review";
            server_description = Some "Review changes" } ]
      ()
  in
  let displays =
    List.map
      (fun (o : Tui_input.completion_option) -> String.trim o.display)
      options
  in
  assert (displays = List.sort String.compare displays);
  assert (List.mem "/models" displays && List.mem "/review" displays);
  assert (not (List.mem "/highlights" displays));
  assert (not (List.mem "/update" displays));
  assert (not (List.mem "/restart" displays));
  let review =
    List.find
      (fun (o : Tui_input.completion_option) -> o.value = "review")
      options
  in
  assert (review.queueable && not review.takes_arguments);
  let btw =
    List.find
      (fun (o : Tui_input.completion_option) -> o.value = "btw")
      options
  in
  assert (btw.takes_arguments);
  assert (
    btw.description
    = Some
        "One-shot answer from the session's context without adding to \
         the conversation");
  (* padding: every display padded to same width (max+2) *)
  let widths =
    List.map
      (fun (o : Tui_input.completion_option) -> String.length o.display)
      options
  in
  assert (List.for_all (fun w -> w = List.hd widths) widths);
  (* home route: session commands hidden *)
  let home = Tui_slash.completion_options ~in_session:false () in
  let home_names =
    List.map (fun (o : Tui_input.completion_option) -> o.value) home
  in
  assert (not (List.mem "compact" home_names));
  assert (List.mem "models" home_names);
  (* mini builtins + server merge, :mcp suffix, hidden override *)
  let mini =
    Tui_slash.mini_options
      ~server:
        [ ("review", "Review", "mcp"); ("new", "shadow", "config") ]
      ()
  in
  let mini_displays = List.map (fun o -> o.Tui_slash.mini_display) mini in
  assert (
    mini_displays
    = [ "/compact"; "/editor"; "/exit"; "/new"; "/q"; "/quit";
        "/review:mcp"; "/settings" ]);
  let new_opt =
    List.find (fun o -> o.Tui_slash.mini_name = "new") mini
  in
  assert (new_opt.mini_description = "start a new session");
  assert (Mini.is_editor_command " /editor ");
  assert (Mini.is_exit_command "/q" && Mini.is_exit_command ":q");
  print_endline "test_tui_slash ok"
