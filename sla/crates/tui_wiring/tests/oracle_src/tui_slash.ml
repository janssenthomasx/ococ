type server_command = { server_name:string; server_description:string option }
type plugin_command = { plugin_id:string; plugin_name:string;
  plugin_aliases:string list; plugin_description:string option;
  plugin_arguments:bool }
type entry = { id:string; title:string }
let registry =
  [ { id="session.fork"; title="Fork session" };
    { id="compact"; title="Compact" };
    { id="custom.cmd"; title="Custom Command" } ]
let completion_options ~goal_enabled ~server ~plugin () =
  Twlog.logf "tui_slash.completion_options goal=%s server=[%s] plugin=[%s]"
    (Twlog.bool_s goal_enabled)
    (String.concat ";" (List.map (fun s ->
       Twlog.esc s.server_name ^ "=" ^ Twlog.opt_s s.server_description) server))
    (String.concat ";" (List.map (fun p ->
       Printf.sprintf "id=%s name=%s aliases=[%s] desc=%s args=%s"
         (Twlog.esc p.plugin_id) (Twlog.esc p.plugin_name)
         (Twlog.list_s p.plugin_aliases) (Twlog.opt_s p.plugin_description)
         (Twlog.bool_s p.plugin_arguments)) plugin));
  let base =
    [ { Tui_input.display="/help"; value="help"; description=Some "Help";
        kind=Tui_input.OCommand; is_directory=false; aliases=["h"];
        queueable=false; takes_arguments=false; command_id=Some "help" } ] in
  let goal =
    if goal_enabled then
      [ { Tui_input.display="/goal"; value="goal"; description=None;
          kind=Tui_input.OCommand; is_directory=false; aliases=[];
          queueable=false; takes_arguments=true; command_id=Some "goal" } ]
    else [] in
  let server_opts = List.map (fun s ->
    { Tui_input.display="/" ^ s.server_name; value=s.server_name;
      description=s.server_description; kind=Tui_input.OCommand;
      is_directory=false; aliases=[]; queueable=false;
      takes_arguments=false; command_id=Some ("server:" ^ s.server_name) })
    server in
  let plugin_opts = List.map (fun p ->
    { Tui_input.display="/" ^ p.plugin_name; value=p.plugin_name;
      description=p.plugin_description; kind=Tui_input.OCommand;
      is_directory=false; aliases=p.plugin_aliases; queueable=false;
      takes_arguments=p.plugin_arguments; command_id=Some p.plugin_id })
    plugin in
  base @ goal @ server_opts @ plugin_opts
