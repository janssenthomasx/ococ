(* Differential oracle for tui_slash: real lib/tui_slash.ml
   over the Tui_input completion_option face. *)

let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if c = '\\' then Buffer.add_string buf "\\\\"
      else if code >= 32 && code <= 126 then Buffer.add_char buf c
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" code))
    s;
  Buffer.contents buf

let line label value = Printf.printf "%s=%s\n" label (esc value)
let bool_s b = if b then "true" else "false"
let opt_s = function Some s -> s | None -> "<none>"

let context_s = function
  | Tui_slash.App -> "app"
  | Tui_slash.Prompt -> "prompt"
  | Tui_slash.Session -> "session"
  | Tui_slash.Feature -> "feature"

let print_resolve name =
  match Tui_slash.resolve name with
  | None -> line ("resolve:" ^ name) "<none>"
  | Some c ->
      line
        ("resolve:" ^ name)
        (Printf.sprintf "%s|%s|%s|%s|%s|args=%s|cond=%s|desc=%s" c.id
           c.name c.title c.group (context_s c.context)
           (bool_s c.arguments) (bool_s c.conditional)
           (opt_s c.description))

let print_option index (o : Tui_input.completion_option) =
  line
    (Printf.sprintf "opt%d" index)
    (Printf.sprintf "%s|dlen=%d|disp=%s|desc=%s|q=%s|args=%s|alias=%s|cid=%s"
       o.value (String.length o.display) o.display (opt_s o.description)
       (bool_s o.queueable) (bool_s o.takes_arguments)
       (String.concat "," o.aliases) (opt_s o.command_id))

let print_options label options =
  line (label ^ ":count") (string_of_int (List.length options));
  List.iteri (fun i o -> print_option i o) options

let () =
  List.iter print_resolve
    [ "sessions"; "resume"; "continue"; "session"; "model"; "models";
      "agent"; "agents"; "q"; "quit"; "exit"; "worktree"; "worktrees";
      "theme"; "themes"; "btw"; "cd"; "login"; "auth"; "web"; "thinking";
      "effort"; "projects"; "project"; "nope"; "" ];
  List.iter
    (fun name -> line ("slash:" ^ name) (bool_s (Tui_slash.is_slash_name name)))
    [ "new"; "rename"; "model"; "nope"; "q" ];
  List.iter
    (fun name ->
      line
        ("sesscmd:" ^ name)
        (bool_s (Tui_slash.is_session_command_name name)))
    [ "rename"; "timeline"; "new"; "btw"; "terminal"; "compact"; "nope" ];
  List.iter
    (fun name ->
      line
        ("builtin:" ^ name)
        (bool_s (Tui_slash.is_builtin_server_command name)))
    [ "goal"; "init"; "review"; "automation"; "sessions"; "" ];
  let goal = Tui_slash.goal_server_command in
  line "goal:name" goal.server_name;
  line "goal:desc" (opt_s goal.server_description);
  print_options "A" (Tui_slash.completion_options ());
  print_options "B" (Tui_slash.completion_options ~in_session:false ());
  print_options "C"
    (Tui_slash.completion_options ~highlights:true ~update:true
       ~restart:true ());
  print_options "D"
    (Tui_slash.completion_options
       ~server:
         [ { Tui_slash.server_name = "custom";
             server_description = Some "Custom cmd" };
           { Tui_slash.server_name = "goal";
             server_description = Some "override goal" };
           { Tui_slash.server_name = "zeta"; server_description = None } ]
       ());
  print_options "E" (Tui_slash.completion_options ~goal_enabled:false ());
  print_options "F"
    (Tui_slash.completion_options
       ~plugin:
         [ { Tui_slash.plugin_id = "plug.x"; plugin_name = "xcmd";
             plugin_aliases = [ "x" ];
             plugin_description = Some "X cmd"; plugin_arguments = true };
           { Tui_slash.plugin_id = "plug.y"; plugin_name = "acmd";
             plugin_aliases = []; plugin_description = None;
             plugin_arguments = false } ]
       ());
  let print_mini label options =
    line (label ^ ":count") (string_of_int (List.length options));
    List.iteri
      (fun i (o : Tui_slash.mini_option) ->
        line
          (Printf.sprintf "mini%d" i)
          (Printf.sprintf "%s|%s|%s" o.mini_name o.mini_display
             o.mini_description))
      options
  in
  print_mini "MA" (Tui_slash.mini_options ());
  print_mini "MB"
    (Tui_slash.mini_options
       ~server:
         [ ("deploy", "Deploy it", "mcp"); ("editor", "shadow", "server");
           ("alpha", "Alpha cmd", "server"); ("q", "shadow q", "mcp") ]
       ())
