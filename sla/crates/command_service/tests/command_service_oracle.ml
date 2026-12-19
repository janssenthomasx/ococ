let esc s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let n = Char.code c in
      if n >= 32 && n <= 126 && c <> '\\' then Buffer.add_char b c
      else if c = '\\' then Buffer.add_string b "\\\\"
      else Buffer.add_string b (Printf.sprintf "\\x%02x" n))
    s;
  Buffer.contents b

let info_canon (info : Command_service.info) =
  "(" ^ esc info.name ^ ","
  ^ (match info.description with Some s -> esc s | None -> "-")
  ^ ")"

let list_canon service =
  "[" ^ String.concat "," (List.map info_canon (Command_service.list service)) ^ "]"

let invocation : Command_service.invocation =
  {
    session_id = "ses_test";
    prompt_text = "hello";
    prompt_files = [ "a.txt"; "b.txt" ];
    delivery = "steer";
  }

let execute_canon service name =
  match Command_service.execute service ~name invocation with
  | Ok () -> "ok"
  | Error e ->
      let command =
        match e with
        | Command_service.Not_found { command; _ } -> command
        | Command_service.Execution { command; _ } -> command
      in
      "err:" ^ esc (Command_service.error_tag e) ^ ":" ^ esc command ^ ":"
      ^ esc (Command_service.error_message e)

let () =
  let service = Command_service.create () in
  Printf.printf "S0 list=%s\n" (list_canon service);
  Command_service.transform service (fun editor ->
      editor.add
        {
          Command_service.name = "goal";
          description = Some "First";
          execute = (fun _ -> Ok ());
        };
      editor.add
        {
          Command_service.name = "other";
          description = None;
          execute =
            (fun inv ->
              if
                inv.session_id = "ses_test" && inv.prompt_text = "hello"
                && inv.prompt_files = [ "a.txt"; "b.txt" ] && inv.delivery = "steer"
              then Ok ()
              else Error "bad invocation");
        });
  Printf.printf "S1 list=%s\n" (list_canon service);
  Printf.printf "S1 get-goal=%s\n"
    (match Command_service.get service "goal" with Some i -> info_canon i | None -> "-");
  Printf.printf "S1 get-missing=%s\n"
    (match Command_service.get service "missing" with Some i -> info_canon i | None -> "-");
  Command_service.transform service (fun editor ->
      editor.add
        {
          Command_service.name = "goal";
          description = Some "Second";
          execute = (fun _ -> Error "command failed");
        });
  Printf.printf "S2 list=%s\n" (list_canon service);
  Printf.printf "E goal=%s\n" (execute_canon service "goal");
  Printf.printf "E other=%s\n" (execute_canon service "other");
  Printf.printf "E nope=%s\n" (execute_canon service "nope")
