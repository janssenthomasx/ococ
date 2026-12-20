type t = unit

let create ~surface ~store:_ ~agents:_ ~cwd ~provider:_ ?title_provider:_
    ?sleep_ms:_ ?on_event:_ ?compaction ?formatter ?tool_output:_
    ?tool_hooks:_ ~permission_mode () =
  Trace.add
    ("runner_multistep.create|" ^ surface ^ "|" ^ cwd ^ "|" ^ permission_mode
    ^ "|F="
    ^ (if formatter <> None then "1" else "0")
    ^ "|C="
    ^ if compaction <> None then "1" else "0");
  ()
