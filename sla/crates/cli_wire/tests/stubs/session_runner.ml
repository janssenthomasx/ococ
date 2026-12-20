type delivery = Steer | Queue

type t = unit

let create ~store:_ ~agents:_ ~cwd ~provider:_ ?title_provider ?sleep_ms
    ?on_event ?ask ?formatter ?tool_output ?tool_hooks () =
  let flag c present = if present then c else "-" in
  let flags =
    String.concat ""
      [
        flag "T" (title_provider <> None);
        flag "S" (sleep_ms <> None);
        flag "E" (on_event <> None);
        flag "A" (ask <> None);
        flag "F" (formatter <> None);
        flag "O" (tool_output <> None);
        flag "H" (tool_hooks <> None);
      ]
  in
  Trace.add ("session_runner.create|" ^ cwd ^ "|" ^ flags);
  ()
