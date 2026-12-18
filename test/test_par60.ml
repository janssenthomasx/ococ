open Ocaml_opencode_lib

let contains needle haystack =
  let n = String.length needle and len = String.length haystack in
  let rec go i =
    i + n <= len && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let count needle haystack =
  let n = String.length needle and len = String.length haystack in
  let rec go i acc =
    if i + n > len then acc
    else go (i + 1) (if String.sub haystack i n = needle then acc + 1 else acc)
  in
  go 0 0

let parse_ok args =
  match Run_cmd.parse args with
  | Ok options -> options
  | Error message -> failwith ("parse failed: " ^ message)

let capture () =
  let out = Buffer.create 256 in
  let err = Buffer.create 256 in
  ( { Run_cmd.stdout = Buffer.add_string out;
      stderr = Buffer.add_string err;
      is_tty = false },
    out, err )

let step index reason =
  Turn.Step_finish
    { index;
      finish = { Turn.reason; detail = None; raw = None };
      usage = None;
      native = None }

let () =
  (* --server + --standalone cannot be combined (server-connection.ts) *)
  let options = parse_ok [ "--server"; "http://x"; "--standalone"; "hi" ] in
  assert (
    Run_cmd.validate options
    = Error "--server and --standalone cannot be combined");
  (* multi-step: each step emits step_start/step_finish, tool
     metadata from progress/result reaches the json part *)
  let events =
    [ Turn.Step_start { index = 0 };
      Turn.Tool_input_start
        { id = "c1"; name = "bash"; namespace = None;
          providerExecuted = None; native = None };
      Turn.Tool_call
        { id = "c1"; name = "bash"; namespace = None;
          input = Message.Object [ ("command", Message.String "ls") ];
          providerExecuted = None; native = None };
      Turn.Tool_progress
        { id = "c1"; metadata = [ ("exit", Message.Int 0) ] };
      Turn.Tool_result
        { id = "c1"; name = "bash"; namespace = None;
          result = Message.String "done"; providerExecuted = None;
          native = None;
          metadata = Some [ ("exit", Message.Int 0);
                            ("truncated", Message.Bool false) ] };
      step 0 Turn.Tool_calls;
      Turn.Step_start { index = 1 };
      Turn.Text_start { id = "t2"; native = None };
      Turn.Text_delta { id = "t2"; text = "final"; native = None };
      Turn.Text_end { id = "t2"; text = None; native = None };
      step 1 Turn.Stop;
      Turn.Finish
        { finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
          usage = None; native = None } ]
  in
  let store = Session_store.create_store () in
  let sink, out, _err = capture () in
  let outcome =
    Run_cmd.execute ~store
      ~transport:(fun _request emit -> List.iter emit events; Ok ())
      ~sink ~directory:"/tmp" ~now:(fun () -> 1700000000000L)
      (parse_ok [ "--format"; "json"; "hi" ])
  in
  assert (outcome.exit_code = 0);
  let text = Buffer.contents out in
  assert (count "\"type\":\"step_start\"" text = 2);
  assert (count "\"type\":\"step_finish\"" text = 2);
  assert (contains "step-start-0" text && contains "step-start-1" text);
  assert (contains "\"metadata\":{\"exit\":0,\"truncated\":false}" text);
  (* default format: header per step *)
  let store = Session_store.create_store () in
  let sink, _out, err = capture () in
  let outcome =
    Run_cmd.execute ~store
      ~transport:(fun _request emit -> List.iter emit events; Ok ())
      ~sink ~directory:"/tmp" (parse_ok [ "hi" ])
  in
  assert (outcome.exit_code = 0);
  assert (count "> build" (Buffer.contents err) = 2);
  (* cancelled (SIGINT): transport error prints no error line *)
  Run_cmd.set_cancelled true;
  let store = Session_store.create_store () in
  let sink, out, err = capture () in
  let outcome =
    Run_cmd.execute ~store
      ~transport:(fun _request _emit -> Error "Session interrupted: user")
      ~sink ~directory:"/tmp" (parse_ok [ "--format"; "json"; "hi" ])
  in
  Run_cmd.set_cancelled false;
  assert (outcome.exit_code = 1);
  assert (Buffer.contents out = "" && Buffer.contents err = "");
  print_endline "test_par60 ok"
