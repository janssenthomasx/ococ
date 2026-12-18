open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let contains haystack needle =
  let len = String.length needle in
  let rec loop index =
    index + len <= String.length haystack
    && (String.sub haystack index len = needle || loop (index + 1))
  in
  loop 0

let () =
  (* run -s with a non-"ses" id fails schema validation before
     model/agent resolution (original binary probe). *)
  let store = Session_store.create_store () in
  let errors = ref [] in
  let sink =
    {
      Run_cmd.stdout = (fun _ -> ());
      stderr = (fun text -> errors := text :: !errors);
      is_tty = false;
    }
  in
  let transport _request _emit = Ok () in
  let options =
    {
      Run_cmd.default_options with
      Run_cmd.session = Some "xyz";
      message = [ "hi" ];
    }
  in
  let outcome = Run_cmd.execute ~store ~transport ~sink options in
  check "run bad session exit" (outcome.Run_cmd.exit_code = 1);
  check "run bad session message"
    (List.exists
       (fun text ->
         contains text "Expected a string starting with \"ses\""
         && contains text "at [\"sessionID\"]")
       !errors);
  (* ACP: catalog-wired configOptions, attach notifications,
     resolveChange validation, method-not-found shape, invalid
     session id on load. *)
  let catalog () =
    {
      Acp.models =
        [
          {
            Acp.provider_id = "opencode";
            provider_name = "OpenCode";
            model_id = "big-pickle";
            model_name = "Big Pickle";
            variants = [ "low"; "high" ];
          };
        ];
      modes =
        [
          {
            Acp.mode_id = "build";
            mode_name = "Build";
            mode_description = Some "The default agent.";
          };
          {
            Acp.mode_id = "plan";
            mode_name = "Plan";
            mode_description = None;
          };
        ];
      default_model = Some ("opencode", "big-pickle");
      default_mode = Some "build";
      commands = [ ("init", "guided AGENTS.md setup") ]; skills = [];
    }
  in
  let turn ~session_id:_ ~prompt:_ ~emit:_ =
    Ok (Acp.prompt_response ~terminal:Acp.Succeeded ())
  in
  let server = Acp.create_server ~turn ~catalog () in
  let rpc line =
    Acp.handle_line server line |> List.map Json.to_string
    |> String.concat "\n"
  in
  let init =
    rpc
      {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":1,"clientCapabilities":{}}}|}
  in
  check "acp init" (contains init "\"protocolVersion\":1");
  let created =
    rpc
      {|{"jsonrpc":"2.0","id":2,"method":"session/new","params":{"cwd":"/tmp","mcpServers":[]}}|}
  in
  check "acp configOptions model"
    (contains created "\"currentValue\":\"opencode/big-pickle\"");
  check "acp configOptions effort" (contains created "\"id\":\"effort\"");
  check "acp configOptions mode" (contains created "\"id\":\"mode\"");
  check "acp available commands"
    (contains created "available_commands_update");
  check "acp no attach config option update"
    (not (contains created "config_option_update"));
  let session_id =
    match Json.parse (List.hd (String.split_on_char '\n' created)) with
    | Ok json -> (
        match
          Option.bind (Json.find "result" json) (Json.find "sessionId")
        with
        | Some (Json.String id) -> id
        | _ -> failwith "no sessionId")
    | Error _ -> failwith "bad json"
  in
  let bad_model =
    rpc
      (Printf.sprintf
         {|{"jsonrpc":"2.0","id":3,"method":"session/set_config_option","params":{"sessionId":"%s","configId":"model","value":"nosuch/x"}}|}
         session_id)
  in
  check "acp bad model" (contains bad_model "model not found: nosuch/x");
  let bad_option =
    rpc
      (Printf.sprintf
         {|{"jsonrpc":"2.0","id":4,"method":"session/set_config_option","params":{"sessionId":"%s","configId":"nope","value":"x"}}|}
         session_id)
  in
  check "acp bad option"
    (contains bad_option "unknown config option: nope");
  let bad_mode =
    rpc
      (Printf.sprintf
         {|{"jsonrpc":"2.0","id":5,"method":"session/set_mode","params":{"sessionId":"%s","modeId":"nope"}}|}
         session_id)
  in
  check "acp bad mode" (contains bad_mode "mode not found: nope");
  let unknown = rpc {|{"jsonrpc":"2.0","id":6,"method":"unknown/method","params":{}}|} in
  check "acp method not found"
    (contains unknown "\\\"Method not found\\\": unknown/method"
    && contains unknown "\"method\":\"unknown/method\"");
  let bad_load =
    rpc
      {|{"jsonrpc":"2.0","id":7,"method":"session/load","params":{"sessionId":"xyz","cwd":"/tmp","mcpServers":[]}}|}
  in
  check "acp load invalid id"
    (contains bad_load "Invalid session ID"
    && contains bad_load "\"field\":\"sessionID\"");
  print_endline "test_par7 ok"
