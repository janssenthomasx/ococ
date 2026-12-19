(* par116: ACP mcpServers/catalog/NotReady + mini attachments/config replay *)

module Acp_part = struct
(* par116 ACP backlog: mcpServers validation, catalog location,
   CatalogNotReady. Temporary file: mainline merges these
   assertions into test_par116.ml and deletes this file. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let eq name expected actual =
  if expected <> actual then
    failwith (Printf.sprintf "%s: expected %S got %S" name expected actual)

let field name json = Json.find name json
let str_field name json = Option.bind (field name json) Json.as_string

let error_of responses =
  match responses with
  | [ response ] -> Option.get (field "error" response)
  | _ -> failwith "expected exactly one response"

let result_of responses =
  match responses with
  | response :: _ -> Option.get (field "result" response)
  | [] -> failwith "expected at least one response"

let contains haystack needle =
  let rec go i =
    i + String.length needle <= String.length haystack
    && (String.sub haystack i (String.length needle) = needle || go (i + 1))
  in
  go 0

let turn ~session_id:_ ~prompt:_ ~emit:_ =
  Ok (Acp.prompt_response ~terminal:Acp.Succeeded ())

let model id =
  {
    Acp.provider_id = "test";
    provider_name = "Test";
    model_id = id;
    model_name = id;
    variants = [];
  }

let mode id =
  { Acp.mode_id = id; mode_name = id; mode_description = None }

let catalog ?(models = [ model "m1" ]) ?(modes = [ mode "build" ])
    ?(commands = []) () =
  {
    Acp.models;
    modes;
    default_model =
      (match models with
       | m :: _ -> Some (m.Acp.provider_id, m.Acp.model_id)
       | [] -> None);
    default_mode =
      (match modes with m :: _ -> Some m.Acp.mode_id | [] -> None);
    commands;
    skills = [];
  }

let fast_poll = (0.001, 0.02)

let () =
  (* --- mcpServers validation (service.ts supportedMcpServers) --- *)
  let server =
    Acp.create_server ~turn
      ~catalog_for:(fun ~cwd:_ -> Ok (catalog ()))
      ~catalog_poll:fast_poll ()
  in
  let rpc line = Acp.handle_line server line in
  let mcp_error =
    {|{"code":-32602,"message":"Invalid params: Only stdio and HTTP MCP servers are supported","data":{"field":"mcpServers"}}|}
  in
  let rejected name servers =
    let error =
      error_of
        (rpc
           (Printf.sprintf
              {|{"jsonrpc":"2.0","id":1,"method":"session/new","params":{"cwd":"/tmp","mcpServers":%s}}|}
              servers))
    in
    eq name mcp_error (Json.to_string error)
  in
  rejected "mcp sse" {|[{"type":"sse","name":"x","url":"http://x","headers":[]}]|};
  rejected "mcp acp" {|[{"type":"acp","name":"x","serverId":"mcp_x"}]|};
  rejected "mcp type stdio" {|[{"type":"stdio","name":"x","command":"c","args":[],"env":[]}]|};
  rejected "mcp type null" {|[{"type":null,"name":"x","command":"c","args":[],"env":[]}]|};
  rejected "mcp type number" {|[{"type":1,"name":"x"}]|};
  rejected "mcp non-object entry" {|[42]|};
  rejected "mcp non-array" {|{"name":"x"}|};
  (* stdio (no type) and http are accepted *)
  let created =
    result_of
      (rpc
         {|{"jsonrpc":"2.0","id":2,"method":"session/new","params":{"cwd":"/tmp","mcpServers":[{"name":"a","command":"c","args":[],"env":[]},{"type":"http","name":"b","url":"https://example.com/mcp","headers":[]}]}}|})
  in
  let session_id = Option.get (str_field "sessionId" created) in
  (* ordering: directories before mcpServers before session lookup *)
  let error =
    error_of
      (rpc
         {|{"jsonrpc":"2.0","id":3,"method":"session/new","params":{"cwd":"workspace","mcpServers":[{"type":"sse","name":"x","url":"http://x","headers":[]}]}}|})
  in
  eq "cwd before mcp"
    "Invalid params: cwd must be an absolute path: workspace"
    (Option.get (str_field "message" error));
  let error =
    error_of
      (rpc
         {|{"jsonrpc":"2.0","id":4,"method":"session/load","params":{"sessionId":"xyz","cwd":"/tmp","mcpServers":[{"type":"sse","name":"x","url":"http://x","headers":[]}]}}|})
  in
  eq "mcp before sessionId decode" mcp_error (Json.to_string error);
  let error =
    error_of
      (rpc
         {|{"jsonrpc":"2.0","id":5,"method":"session/load","params":{"sessionId":"xyz","cwd":"workspace","mcpServers":[]}}|})
  in
  eq "cwd before sessionId decode"
    "Invalid params: cwd must be an absolute path: workspace"
    (Option.get (str_field "message" error));
  ignore session_id;

  (* --- CatalogNotReady: models, then agents; no session left --- *)
  let store = Session_store.create_store () in
  let not_ready_server cat =
    Acp.create_server ~turn ~store
      ~catalog_for:(fun ~cwd:_ -> Ok cat)
      ~catalog_poll:fast_poll ()
  in
  let server = not_ready_server (catalog ~models:[] ()) in
  let error =
    error_of
      (Acp.handle_line server
         {|{"jsonrpc":"2.0","id":1,"method":"session/new","params":{"cwd":"/tmp","mcpServers":[]}}|})
  in
  eq "not ready models"
    {|{"code":-32603,"message":"Internal error: No models are available","data":{"errorName":"CatalogNotReady"}}|}
    (Json.to_string error);
  check "not ready leaves no session"
    (Session_store.list store ~limit:10 () = []);
  (* mcpServers validation still precedes the catalog load *)
  let error =
    error_of
      (Acp.handle_line server
         {|{"jsonrpc":"2.0","id":2,"method":"session/new","params":{"cwd":"/tmp","mcpServers":[{"type":"sse","name":"x","url":"http://x","headers":[]}]}}|})
  in
  eq "mcp before catalog" mcp_error (Json.to_string error);
  let server = not_ready_server (catalog ~modes:[] ()) in
  let error =
    error_of
      (Acp.handle_line server
         {|{"jsonrpc":"2.0","id":3,"method":"session/new","params":{"cwd":"/tmp","mcpServers":[]}}|})
  in
  eq "not ready agents"
    {|{"code":-32603,"message":"Internal error: No primary agents are available","data":{"errorName":"CatalogNotReady"}}|}
    (Json.to_string error);

  (* --- poll: a cold location that becomes ready answers --- *)
  let calls = ref 0 in
  let server =
    Acp.create_server ~turn
      ~catalog_for:(fun ~cwd:_ ->
        incr calls;
        if !calls < 3 then Ok (catalog ~models:[] ())
        else Ok (catalog ()))
      ~catalog_poll:(0.001, 1.0) ()
  in
  ignore
    (result_of
       (Acp.handle_line server
          {|{"jsonrpc":"2.0","id":1,"method":"session/new","params":{"cwd":"/tmp","mcpServers":[]}}|}));
  check "poll retried until ready" (!calls >= 3);

  (* --- catalog location: per-cwd catalog, resolved-cwd cache --- *)
  let loads = ref [] in
  let server =
    Acp.create_server ~turn
      ~catalog_for:(fun ~cwd ->
        loads := cwd :: !loads;
        Ok
          (catalog
             ~commands:[ ("cmd-" ^ Filename.basename cwd, "from " ^ cwd) ]
             ()))
      ~catalog_poll:fast_poll ()
  in
  let rpc line =
    Acp.handle_line server line |> List.map Json.to_string
    |> String.concat "\n"
  in
  let out_a =
    rpc
      {|{"jsonrpc":"2.0","id":1,"method":"session/new","params":{"cwd":"/loc/a","mcpServers":[]}}|}
  in
  check "location a commands" (contains out_a {|"cmd-a"|});
  let out_b =
    rpc
      {|{"jsonrpc":"2.0","id":2,"method":"session/new","params":{"cwd":"/loc/b","mcpServers":[]}}|}
  in
  check "location b commands" (contains out_b {|"cmd-b"|});
  check "two location loads" (List.length !loads = 2);
  (* /loc/a/, /loc/./a and /loc/x/../a are the same entry *)
  ignore
    (rpc
       {|{"jsonrpc":"2.0","id":3,"method":"session/new","params":{"cwd":"/loc/a/","mcpServers":[]}}|});
  ignore
    (rpc
       {|{"jsonrpc":"2.0","id":4,"method":"session/new","params":{"cwd":"/loc/x/../a","mcpServers":[]}}|});
  check "resolved cwd cache hit" (List.length !loads = 2);

  (* --- withReload: invalid mode reloads the location catalog --- *)
  let generation = ref 0 in
  let server =
    Acp.create_server ~turn
      ~catalog_for:(fun ~cwd:_ ->
        incr generation;
        if !generation = 1 then Ok (catalog ())
        else Ok (catalog ~modes:[ mode "build"; mode "plan" ] ()))
      ~catalog_poll:fast_poll ()
  in
  let created =
    result_of
      (Acp.handle_line server
         {|{"jsonrpc":"2.0","id":1,"method":"session/new","params":{"cwd":"/tmp","mcpServers":[]}}|})
  in
  let session_id = Option.get (str_field "sessionId" created) in
  ignore
    (result_of
       (Acp.handle_line server
          (Printf.sprintf
             {|{"jsonrpc":"2.0","id":2,"method":"session/set_mode","params":{"sessionId":%S,"modeId":"plan"}}|}
             session_id)));
  check "reload on invalid mode" (!generation = 2);
  (* unknown config option does not reload *)
  let error =
    error_of
      (Acp.handle_line server
         (Printf.sprintf
            {|{"jsonrpc":"2.0","id":3,"method":"session/set_config_option","params":{"sessionId":%S,"configId":"nope","value":"x"}}|}
            session_id))
  in
  eq "unknown config option"
    "Invalid params: unknown config option: nope"
    (Option.get (str_field "message" error));
  check "no reload on unknown config" (!generation = 2);

  (* --- fork: catalog failure leaves the fork in the store --- *)
  let store = Session_store.create_store () in
  let ready =
    Acp.create_server ~turn ~store
      ~catalog_for:(fun ~cwd:_ -> Ok (catalog ()))
      ~catalog_poll:fast_poll ()
  in
  let created =
    result_of
      (Acp.handle_line ready
         {|{"jsonrpc":"2.0","id":1,"method":"session/new","params":{"cwd":"/tmp","mcpServers":[]}}|})
  in
  let session_id = Option.get (str_field "sessionId" created) in
  let not_ready =
    Acp.create_server ~turn ~store
      ~catalog_for:(fun ~cwd:_ -> Ok (catalog ~models:[] ()))
      ~catalog_poll:fast_poll ()
  in
  let error =
    error_of
      (Acp.handle_line not_ready
         (Printf.sprintf
            {|{"jsonrpc":"2.0","id":2,"method":"session/fork","params":{"sessionId":%S,"cwd":"/tmp","mcpServers":[]}}|}
            session_id))
  in
  eq "fork not ready"
    "Internal error: No models are available"
    (Option.get (str_field "message" error));
  check "fork remains after catalog failure"
    (List.length (Session_store.list store ~limit:10 ()) = 2);
  (* load against a not-ready catalog fails before replay/attach *)
  let error =
    error_of
      (Acp.handle_line not_ready
         (Printf.sprintf
            {|{"jsonrpc":"2.0","id":3,"method":"session/load","params":{"sessionId":%S,"cwd":"/tmp","mcpServers":[]}}|}
            session_id))
  in
  eq "load not ready"
    "Internal error: No models are available"
    (Option.get (str_field "message" error));

  print_endline "test_par116_acp_tmp ok"
end

module Mini_part = struct
open Ocaml_opencode_lib

(* par116 mini attachments + config replay. Temporary: mainline
   registers (rename without _tmp) when merging. *)

let texts entries = List.map (fun (e : Mini.entry) -> e.text) entries

let () =
  (* --- config replay: flag ?? config.mini.replay ?? true,
     flag ?? config.mini.replay_limit (handlers/mini.ts) --- *)
  let file =
    Mini.mini_config_of_text
      {|{"mini":{"replay":false,"replay_limit":7,"mono":true,"tools":"show","thinking":"hide","shell_output":"show"}}|}
  in
  assert (file <> None);
  let merged = Mini.merge_mini_config file None in
  let options =
    Mini.apply_mini_config Mini.default_options merged ~flag_replay:None
      ~flag_replay_limit:None
  in
  assert (options.replay = false);
  assert (options.replay_limit = Some 7);
  assert options.mono;
  assert options.tools_show;
  assert (not options.thinking_show);
  assert options.shell_output_show;
  (* flags win over config *)
  let options =
    Mini.apply_mini_config Mini.default_options merged
      ~flag_replay:(Some true) ~flag_replay_limit:(Some 3)
  in
  assert options.replay;
  assert (options.replay_limit = Some 3);
  (* OPENCODE_CLI_CONFIG_CONTENT deep-merges over cli.json per key *)
  let content =
    Mini.mini_config_of_text {|{"mini":{"replay":true}}|}
  in
  let merged = Mini.merge_mini_config file content in
  let options =
    Mini.apply_mini_config Mini.default_options merged ~flag_replay:None
      ~flag_replay_limit:None
  in
  assert options.replay;
  assert (options.replay_limit = Some 7);
  (* schema-invalid mini section drops the whole document *)
  assert (Mini.mini_config_of_text {|{"mini":{"replay_limit":0}}|} = None);
  assert (Mini.mini_config_of_text {|{"mini":{"replay":"yes"}}|} = None);
  assert (Mini.mini_config_of_text {|{"mini":{"tools":"maybe"}}|} = None);
  assert (Mini.mini_config_of_text {|{"mini":{"work_spinner":"bogus"}}|} = None);
  assert (Mini.mini_config_of_text "not json" = None);
  assert (Mini.mini_config_of_text {|{}|} = Some Mini.empty_mini_config);
  (* defaults when no config at all *)
  let options =
    Mini.apply_mini_config Mini.default_options Mini.empty_mini_config
      ~flag_replay:None ~flag_replay_limit:None
  in
  assert options.replay;
  assert (options.replay_limit = None);
  assert options.thinking_show;
  assert (not options.tools_show);

  (* --- replay: only user/assistant/compaction/skill/shell count
     toward the limit; bookkeeping rows render nothing --- *)
  let session = Session.create "ses_par116_replay" in
  let add m = ignore (Session.add_message session m) in
  add (Message.user "first");
  add (Message.system "bookkeeping");
  add (Message.idle "completed");
  add
    (Message.assistant_text ~agent:"build"
       ~model:{ Message.id = "m"; providerID = "p"; variant = None }
       "answer");
  add (Message.user "second");
  let options = { Mini.default_options with replay_limit = Some 2 } in
  assert (texts (Mini.replay_entries options session) = [ "answer"; "second" ]);
  let options = { Mini.default_options with replay = false } in
  assert (Mini.replay_entries options session = []);
  (* skill row only with tools shown; shell row + terminal error *)
  let session = Session.create "ses_par116_skill" in
  ignore
    (Session.add_message session
       (Message.skill ~skill:"sk" ~name:"Review" "body"));
  ignore
    (Session.add_message session
       (Message.shell ~shellID:"sh1" ~command:"false" ~status:"exited"
          ~exit:1. ()));
  assert (
    texts (Mini.replay_entries Mini.default_options session)
    = [ "$ false"; "Shell exited with code 1" ]);
  let options = { Mini.default_options with tools_show = true } in
  assert (
    List.hd (texts (Mini.replay_entries options session))
    = "\xe2\x86\x92 Skill \"Review\"");
  (* user image attachments replay as image entries, deduped *)
  let image_file =
    Message.Object
      [
        ("uri", Message.String "data:image/png;base64,AAAA");
        ("name", Message.String "shot.png");
        ( "mention",
          Message.Object
            [
              ("start", Message.Int 0);
              ("end", Message.Int 9);
              ("text", Message.String "[Image 1]");
            ] );
      ]
  in
  let session = Session.create "ses_par116_img" in
  ignore
    (Session.add_message session
       (Message.user ~files:[ image_file; image_file ] "[Image 1] look"));
  assert (
    texts (Mini.replay_entries Mini.default_options session)
    = [ "[Image 1] look"; "shot.png" ]);
  (* prompt history keeps file-only prompts, drops adjacent dupes *)
  let session = Session.create "ses_par116_hist" in
  ignore (Session.add_message session (Message.user ~files:[ image_file ] ""));
  ignore (Session.add_message session (Message.user "hi"));
  ignore (Session.add_message session (Message.user "hi"));
  assert (Mini.prompt_history_of_session session = [ ""; "hi" ]);

  (* --- attachments: paste a local image path -> chip + label,
     submit carries files into the user message --- *)
  let png = Filename.temp_file "par116" ".png" in
  let oc = open_out_bin png in
  output_string oc "\x89PNG\r\n\x1a\nfake";
  close_out oc;
  let session = Session.create "ses_par116_attach" in
  let state = Mini.create session in
  let state, _ = Mini.step state (Mini.Paste png) in
  assert (state.Mini.input = "[Image 1] ");
  assert (List.length state.Mini.attachments = 1);
  let state, _ =
    List.fold_left
      (fun (state, _) c -> Mini.step state (Mini.Char (String.make 1 c)))
      (state, Mini.Continue)
      [ 'l'; 'o'; 'o'; 'k' ]
  in
  let state, action = Mini.step state Mini.Enter in
  assert (action = Mini.Submit "[Image 1] look");
  assert (state.Mini.attachments = []);
  (match Session.history session with
   | [ Message.User { text; files = Some [ file ]; _ } ] ->
       assert (text = "[Image 1] look");
       assert (Mini.file_json_string file "name" = Some (Filename.basename png));
       (match Mini.file_json_string file "uri" with
        | Some uri ->
            assert (String.sub uri 0 11 = "data:image/")
        | None -> assert false)
   | _ -> assert false);
  (* scrollback shows the user text plus the image entry *)
  assert (
    texts state.Mini.entries
    = [ "[Image 1] look"; Filename.basename png ]);
  (* same image pasted twice reuses the label, two chips *)
  let session = Session.create "ses_par116_dup" in
  let state = Mini.create session in
  let state, _ = Mini.step state (Mini.Paste png) in
  let state, _ = Mini.step state (Mini.Paste png) in
  assert (state.Mini.input = "[Image 1] [Image 1] ");
  assert (List.length state.Mini.attachments = 2);
  let synced = Mini.sync_attachments state.Mini.input state.Mini.attachments in
  assert (List.length synced = 2);
  assert ((List.nth synced 1).Tui_input.start = 10);
  (* editing the label away drops the chip at submit (syncParts) *)
  let state = { state with Mini.input = "no label here" } in
  assert (Mini.sync_attachments state.Mini.input state.Mini.attachments = []);
  (* shell mode paste stays plain text, no chip *)
  let session = Session.create "ses_par116_shell" in
  let state = Mini.create session in
  let state, _ = Mini.step state (Mini.Char "!") in
  assert (state.Mini.mode = Mini.Shell);
  let state, _ = Mini.step state (Mini.Paste png) in
  assert (state.Mini.input = png);
  assert (state.Mini.attachments = []);
  (* plain text paste inserts as text *)
  let session = Session.create "ses_par116_text" in
  let state = Mini.create session in
  let state, _ = Mini.step state (Mini.Paste "hello world") in
  assert (state.Mini.input = "hello world");
  assert (state.Mini.attachments = []);
  Sys.remove png;
  print_endline "test_par116_mini_tmp ok"
end
