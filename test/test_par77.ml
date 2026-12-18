open Ocaml_opencode_lib

(* par77: typed server slash commands execute like the original
   session.command (prompt/index.tsx submitInner): /review /init
   /automation builtins, config/markdown commands, MCP prompts
   (server:name) and plugin transform commands expand through
   the host hook and drive the turn / steer / queue with the
   admitted text; unknown slash text stays an ordinary prompt;
   /goal keeps the transport path unless a config command
   replaces it. *)

let check name cond =
  if not cond then failwith ("test_par77: " ^ name)

let calls = ref []

let install_hook () =
  calls := [];
  Tui_app.server_command_hook :=
    fun ~session_id:_ ~name ~args ->
      calls := (name, args) :: !calls;
      match name with
      | "review" -> Some (Ok (Some ("REVIEW TEMPLATE " ^ args)))
      | "init" -> Some (Ok (Some ("INIT TEMPLATE " ^ args)))
      | "automation" -> Some (Ok (Some ("AUTOMATION TEMPLATE " ^ args)))
      | "deploy" -> Some (Ok (Some ("DEPLOY " ^ args)))
      | "srv:prompt" -> Some (Ok (Some ("MCP PROMPT " ^ args)))
      | "plugcmd" -> Some (Ok (Some ("PLUGIN " ^ args)))
      | "subcmd" -> Some (Ok None)
      | "boom" -> Some (Error "kaboom")
      | _ -> None

let fresh () =
  let session = Session.create_new ~title:"Par77" () in
  Session.add_user session "first question";
  let tui =
    Tui.create ~agent:"build" ~model:"m0" ~provider:"p0"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  ( session,
    Tui_app.create ~width:120 ~height:36
      ~candidates:
        {
          Tui_input.no_candidates with
          commands =
            Tui_slash.completion_options
              ~server:
                [
                  {
                    Tui_slash.server_name = "deploy";
                    server_description = Some "deploy it";
                  };
                ]
              ();
        }
      tui )

let () =
  install_hook ();
  (* each builtin server command expands and submits *)
  List.iter
    (fun (typed, expanded) ->
      let _session, state = fresh () in
      let _state, action = Tui_app.submit_prompt state typed in
      check ("submit " ^ typed) (action = Tui_app.Submit expanded))
    [
      ("/review", "REVIEW TEMPLATE ");
      ("/review HEAD~1", "REVIEW TEMPLATE HEAD~1");
      ("/init focus tests", "INIT TEMPLATE focus tests");
      ("/automation list", "AUTOMATION TEMPLATE list");
      ("/deploy prod", "DEPLOY prod");
      ("/srv:prompt arg1", "MCP PROMPT arg1");
      ("/plugcmd x", "PLUGIN x");
    ];
  (* arguments verbatim after one separator (parseSlashHead) *)
  let _session, state = fresh () in
  let _state, action = Tui_app.submit_prompt state "/review  two  spaces" in
  check "raw args" (action = Tui_app.Submit "REVIEW TEMPLATE  two  spaces");
  let _session, state = fresh () in
  let _state, action = Tui_app.submit_prompt state "/review\tbranch" in
  check "tab separator" (action = Tui_app.Submit "REVIEW TEMPLATE branch");
  (* admitted user message is the expanded text, not /review *)
  let session, state = fresh () in
  let _state, _action = Tui_app.submit_prompt state "/review" in
  let texts = Session.history session |> List.map Message.text_of in
  check "history expanded"
    (List.mem "REVIEW TEMPLATE " texts
    && not (List.mem "/review" texts));
  (* unknown slash stays an ordinary prompt, hook consulted *)
  let _session, state = fresh () in
  let _state, action = Tui_app.submit_prompt state "/nope do it" in
  check "unknown prompt" (action = Tui_app.Submit "/nope do it");
  check "hook consulted" (List.mem ("nope", "do it") !calls);
  (* /goal fallback when no config command replaces it *)
  let _session, state = fresh () in
  let _state, action = Tui_app.submit_prompt state "/goal ship it" in
  check "goal transport" (action = Tui_app.Submit "/goal ship it");
  (* config command named goal replaces the goal plugin *)
  Tui_app.server_command_hook :=
    (fun ~session_id:_ ~name ~args ->
      if name = "goal" then Some (Ok (Some ("CUSTOM GOAL " ^ args)))
      else None);
  let _session, state = fresh () in
  let _state, action = Tui_app.submit_prompt state "/goal ship it" in
  check "goal replaced" (action = Tui_app.Submit "CUSTOM GOAL ship it");
  install_hook ();
  (* subagent command admitted elsewhere: no parent turn *)
  let _session, state = fresh () in
  let _state, action = Tui_app.submit_prompt state "/subcmd go" in
  check "subagent handled" (action = Tui_app.Continue);
  (* execution failure: error toast, nothing submitted *)
  let session, state = fresh () in
  let before = List.length (Session.history session) in
  let state, action = Tui_app.submit_prompt state "/boom" in
  check "error continue" (action = Tui_app.Continue);
  check "error toast" (state.Tui_app.toast = Some "kaboom");
  check "error no admission"
    (List.length (Session.history session) = before);
  (* busy Enter steers the expanded text *)
  let _session, state = fresh () in
  let state, _ = Tui_app.submit_prompt state "busy work" in
  check "running" (Tui_app.is_running state);
  let state, action = Tui_app.submit_prompt state "/review" in
  check "busy steer continue" (action = Tui_app.Continue);
  check "busy steer expanded"
    (match state.Tui_app.queued with
     | [ entry ] ->
         entry.Tui_app.pending_delivery = Tui_app.Steer
         && entry.Tui_app.pending_text = "REVIEW TEMPLATE "
     | _ -> false);
  (* leader+return queues the expanded text *)
  let _session, state = fresh () in
  let state, _ = Tui_app.submit_prompt state "busy work" in
  let state =
    {
      state with
      input = { state.input with text = "/automation list"; cursor = 16 };
    }
  in
  let state, _ = Tui_app.dispatch_command state "prompt.queue" in
  check "queue expanded"
    (match state.Tui_app.queued with
     | [ entry ] ->
         entry.Tui_app.pending_delivery = Tui_app.Queue
         && entry.Tui_app.pending_text = "AUTOMATION TEMPLATE list"
     | _ -> false);
  (* builtin keymap slash still dispatches locally *)
  let _session, state = fresh () in
  let _state, action = Tui_app.submit_prompt state "/rename Hello" in
  check "rename local"
    (match action with
     | Tui_app.Rename_submit (_, "Hello") -> true
     | _ -> false);
  (* completion: server feed + builtin descriptions, queueable *)
  let options =
    Tui_slash.completion_options
      ~server:
        [
          {
            Tui_slash.server_name = "deploy";
            server_description = Some "deploy it";
          };
        ]
      ()
  in
  let find name =
    List.find_opt
      (fun (o : Tui_input.completion_option) -> o.value = name)
      options
  in
  List.iter
    (fun name ->
      match find name with
      | Some option -> check ("queueable " ^ name) option.queueable
      | None -> check ("listed " ^ name) false)
    [ "review"; "init"; "automation"; "goal"; "deploy" ];
  (match find "automation" with
   | Some option ->
       check "automation description"
         (option.description
          = Some
              "create an automation, or list, update, pause, resume \
               and delete this project's automations")
   | None -> check "automation listed" false);
  check "builtin server names"
    (List.map fst Tui_slash.builtin_server_commands
     = [ "goal"; "automation"; "review"; "init" ]);
  print_endline "par77 ok"
